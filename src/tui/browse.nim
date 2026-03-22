## tui/browse.nim — NimBase TBROWSE widget
## Keyboard-driven scrollable table — mirrors CA-Clipper's TBrowse object.
## Keys: Up/Down = move row, PgUp/PgDn = page, Home/End = first/last,
##       Left/Right = scroll columns,  Enter = select,  Esc = exit browse.

import illwill
import std/[strutils, sequtils, times, os]
import screen
import getsay
import ../workarea
import ../ast

# ---------------------------------------------------------------------------
# Column descriptor
# ---------------------------------------------------------------------------

type
  TBColumn* = object
    header*:  string
    width*:   int
    field*:   string   ## field name in work area

  TBrowse* = object
    topRow*, leftCol*:   int
    rows*, cols*:        int      ## display area size
    wa*:                 WorkArea
    columns*:            seq[TBColumn]
    topRecord*:          int      ## rowids index of first visible row
    curRecord*:          int      ## rowids index of current row
    colOffset*:          int      ## horizontal scroll offset

# ---------------------------------------------------------------------------
# Constructor helpers
# ---------------------------------------------------------------------------

proc newTBrowse*(topRow, leftCol, rows, cols: int, wa: WorkArea): TBrowse =
  TBrowse(topRow: topRow, leftCol: leftCol,
          rows: rows, cols: cols, wa: wa,
          topRecord: 0, curRecord: 0, colOffset: 0)

proc addColumn*(tb: var TBrowse, header, field: string, width = 12) =
  tb.columns.add TBColumn(header: header, width: width, field: field)

# ---------------------------------------------------------------------------
# Auto-detect columns from work area fields
# ---------------------------------------------------------------------------

proc autoColumns*(tb: var TBrowse) =
  if tb.columns.len == 0 and tb.wa != nil:
    for f in tb.wa.fields:
      tb.columns.add TBColumn(
        header: f.name,
        width:  max(f.name.len, 14),
        field:  f.name)

# ---------------------------------------------------------------------------
# Rendering
# ---------------------------------------------------------------------------

proc headerLine(tb: TBrowse): string =
  let inner = tb.cols - 2
  var parts: seq[string]
  for i in tb.colOffset..<tb.columns.len:
    let col = tb.columns[i]
    parts.add col.header.alignLeft(col.width)[0..<col.width]
  result = parts.join(" │ ")
  if result.len > inner: result = result[0..<inner]

proc fieldLine(tb: TBrowse, rowIdx: int): string =
  ## Render one data row for the visible columns
  let wa = tb.wa
  let savedCursor = wa.cursor
  wa.cursor = rowIdx

  var parts: seq[string]
  for i in tb.colOffset..<tb.columns.len:
    let col = tb.columns[i]
    let v = wa.getField(col.field)
    let s = case v.kind
      of vkNil:   ""
      of vkBool:  (if v.bval: "T" else: "F")
      of vkInt:   $v.ival
      of vkFloat: $v.fval
      of vkStr:   v.sval
      of vkDate:  v.dval.format("dd/MM/yyyy")
      else: ""
    parts.add s.alignLeft(col.width)[0..<col.width]

  wa.cursor = savedCursor
  let inner = tb.cols - 2
  result = parts.join(" │ ")
  if result.len > inner: result = result[0..<inner]

proc render*(tb: TBrowse) =
  if tb.wa == nil or tb.wa.rowids.len == 0: return

  let visRows = tb.rows - 2   ## -1 header, -1 status
  let lc = tb.leftCol + 1     ## +1: leave col 0 for outer box left border

  # Clear inner area only — lc is already 1 past left border, stop before right border
  let blank = " ".repeat(tb.cols - 2)
  for r in 0..<tb.rows:
    printAt(tb.topRow + r, lc, blank)

  # Header
  printAtFg(tb.topRow, lc, tb.headerLine(), fgCyan)

  # Data rows (start immediately after header, no separator)
  for i in 0..<visRows:
    let ri = tb.topRecord + i
    if ri >= tb.wa.rowids.len:
      printAt(tb.topRow + 1 + i, lc, " ".repeat(tb.cols - 2))
    else:
      let line = tb.fieldLine(ri)
      if ri == tb.curRecord:
        printAtInverse(tb.topRow + 1 + i, lc, line)
      else:
        printAt(tb.topRow + 1 + i, lc, line)

  # Status line at bottom
  let status = "Rec " & $(tb.curRecord + 1) & "/" & $tb.wa.rowids.len &
               "  (↑↓ PgUp PgDn ←→  F2=Edit  Esc=Exit)"
  printAt(tb.topRow + tb.rows - 1, lc,
          status[0..<min(status.len, tb.cols - 2)])

# ---------------------------------------------------------------------------
# Navigation
# ---------------------------------------------------------------------------

proc pageSize(tb: TBrowse): int = max(1, tb.rows - 2)

proc scrollToCurrent(tb: var TBrowse) =
  let ps = tb.pageSize()
  if tb.curRecord < tb.topRecord:
    tb.topRecord = tb.curRecord
  elif tb.curRecord >= tb.topRecord + ps:
    tb.topRecord = tb.curRecord - ps + 1

# ---------------------------------------------------------------------------
# Inline record editor — shows GET fields at the current browse row
# ---------------------------------------------------------------------------

proc memoEditField(wa: WorkArea, fieldName: string): bool =
  ## Edit a memo field using the system $EDITOR/$VISUAL.
  ## Returns true if content was changed.
  let savedCursor = wa.cursor
  let content = $(wa.getField(fieldName))
  let tmpFile = getTempDir() / "nimbase_memo_" & $now().toTime().toUnix() & ".txt"
  try:
    writeFile(tmpFile, content)
    deinitScreen()
    let editor = getEnv("VISUAL", getEnv("EDITOR", "nano"))
    discard execShellCmd(editor & " " & quoteShell(tmpFile))
    initScreen()
    clearScreen()
    flushScreen()
    let newContent = try: readFile(tmpFile) except: content
    try: removeFile(tmpFile) except: discard
    if newContent != content:
      wa.cursor = savedCursor
      wa.setField(fieldName, strVal(newContent))
      return true
    return false
  except:
    try: initScreen() except: discard
    return false

proc editCurrentRecord(tb: TBrowse) =
  ## Open GET fields over the current row for each visible column.
  ## Memo fields ('M') launch the system editor instead of inline GET.
  ## Saves changes back to the work area on accept.
  let wa = tb.wa
  let visRowIdx = tb.curRecord - tb.topRecord   ## 0-based within visible area
  let displayRow = tb.topRow + 1 + visRowIdx    ## actual screen row
  let lc = tb.leftCol + 1

  ## Check if cursor column is a memo field — if so, launch system editor
  if tb.colOffset < tb.columns.len:
    let colName = tb.columns[tb.colOffset].field
    let fieldDef = wa.fields.filterIt(it.name.toUpperAscii() == colName.toUpperAscii())
    if fieldDef.len > 0 and fieldDef[0].ftype == ftMemo:
      discard memoEditField(wa, colName)
      return

  ## Build GET fields — one per visible column at their column positions
  clearGets()
  var colX = lc
  for i in tb.colOffset..<tb.columns.len:
    let col = tb.columns[i]
    let fd = wa.fields.filterIt(it.name.toUpperAscii() == col.field.toUpperAscii())
    if fd.len > 0 and fd[0].ftype == ftMemo:
      colX += col.width + 3; continue  ## skip memo in inline editor
    let savedCursor = wa.cursor
    wa.cursor = tb.curRecord
    let curVal = $(wa.getField(col.field))
    wa.cursor = savedCursor
    addGet(displayRow, colX, col.field, "", "W+/N", curVal)
    colX += col.width + 3  ## +3 for " │ " separator
    if colX >= tb.leftCol + tb.cols - 1: break

  let accepted = doRead(pendingGets)
  if accepted:
    let savedCursor = wa.cursor
    wa.cursor = tb.curRecord
    for g in pendingGets:
      if g.modified:
        wa.setField(g.varName, strVal(g.value.strip()))
    wa.cursor = savedCursor
  pendingGets = @[]

# ---------------------------------------------------------------------------
# Main browse loop — called by interpreter for TBROWSE command
# ---------------------------------------------------------------------------

proc runBrowse*(wa: WorkArea, topRow = 2, leftCol = 0,
                rows = 20, cols = 79): int =
  ## Returns the rowids index of the selected record, or -1 on Esc.
  if wa == nil or wa.rowids.len == 0: return -1

  var tb = newTBrowse(topRow, leftCol, rows, cols, wa)
  tb.autoColumns()
  tb.curRecord = wa.cursor
  if tb.curRecord < 0: tb.curRecord = 0
  tb.topRecord = 0
  tb.scrollToCurrent()

  tb.render()
  flushScreen()

  while true:
    let k = nimGetKey()
    case k
    of Key.Escape:
      return -1

    of Key.Enter:
      wa.cursor = tb.curRecord
      wa.updateEofBof()
      return tb.curRecord

    of Key.F2:
      if wa.rowids.len > 0:
        tb.editCurrentRecord()
        tb.render(); flushScreen()

    of Key.Up:
      if tb.curRecord > 0:
        dec tb.curRecord
        tb.scrollToCurrent()
        tb.render(); flushScreen()

    of Key.Down:
      if tb.curRecord < wa.rowids.len - 1:
        inc tb.curRecord
        tb.scrollToCurrent()
        tb.render(); flushScreen()

    of Key.PageUp:
      tb.curRecord = max(0, tb.curRecord - tb.pageSize())
      tb.scrollToCurrent()
      tb.render(); flushScreen()

    of Key.PageDown:
      tb.curRecord = min(wa.rowids.len - 1, tb.curRecord + tb.pageSize())
      tb.scrollToCurrent()
      tb.render(); flushScreen()

    of Key.Home:
      tb.curRecord = 0
      tb.topRecord = 0
      tb.render(); flushScreen()

    of Key.End:
      tb.curRecord = wa.rowids.len - 1
      tb.scrollToCurrent()
      tb.render(); flushScreen()

    of Key.Left:
      if tb.colOffset > 0:
        dec tb.colOffset
        tb.render(); flushScreen()

    of Key.Right:
      if tb.colOffset < tb.columns.len - 1:
        inc tb.colOffset
        tb.render(); flushScreen()

    of Key.Mouse: discard  ## mapped to keyboard keys in nimGetKey()

    else: discard
