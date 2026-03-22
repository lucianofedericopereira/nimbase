## tui/struct.nim — NimBase CREATE / MODIFY STRUCTURE interactive editor
##
## Shows a table of field definitions.  User can add/edit/delete rows.
## Columns: Name | Type (C/N/D/L/M) | Length | Dec
##
## Keys:
##   F2 / Enter  — edit current cell
##   Ins         — insert new field row
##   Del         — delete current row
##   Up/Down     — move between rows
##   Esc         — discard changes
##   F10 / Ctrl+W — save structure

import illwill
import std/[strutils, sequtils, os]
import db_connector/db_sqlite
import screen
import ../workarea

# ---------------------------------------------------------------------------
# Column layout
# ---------------------------------------------------------------------------

const
  ColName  = 0
  ColType  = 1
  ColLen   = 2
  ColDec   = 3
  NCols    = 4
  ColWidths = [20, 6, 6, 4]
  ColHeaders = ["Field Name", "Type", "Length", "Dec"]

type
  StructRow = object
    name:   string
    ftype:  string   ## C N D L M
    length: int
    dec:    int

# ---------------------------------------------------------------------------
# Rendering
# ---------------------------------------------------------------------------

proc renderStructEditor(rows: seq[StructRow], curRow, curCol, topRow: int,
                        visRows, startRow, leftCol: int) =
  # Header
  var hdr = " "
  for i, h in ColHeaders:
    hdr &= h.alignLeft(ColWidths[i] + 1)
  printAtFg(startRow, leftCol, hdr.alignLeft(gCols - leftCol), fgCyan)

  # Data rows
  for i in 0..<visRows:
    let ri = topRow + i
    let r  = startRow + 1 + i
    if ri >= rows.len:
      printAt(r, leftCol, " ".repeat(gCols - leftCol))
      continue
    let row = rows[ri]
    var line = " "
    let vals = [row.name, row.ftype, $row.length, $row.dec]
    for c in 0..<NCols:
      let txt = vals[c].alignLeft(ColWidths[c])[0..<ColWidths[c]]
      if ri == curRow and c == curCol:
        printAtInverse(r, leftCol + line.len, txt)
        line &= txt & " "
      else:
        printAt(r, leftCol + line.len, txt)
        line &= txt & " "

  # Status
  let status = "↑↓=move  F2/Enter=edit  Ins=add  Del=delete  F10=save  Esc=cancel"
  printAt(startRow + visRows + 1, leftCol,
          status[0..<min(status.len, gCols - leftCol)], "B/N")

# ---------------------------------------------------------------------------
# Inline cell editor
# ---------------------------------------------------------------------------

proc editCell(rows: var seq[StructRow], ri, ci: int,
              startRow, leftCol, topRow: int): bool =
  let row = startRow + 1 + (ri - topRow)
  var colX = leftCol + 1
  for c in 0..<ci: colX += ColWidths[c] + 1

  var buf = case ci
    of ColName: rows[ri].name
    of ColType: rows[ri].ftype
    of ColLen:  $rows[ri].length
    of ColDec:  $rows[ri].dec
    else: ""

  while true:
    let prompt = buf.alignLeft(ColWidths[ci])[0..<ColWidths[ci]]
    printAtInverse(row, colX, prompt)
    flushScreen()
    let k = nimGetKey()
    case k
    of Key.Enter:
      case ci
      of ColName: rows[ri].name  = buf.strip().toUpperAscii()
      of ColType:
        let t = buf.strip().toUpperAscii()
        rows[ri].ftype = if t in ["C","N","D","L","M"]: t else: "C"
        ## Auto-set sensible defaults per type
        case rows[ri].ftype
        of "D": rows[ri].length = 8;  rows[ri].dec = 0
        of "L": rows[ri].length = 1;  rows[ri].dec = 0
        of "M": rows[ri].length = 10; rows[ri].dec = 0
        else: discard
      of ColLen:
        try: rows[ri].length = parseInt(buf.strip())
        except: discard
      of ColDec:
        try: rows[ri].dec = parseInt(buf.strip())
        except: discard
      else: discard
      return true
    of Key.Escape: return false
    of Key.Backspace:
      if buf.len > 0: buf = buf[0..^2]
    else:
      let code = ord(k)
      if code >= 32 and code <= 126 and buf.len < ColWidths[ci]:
        buf &= char(code)

# ---------------------------------------------------------------------------
# Main editor
# ---------------------------------------------------------------------------

proc runStructEditor*(db: DbEnv, tableName: string, modify: bool) =
  ## Opens the structure editor.  If modify=false, creates a new table.
  ## If modify=true, loads existing schema.

  var rows: seq[StructRow]
  let wa = db.wa()

  if modify and wa.inUse:
    for f in wa.fields:
      let ft = case f.ftype
        of ftChar:    "C"
        of ftNumeric: "N"
        of ftDate:    "D"
        of ftLogical: "L"
        of ftMemo:    "M"
      rows.add StructRow(name: f.name, ftype: ft, length: f.length, dec: f.dec)
  else:
    rows.add StructRow(name: "", ftype: "C", length: 10, dec: 0)

  let startRow = 2
  let leftCol  = 2
  let visRows  = gRows - startRow - 4

  var curRow = 0
  var curCol = 0
  var topRow = 0

  clearScreen()
  let title = if modify: "MODIFY STRUCTURE: " & tableName
              else:      "CREATE: " & tableName
  printAtFg(0, 0, title.alignLeft(gCols), fgCyan)

  while true:
    renderStructEditor(rows, curRow, curCol, topRow, visRows, startRow, leftCol)
    flushScreen()

    let k = nimGetKey()
    case k
    of Key.Escape:
      return  ## cancel — no changes

    of Key.F10:
      break   ## save

    of Key.F2, Key.Enter:
      discard editCell(rows, curRow, curCol, startRow, leftCol, topRow)

    of Key.Up:
      if curRow > 0:
        dec curRow
        if curRow < topRow: dec topRow

    of Key.Down:
      if curRow < rows.len - 1:
        inc curRow
        if curRow >= topRow + visRows: inc topRow

    of Key.Left:
      if curCol > 0: dec curCol

    of Key.Right:
      if curCol < NCols - 1: inc curCol

    of Key.Tab:
      if curCol < NCols - 1: inc curCol
      elif curRow < rows.len - 1: curCol = 0; inc curRow

    of Key.Insert:
      rows.insert(StructRow(name: "", ftype: "C", length: 10, dec: 0), curRow + 1)
      inc curRow
      if curRow >= topRow + visRows: inc topRow

    of Key.Delete:
      if rows.len > 1:
        rows.delete(curRow)
        if curRow >= rows.len: curRow = rows.len - 1
        if curRow < topRow: topRow = max(0, topRow - 1)

    else: discard

  # ── Save structure ─────────────────────────────────────────────────────
  let validRows = rows.filterIt(it.name.len > 0)
  if validRows.len == 0: return

  var fields: seq[FieldDef]
  for r in validRows:
    let ft = case r.ftype
      of "N": ftNumeric
      of "D": ftDate
      of "L": ftLogical
      of "M": ftMemo
      else:   ftChar
    fields.add FieldDef(name: r.name, ftype: ft,
                        length: max(1, r.length), dec: r.dec)

  let tbl = tableName.toLowerAscii().replace(" ", "_")
  if modify and wa.inUse:
    ## Add new columns (SQLite can't drop/reorder without recreation)
    let existNames = wa.fields.mapIt(it.name.toUpperAscii())
    for f in fields:
      if f.name.toUpperAscii() notin existNames:
        let defVal = case f.ftype
          of ftChar, ftDate, ftMemo: "''"
          else: "0"
        try:
          wa.db.exec(sql("ALTER TABLE " & wa.tableName &
            " ADD COLUMN " & f.name & " " & f.fieldTypeSql & " DEFAULT " & defVal))
        except: discard
    wa.fields = readFields(wa.db, wa.tableName)
  else:
    let path = (db.setDefault / tbl) & ".sqlite"
    let newDb = open(path, "", "", "")
    defer: newDb.close()
    createTable(newDb, tbl, fields)
