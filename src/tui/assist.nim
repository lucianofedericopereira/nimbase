## tui/assist.nim — NimBase ASSIST top-bar menu system
##
## A horizontal menu bar with pull-down submenus, mirroring NanoBase 97.01's
## ASSIST interface.  Returns a (menu, item) tuple so the caller can dispatch
## the chosen action.
##
## Layout:
##   Row 0:  top-bar  [ File  Edit  Database  Utilities  Quit ]
##   Rows 1..N: pull-down box for the active menu

import illwill
import std/strutils
import screen

# ---------------------------------------------------------------------------
# Menu data
# ---------------------------------------------------------------------------

type
  AssistItem* = object
    label*:  string     ## displayed text
    action*: string     ## command string returned to caller

  AssistMenu* = object
    title*:  string
    items*:  seq[AssistItem]

  AssistResult* = object
    action*:     string   ## "" = cancelled
    needsInput*: bool     ## true = caller should prompt for args

proc buildMenus(): seq[AssistMenu] =
  @[
    AssistMenu(title: "File", items: @[
      AssistItem(label: "Use database...",     action: "USE"),
      AssistItem(label: "Close database",      action: "CLOSE"),
      AssistItem(label: "Set default...",      action: "SET DEFAULT TO"),
      AssistItem(label: "Set procedure...",    action: "SET PROCEDURE TO"),
      AssistItem(label: "Save variables...",   action: "SAVE TO"),
      AssistItem(label: "Restore vars...",     action: "RESTORE FROM"),
      AssistItem(label: "Type file...",        action: "TYPE"),
      AssistItem(label: "Dir listing...",      action: "DIR"),
      AssistItem(label: "Run command...",      action: "RUN"),
      AssistItem(label: "────────────────",    action: ""),
      AssistItem(label: "Quit NimBase",        action: "QUIT"),
    ]),
    AssistMenu(title: "Edit", items: @[
      AssistItem(label: "Append record",       action: "APPEND BLANK"),
      AssistItem(label: "Replace field...",    action: "REPLACE"),
      AssistItem(label: "Delete record",       action: "DELETE"),
      AssistItem(label: "Recall record",       action: "RECALL"),
      AssistItem(label: "Pack file",           action: "PACK"),
      AssistItem(label: "Zap all records",     action: "ZAP"),
      AssistItem(label: "────────────────",    action: ""),
      AssistItem(label: "Clear memory",        action: "CLEAR MEMORY"),
      AssistItem(label: "Release vars...",     action: "RELEASE ALL"),
    ]),
    AssistMenu(title: "Database", items: @[
      AssistItem(label: "Browse",              action: "BROWSE"),
      AssistItem(label: "List records",        action: "LIST"),
      AssistItem(label: "Display records",     action: "DISPLAY"),
      AssistItem(label: "────────────────",    action: ""),
      AssistItem(label: "Go top",              action: "GO TOP"),
      AssistItem(label: "Go bottom",           action: "GO BOTTOM"),
      AssistItem(label: "Skip forward",        action: "SKIP"),
      AssistItem(label: "Skip back",           action: "SKIP -1"),
      AssistItem(label: "Seek...",             action: "SEEK"),
      AssistItem(label: "Locate...",           action: "LOCATE FOR"),
      AssistItem(label: "────────────────",    action: ""),
      AssistItem(label: "Count records",       action: "? RECCOUNT()"),
      AssistItem(label: "Record number",       action: "? RECNO()"),
      AssistItem(label: "Report form",         action: "REPORT FORM"),
    ]),
    AssistMenu(title: "Structure", items: @[
      AssistItem(label: "Create table...",     action: "CREATE"),
      AssistItem(label: "Modify structure",    action: "MODIFY STRUCTURE"),
      AssistItem(label: "Copy structure...",   action: "COPY STRUCTURE TO"),
      AssistItem(label: "Sort to...",          action: "SORT TO"),
      AssistItem(label: "────────────────",    action: ""),
      AssistItem(label: "Erase file...",       action: "ERASE"),
      AssistItem(label: "Rename file...",      action: "RENAME"),
    ]),
    AssistMenu(title: "Index", items: @[
      AssistItem(label: "Create index...",     action: "INDEX ON"),
      AssistItem(label: "Reindex",             action: "REINDEX"),
      AssistItem(label: "Set order...",        action: "SET ORDER TO"),
      AssistItem(label: "Set filter...",       action: "SET FILTER TO"),
      AssistItem(label: "Clear filter",        action: "SET FILTER TO"),
    ]),
    AssistMenu(title: "Quit", items: @[
      AssistItem(label: "Exit to REPL",        action: ""),
      AssistItem(label: "Quit NimBase",        action: "QUIT"),
    ]),
  ]

# ---------------------------------------------------------------------------
# Rendering helpers
# ---------------------------------------------------------------------------

proc renderTopBar(menus: seq[AssistMenu], cur: int) =
  ## Draw the top bar across row 0
  var line = " "
  var positions: seq[int]
  for i, m in menus:
    positions.add line.len
    if i == cur:
      line &= "  " & m.title & "  "
    else:
      line &= "  " & m.title & "  "
  line = line.alignLeft(gCols)
  # Draw whole bar in cyan background
  gTb.setForegroundColor(fgBlack)
  gTb.setBackgroundColor(bgCyan)
  gTb.write(0, 0, line)
  gTb.setBackgroundColor(bgBlack)
  # Highlight current menu title in inverse
  if cur >= 0 and cur < menus.len:
    var x = 1
    for i in 0..<cur:
      x += menus[i].title.len + 4
    let text = "  " & menus[cur].title & "  "
    gTb.setForegroundColor(fgCyan)
    gTb.setBackgroundColor(bgBlack)
    gTb.write(x, 0, text)
    gTb.setBackgroundColor(bgBlack)

proc renderDropdown(menu: AssistMenu, topBarX: int, curItem: int) =
  ## Draw pull-down box below topBarX
  let w = 22
  let h = menu.items.len + 2
  let row = 1
  let col = max(0, min(topBarX, gCols - w - 1))

  # Draw box
  drawBox(row, col, row + h - 1, col + w - 1, false)

  # Items — always write exactly (w-2) columns so no old chars survive
  let inner = w - 2
  for i, item in menu.items:
    let r = row + 1 + i
    if item.label.startsWith("─"):
      ## Separator: generate directly to avoid UTF-8 byte/rune mismatch
      printAt(r, col + 1, "─".repeat(inner), "B/N")
    else:
      ## Pad/truncate to exactly inner cols (all labels are ASCII)
      let text = item.label.alignLeft(inner)[0..<min(item.label.alignLeft(inner).len, inner)]
      if i == curItem:
        printAtInverse(r, col + 1, text)
      else:
        printAt(r, col + 1, text, "W/N")

# ---------------------------------------------------------------------------
# Main ASSIST loop
# ---------------------------------------------------------------------------

proc runAssist*(): AssistResult =
  ## Show the ASSIST menu. Returns the action string of the chosen item,
  ## or "" if the user cancelled.
  let menus = buildMenus()
  var curMenu = 0
  var curItem = 0
  var inDropdown = false

  # Compute X positions of each menu title on the top bar
  proc menuX(idx: int): int =
    var x = 1
    for i in 0..<idx: x += menus[i].title.len + 4
    x

  proc render() =
    ## Full buffer clear so no ghost chars survive menu navigation
    gTb.clear()
    renderTopBar(menus, curMenu)
    if inDropdown:
      renderDropdown(menus[curMenu], menuX(curMenu), curItem)
    flushScreen()

  render()

  while true:
    let k = nimGetKey()
    case k
    of Key.Escape:
      return AssistResult(action: "")

    of Key.Enter:
      if inDropdown:
        let item = menus[curMenu].items[curItem]
        if item.label.startsWith("─"):
          discard  # separator — ignore
        elif item.action == "":
          return AssistResult(action: "")  # e.g. "Exit to REPL"
        else:
          let needsInput = item.action in ["USE", "INDEX ON", "SET DEFAULT TO",
                                           "SET ORDER TO", "SEEK", "LOCATE FOR",
                                           "SAVE TO", "RESTORE FROM", "TYPE",
                                           "RUN"]
          return AssistResult(action: item.action, needsInput: needsInput)
      else:
        inDropdown = true
        curItem = 0
        render()

    of Key.Left:
      if curMenu > 0: dec curMenu
      else: curMenu = menus.len - 1
      curItem = 0
      render()

    of Key.Right:
      if curMenu < menus.len - 1: inc curMenu
      else: curMenu = 0
      curItem = 0
      render()

    of Key.Up:
      if inDropdown:
        let items = menus[curMenu].items
        var n = curItem
        var tries = items.len
        while tries > 0:
          n = if n > 0: n - 1 else: items.len - 1
          if not items[n].label.startsWith("─"): break
          dec tries
        curItem = n
        render()

    of Key.Down:
      if not inDropdown:
        inDropdown = true
        curItem = 0
        ## Skip leading separator if any
        let items = menus[curMenu].items
        while curItem < items.len - 1 and items[curItem].label.startsWith("─"):
          inc curItem
        render()
      else:
        let items = menus[curMenu].items
        var n = curItem
        var tries = items.len
        while tries > 0:
          n = if n < items.len - 1: n + 1 else: 0
          if not items[n].label.startsWith("─"): break
          dec tries
        curItem = n
        render()

    of Key.F10:
      return AssistResult(action: "")

    else:
      ## First-letter hotkey for top-bar menus
      let code = ord(k)
      if code >= 32 and code <= 126:
        let ch = char(code).toUpperAscii()
        for i, m in menus:
          if m.title.len > 0 and m.title[0].toUpperAscii() == ch:
            curMenu = i
            curItem = 0
            inDropdown = true
            render()
            break
