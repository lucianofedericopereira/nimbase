## tui/menu.nim — NimBase MENU TO / ACHOICE / PROMPT implementation
## Keyboard-driven menus matching CA-Clipper behaviour.

import illwill
import std/strutils
import screen

# ---------------------------------------------------------------------------
# ACHOICE — highlight-bar selection from a list
## Parameters match Clipper: top, left, bottom, right, items array
# Returns 0-based selected index, or -1 on Esc
# ---------------------------------------------------------------------------

proc achoice*(top, left, bottom, right: int,
              items: seq[string],
              selected: int = 0): int =
  if items.len == 0: return -1

  let visRows = bottom - top + 1
  var cur     = max(0, min(selected, items.len - 1))
  var offset  = 0  ## first visible item index

  proc render() =
    for i in 0..<visRows:
      let idx = offset + i
      let row = top + i
      if idx >= items.len:
        printAt(row, left, " ".repeat(right - left + 1))
      else:
        let text = items[idx].alignLeft(right - left + 1)[0..<(right - left + 1)]
        if idx == cur:
          printAtInverse(row, left, text)
        else:
          printAt(row, left, text)

  # Ensure cur is visible
  proc scrollToCur() =
    if cur < offset: offset = cur
    elif cur >= offset + visRows: offset = cur - visRows + 1

  scrollToCur()
  render()
  flushScreen()

  while true:
    let k = nimGetKey()
    case k
    of Key.Escape:
      return -1

    of Key.Enter:
      return cur

    of Key.Up:
      if cur > 0:
        dec cur
        scrollToCur()
        render(); flushScreen()

    of Key.Down:
      if cur < items.len - 1:
        inc cur
        scrollToCur()
        render(); flushScreen()

    of Key.PageUp:
      cur = max(0, cur - visRows)
      scrollToCur()
      render(); flushScreen()

    of Key.PageDown:
      cur = min(items.len - 1, cur + visRows)
      scrollToCur()
      render(); flushScreen()

    of Key.Home:
      cur = 0; offset = 0
      render(); flushScreen()

    of Key.End:
      cur = items.len - 1
      scrollToCur()
      render(); flushScreen()

    else:
      ## First-letter navigation
      let ch = ($k).toUpperAscii()
      if ch.len == 1 and ch[0] >= 'A' and ch[0] <= 'Z':
        for i in (cur+1)..<items.len:
          if items[i].len > 0 and items[i][0].toUpperAscii() == ch[0]:
            cur = i
            scrollToCur()
            render(); flushScreen()
            break

# ---------------------------------------------------------------------------
# MENU TO — horizontal menu bar from PROMPT list
## Prompts are displayed on a single row, separated by spaces.
## Returns 1-based selected index (Clipper convention).
# ---------------------------------------------------------------------------

proc menuTo*(prompts: seq[string], msgs: seq[string],
             menuRow = 1, msgRow = 23): int =
  if prompts.len == 0: return 0

  var cur = 0

  proc renderBar() =
    var x = 1   ## col 1: leave col 0 for box left border
    for i, p in prompts:
      let text = " " & p & " "
      if i == cur:
        printAtInverse(menuRow, x, text)
      else:
        printAt(menuRow, x, text, "W/N")
      x += text.len + 1
    # Status message — start at col 2, end one before right border (col 78), width 76
    let msgW = 76
    let msgTxt = if msgs.len > cur: msgs[cur] else: ""
    printAt(msgRow, 2, msgTxt.alignLeft(msgW)[0..<msgW])

  renderBar()
  flushScreen()

  while true:
    let k = nimGetKey()
    case k
    of Key.Escape:
      return 0   ## Clipper returns 0 on escape

    of Key.Enter:
      return cur + 1   ## 1-based

    of Key.Left:
      if cur > 0: dec cur
      else: cur = prompts.len - 1
      renderBar(); flushScreen()

    of Key.Right:
      if cur < prompts.len - 1: inc cur
      else: cur = 0
      renderBar(); flushScreen()

    of Key.Home:
      cur = 0
      renderBar(); flushScreen()

    of Key.End:
      cur = prompts.len - 1
      renderBar(); flushScreen()

    else:
      ## Hotkey: first letter of prompt
      let ch = ($k).toUpperAscii()
      if ch.len == 1:
        for i, p in prompts:
          if p.len > 0 and p[0].toUpperAscii() == ch[0]:
            cur = i
            renderBar(); flushScreen()
            break

# ---------------------------------------------------------------------------
# WAIT / ACCEPT / INPUT helper
# ---------------------------------------------------------------------------

proc waitKey*(msg: string): string =
  if msg.len > 0:
    printAt(gRows - 2, 0, msg & " ")
  flushScreen()
  while true:
    let k = nimGetKey()
    if k != Key.None:
      return $k
  ""
