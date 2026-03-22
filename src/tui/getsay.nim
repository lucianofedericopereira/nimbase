## tui/getsay.nim — NimBase @ SAY / @ GET / READ implementation
## READ activates the list of accumulated GET fields as an edit form.
## Navigation: Tab/ShiftTab to move between fields, Enter to accept, Esc to abort.

import illwill
import std/strutils
import screen
import ../ast

# ---------------------------------------------------------------------------
# Picture helpers — picture-aware buffer management
#
# The GET buffer is picture-shaped (same length as the template).
# Literal positions (anything that is not 9/A/X/!/L/N) are pre-filled with
# the literal character and are skipped by the cursor.
# ---------------------------------------------------------------------------

proc picIsEditable(pic: string, pos: int): bool =
  pos < pic.len and pic[pos] in {'9', 'A', 'X', '!', 'L', 'N'}

proc pictureInitBuf*(pic: string, rawVal: string): string =
  ## Build a picture-shaped buffer. Literal positions get their literal char.
  ## Editable positions are filled from rawVal (sequentially), then spaces.
  result = newString(pic.len)
  var ri = 0
  for i in 0..<pic.len:
    if picIsEditable(pic, i):
      result[i] = if ri < rawVal.len: rawVal[ri] else: ' '
      inc ri
    else:
      result[i] = pic[i]

proc pictureExtractRaw*(pic: string, formatted: string): string =
  ## Extract only the editable-position chars from a picture-formatted string.
  for i in 0..<min(pic.len, formatted.len):
    if picIsEditable(pic, i):
      result.add formatted[i]

proc pictureNextEdit(pic: string, pos: int): int =
  var p = pos
  while p < pic.len and not picIsEditable(pic, p): inc p
  p

proc picturePrevEdit(pic: string, pos: int): int =
  var p = pos - 1
  while p >= 0 and not picIsEditable(pic, p): dec p
  p

proc pictureApplyChar(pic: string, pos: int, ch: char): char =
  ## Validate and transform ch for template position pos. Returns '\0' if rejected.
  if not picIsEditable(pic, pos): return '\0'
  case pic[pos]
  of '9': return if ch.isDigit: ch else: '\0'
  of 'A': return if ch.isAlphaAscii: ch else: '\0'
  of 'X': return ch
  of '!': return ch.toUpperAscii()
  of 'L': return if ch in {'T','t','Y','y','1'}: 'T'
                 elif ch in {'F','f','N','n','0'}: 'F'
                 else: '\0'
  of 'N': return if ch.isDigit or ch in {'+','-'}: ch else: '\0'
  else: return '\0'

proc picWidth*(pic: string): int =
  ## Return the display width implied by a PICTURE mask
  if pic.len == 0: return 0
  var t = pic
  if t.startsWith("@"):
    let sp = t.find(' ')
    if sp >= 0: t = t[sp+1..^1] else: return 0
  t.len

# ---------------------------------------------------------------------------
# GET field runtime descriptor
# ---------------------------------------------------------------------------

type
  ActiveGet* = object
    row*, col*:    int
    varName*:      string
    picture*:      string
    color*:        string
    width*:        int     ## fixed display width (= picture.len when pic present)
    value*:        string  ## picture-shaped buffer: literals pre-placed, editables typed
    curPos*:       int     ## cursor at an editable position (or first editable)
    modified*:     bool
    validFn*:      proc(): bool   ## nil = always valid
    whenFn*:       proc(): bool   ## nil = always show

proc renderGet*(g: ActiveGet, focused: bool) =
  ## Buffer IS the formatted value — display it directly.
  if focused:
    printAtInverse(g.row, g.col, g.value)
  else:
    printAtFg(g.row, g.col, g.value, fgWhite)

# ---------------------------------------------------------------------------
# READ — activate GET fields as an edit form
# ---------------------------------------------------------------------------

proc initGetBuf(picture: string, curVal: string, width: int): tuple[buf: string, pos: int] =
  if picture.len > 0:
    let raw = pictureExtractRaw(picture, curVal)
    result.buf = pictureInitBuf(picture, raw)
    result.pos = pictureNextEdit(picture, 0)
  else:
    result.buf = (curVal & " ".repeat(width))[0..<width]
    result.pos = 0

proc doRead*(gets: var seq[ActiveGet]): bool =
  ## Clipper overwrite mode with picture-aware cursor.
  ## Cursor skips literal positions; typing validates per template char.
  if gets.len == 0: return true
  var cur = 0

  template renderAll() =
    for i in 0..<gets.len:
      gets[i].renderGet(i == cur)

  renderAll()
  flushScreen()

  while true:
    let k = nimGetKey()
    case k
    of Key.Escape:
      return false

    of Key.Enter:
      if gets[cur].validFn != nil and not gets[cur].validFn():
        continue
      return true

    of Key.Tab, Key.Down:
      # Check VALID on current before leaving
      if gets[cur].validFn != nil and not gets[cur].validFn():
        continue  # stay on current field
      gets[cur].renderGet(false)
      var next = (cur + 1) mod gets.len
      var guard = 0
      while gets[next].whenFn != nil and not gets[next].whenFn() and guard < gets.len:
        next = (next + 1) mod gets.len
        inc guard
      cur = next
      gets[cur].renderGet(true)
      flushScreen()

    of Key.Up:
      # Check VALID on current before leaving
      if gets[cur].validFn != nil and not gets[cur].validFn():
        continue  # stay on current field
      gets[cur].renderGet(false)
      var prev = (cur - 1 + gets.len) mod gets.len
      var guard = 0
      while gets[prev].whenFn != nil and not gets[prev].whenFn() and guard < gets.len:
        prev = (prev - 1 + gets.len) mod gets.len
        inc guard
      cur = prev
      gets[cur].renderGet(true)
      flushScreen()

    of Key.Backspace:
      let pic = gets[cur].picture
      let prev = if pic.len > 0: picturePrevEdit(pic, gets[cur].curPos)
                 else: gets[cur].curPos - 1
      if prev >= 0:
        gets[cur].curPos = prev
        gets[cur].value[prev] = if pic.len > 0: ' ' else: ' '
        gets[cur].modified = true
        gets[cur].renderGet(true)
        flushScreen()

    of Key.Home:
      let pic = gets[cur].picture
      gets[cur].curPos = if pic.len > 0: pictureNextEdit(pic, 0) else: 0
      gets[cur].renderGet(true)
      flushScreen()

    of Key.End:
      let pic = gets[cur].picture
      if pic.len > 0:
        ## Find last editable position that has non-space content
        var last = -1
        for i in 0..<pic.len:
          if picIsEditable(pic, i) and gets[cur].value[i] != ' ':
            last = i
        let nextAfter = pictureNextEdit(pic, last + 1)
        gets[cur].curPos = if nextAfter < pic.len: nextAfter
                           else:
                             var p = pic.len - 1
                             while p >= 0 and not picIsEditable(pic, p): dec p
                             max(p, 0)
      else:
        var last = gets[cur].width - 1
        while last > 0 and gets[cur].value[last] == ' ': dec last
        gets[cur].curPos = min(last + 1, gets[cur].width - 1)
      gets[cur].renderGet(true)
      flushScreen()

    else:
      let code = ord(k)
      if code >= 32 and code <= 126:
        let pic  = gets[cur].picture
        let pos  = gets[cur].curPos
        let validated =
          if pic.len > 0: pictureApplyChar(pic, pos, char(code))
          else: (if pos < gets[cur].width: char(code) else: '\0')
        if validated != '\0':
          gets[cur].value[pos] = validated
          let next = if pic.len > 0: pictureNextEdit(pic, pos + 1) else: pos + 1
          if next < gets[cur].width:
            gets[cur].curPos = next
          gets[cur].modified = true
          gets[cur].renderGet(true)
          flushScreen()

# ---------------------------------------------------------------------------
# High-level SAY / GET interface called by the interpreter
# ---------------------------------------------------------------------------

var pendingGets*: seq[ActiveGet]

proc say*(row, col: int, text, colorStr: string) =
  printAt(row, col, text, if colorStr.len > 0: colorStr else: "W/N")

proc addGet*(row, col: int, varName, picture, color: string, curVal: string,
             validFn: proc(): bool = nil, whenFn: proc(): bool = nil) =
  let w = if picture.len > 0: picWidth(picture) else: max(10, curVal.len)
  let (buf, startPos) = initGetBuf(picture, curVal, w)
  pendingGets.add ActiveGet(
    row: row, col: col, varName: varName,
    picture: picture, color: color,
    width: w, value: buf, curPos: startPos, modified: false,
    validFn: validFn, whenFn: whenFn)

proc read*(getValue: proc(name: string): string,
           setValue: proc(name: string, v: string)): bool =
  if pendingGets.len == 0: return true
  var gets = pendingGets
  pendingGets = @[]

  for i in 0..<gets.len:
    let (buf, startPos) = initGetBuf(gets[i].picture, getValue(gets[i].varName), gets[i].width)
    gets[i].value  = buf
    gets[i].curPos = startPos

  let accepted = doRead(gets)

  if accepted:
    for g in gets:
      if g.modified:
        setValue(g.varName, g.value)

  accepted

proc clearGets*() =
  pendingGets = @[]
