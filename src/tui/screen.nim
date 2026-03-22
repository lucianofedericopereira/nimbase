## tui/screen.nim — NimBase illwill screen primitives
##
## Buffer model: one persistent TerminalBuffer (gTb) acts as the virtual
## screen matrix. All printAt/drawBox calls write into it without sending
## anything to the terminal. Call flushScreen() once to display the complete
## frame. Interactive widgets (MENU, READ, TBROWSE) call flushScreen() at
## the start of their event loop and after each user keystroke.

import illwill
import std/[strutils, sequtils]

# ---------------------------------------------------------------------------
# Colour mapping — Clipper colour strings → illwill ForegroundColor
# ---------------------------------------------------------------------------

type
  ColorPair* = object
    fg*, bg*: ForegroundColor

proc parseClipperColor*(s: string): ColorPair =
  result = ColorPair(fg: fgWhite, bg: fgBlack)
  let parts = s.toUpperAscii().split('/')
  if parts.len == 0: return

  proc mapColor(c: string): ForegroundColor =
    case c.strip()
    of "N":          fgBlack
    of "B":          fgBlue
    of "G":          fgGreen
    of "BG", "G+":   fgGreen
    of "R":          fgRed
    of "BR", "R+":   fgRed
    of "RB":         fgMagenta
    of "W":          fgWhite
    of "W+":         fgWhite
    of "GR", "GR+":  fgYellow
    of "BB", "B+":   fgCyan
    else:            fgWhite

  result.fg = mapColor(parts[0])
  if parts.len >= 2:
    result.bg = mapColor(parts[1])

# ---------------------------------------------------------------------------
# Screen state + persistent buffer
# ---------------------------------------------------------------------------

type
  SavedScreen* = object
    buf*: TerminalBuffer

var
  gRows*, gCols*: int
  gInitialised* = false
  gTb*: TerminalBuffer     ## persistent virtual screen matrix
  gMouseOn = false
  gLastKey*: int = 0       ## last key code returned by nimGetKey (Clipper LASTKEY())

proc flushScreen*() =
  ## Send the current buffer contents to the terminal (one diff per call).
  gTb.display()

# ---------------------------------------------------------------------------
# Custom key + SGR mouse reader (illwill's Linux path doesn't handle mouse)
# ---------------------------------------------------------------------------

when defined(posix):
  from posix import Timeval, Time, TFdSet, FD_ZERO, FD_SET, FD_ISSET,
                   select, STDIN_FILENO, read

  var gNimMouse: MouseInfo
  var gNimScrollHoriz = false  ## true when pb indicates horizontal scroll (66/67)

  const
    MouseEnable  = "\x1b[?1002h\x1b[?1006h"   ## button-event tracking + SGR coords
    MouseDisable = "\x1b[?1002l\x1b[?1006l"

  proc mouseOn() =
    stdout.write(MouseEnable)
    stdout.flushFile()

  proc mouseOff() =
    stdout.write(MouseDisable)
    stdout.flushFile()

  proc stdinReady(ms: int): bool =
    var tv: Timeval
    tv.tv_sec = Time(ms div 1000)
    tv.tv_usec = int32(1000 * (ms mod 1000))
    var fds: TFdSet
    FD_ZERO(fds)
    FD_SET(STDIN_FILENO, fds)
    discard select(STDIN_FILENO + 1, fds.addr, nil, nil, tv.addr)
    FD_ISSET(STDIN_FILENO, fds) != 0

  proc readByte(): int =
    var ch: char
    if read(STDIN_FILENO, ch.addr, 1) > 0: ord(ch) else: -1

  proc parseSgrMouse(pb, mx, my: int, press: bool) =
    gNimMouse.x = mx - 1
    gNimMouse.y = my - 1
    gNimMouse.scroll = (pb and 64) != 0
    gNimScrollHoriz  = (pb and 66) == 66  ## bit1 set alongside bit6 = horiz scroll
    if gNimMouse.scroll:
      gNimMouse.button = MouseButton.mbNone
      gNimMouse.scrollDir = if (pb and 1) != 0: ScrollDirection.sdDown
                            else: ScrollDirection.sdUp
    else:
      case (pb and 3)
      of 0: gNimMouse.button = MouseButton.mbLeft
      of 1: gNimMouse.button = MouseButton.mbMiddle
      of 2: gNimMouse.button = MouseButton.mbRight
      else: gNimMouse.button = MouseButton.mbNone
      gNimMouse.scrollDir = ScrollDirection.sdNone
    gNimMouse.ctrl  = (pb and 16) != 0
    gNimMouse.shift = (pb and 4) != 0
    gNimMouse.move  = (pb and 32) != 0
    gNimMouse.action = if press: MouseButtonAction.mbaPressed
                       else: MouseButtonAction.mbaReleased

  proc mouseToKey(): Key =
    ## Map parsed mouse event to a keyboard equivalent.
    if gNimMouse.scroll:
      if gNimScrollHoriz:
        return if gNimMouse.scrollDir == ScrollDirection.sdDown: Key.Right else: Key.Left
      else:
        return if gNimMouse.scrollDir == ScrollDirection.sdUp: Key.Up else: Key.Down
    elif gNimMouse.action == MouseButtonAction.mbaPressed:
      case gNimMouse.button
      of MouseButton.mbLeft:  return Key.Enter
      of MouseButton.mbRight: return Key.Escape
      else: return Key.None
    return Key.None

  ## Read digits + optional ';' fields, terminated by term char.
  ## Returns parsed numeric fields, sets termCh.
  proc readSgrFields(termCh: var char): seq[int] =
    var cur = ""
    while stdinReady(100):
      let c = readByte()
      if c < 0: break
      case char(c)
      of '0'..'9': cur &= char(c)
      of ';':
        if cur.len > 0: result.add parseInt(cur); cur = ""
      of 'M', 'm':
        if cur.len > 0: result.add parseInt(cur)
        termCh = char(c); return
      else: return
    # timed out without terminator

  proc nimGetKeyRaw(): Key =
    if not stdinReady(0): return Key.None
    let ch1 = readByte()
    if ch1 < 0: return Key.None

    if ch1 == 0x1b:   # ESC
      if not stdinReady(50): return Key.Escape
      let ch2 = readByte()
      if ch2 < 0: return Key.Escape

      if ch2 == ord('['):
        if not stdinReady(50): return Key.None
        let ch3 = readByte()
        if ch3 < 0: return Key.None

        # SGR Mouse: ESC [ < Pb ; Px ; Py M/m
        if ch3 == ord('<'):
          var term = 'M'
          let fields = readSgrFields(term)
          if fields.len == 3:
            parseSgrMouse(fields[0], fields[1], fields[2], term == 'M')
            return mouseToKey()
          return Key.None

        case char(ch3)
        of 'A': return Key.Up
        of 'B': return Key.Down
        of 'C': return Key.Right
        of 'D': return Key.Left
        of 'F': return Key.End
        of 'H': return Key.Home
        of 'P': return Key.F1
        of 'Q': return Key.F2
        of 'R': return Key.F3
        of 'S': return Key.F4
        of 'M':
          ## X10 legacy mouse: ESC [ M Cb Cx Cy  (raw bytes, each = value+32)
          var b, x, y: int = -1
          if stdinReady(50): b = readByte()
          if stdinReady(50): x = readByte()
          if stdinReady(50): y = readByte()
          if b >= 0 and x >= 0 and y >= 0:
            parseSgrMouse(b - 32, x - 32, y - 32, (b - 32 and 3) != 3)
            return mouseToKey()
          return Key.None
        of '0'..'9':
          ## Collect the rest of a ~-terminated sequence: ESC [ N... ~
          var numStr = $char(ch3)
          while stdinReady(50):
            let c = readByte()
            if c < 0: break
            if char(c) == '~':
              let n = try: parseInt(numStr) except: 0
              case n
              of 1:  return Key.Home
              of 2:  return Key.Insert
              of 3:  return Key.Delete
              of 4:  return Key.End
              of 5:  return Key.PageUp
              of 6:  return Key.PageDown
              of 7:  return Key.Home
              of 8:  return Key.End
              of 11: return Key.F1
              of 12: return Key.F2
              of 13: return Key.F3
              of 14: return Key.F4
              of 15: return Key.F5
              of 17: return Key.F6
              of 18: return Key.F7
              of 19: return Key.F8
              of 20: return Key.F9
              of 21: return Key.F10
              of 23: return Key.F11
              of 24: return Key.F12
              else:  return Key.None
            elif char(c) in '0'..'9':
              numStr &= char(c)
            elif char(c) == ';':
              ## Modifier suffix — discard until ~
              while stdinReady(50):
                let c2 = readByte()
                if c2 < 0 or char(c2) == '~': break
              return Key.None
            else: break
          return Key.None
        else:
          ## Unknown ESC [ X sequence — drain until non-alpha/non-digit to prevent leakage
          while stdinReady(20):
            let c = readByte()
            if c < 0: break
            if char(c) in {'A'..'Z', 'a'..'z', '~'}: break
          return Key.None

      elif ch2 == ord('O'):
        if not stdinReady(50): return Key.None
        let ch3 = readByte()
        if ch3 < 0: return Key.None
        case char(ch3)
        of 'A': return Key.Up
        of 'B': return Key.Down
        of 'C': return Key.Right
        of 'D': return Key.Left
        of 'F': return Key.End
        of 'H': return Key.Home
        of 'P': return Key.F1
        of 'Q': return Key.F2
        of 'R': return Key.F3
        of 'S': return Key.F4
        else: return Key.None

      else:
        return Key.Escape

    ## Regular characters / control codes
    ## Note: with ICRNL on (illwill default), Enter → LF(10), not CR(13)
    case ch1
    of 10, 13:   return Key.Enter
    of 127, 8:   return Key.Backspace
    of 9:        return Key.Tab
    of 1..7, 11..12, 14..26:
      try: return Key(ch1) except: return Key.None
    else:
      try: return Key(ch1) except: return Key.None

  proc nimGetKey*(): Key =
    result = nimGetKeyRaw()
    if result != Key.None: gLastKey = ord(result)

  proc nimGetMouse*(): MouseInfo = gNimMouse

else:
  ## Windows: illwill handles everything
  proc nimGetKey*(): Key =
    let k = getKey()
    if k != Key.None: gLastKey = ord(k)
    k
  proc nimGetMouse*(): MouseInfo = getMouse()

# ---------------------------------------------------------------------------
# Screen lifecycle
# ---------------------------------------------------------------------------

proc initScreen*(mouse = true) =
  illwillInit(fullscreen = true, mouse = false)  ## we manage mouse ourselves
  setControlCHook(proc() {.noconv.} =
    when defined(posix):
      if gMouseOn: mouseOff()
    illwillDeinit()
    showCursor()
    quit(0))
  hideCursor()
  gInitialised = true
  gRows = max(40, terminalHeight())
  gCols = max(132, terminalWidth())
  gTb   = newTerminalBuffer(gCols, gRows)
  gTb.clear()
  gTb.display()
  when defined(posix):
    if mouse:
      mouseOn()
      gMouseOn = true

proc deinitScreen*() =
  when defined(posix):
    if gMouseOn:
      mouseOff()
      gMouseOn = false
  if gInitialised:
    showCursor()
    illwillDeinit()
    gInitialised = false

proc clearScreen*() =
  gTb.clear()
  gTb.display()

var gCurRow*, gCurCol*: int

proc setPos*(row, col: int) =
  gCurRow = row
  gCurCol = col

# ---------------------------------------------------------------------------
# Text output — write to buffer only; caller calls flushScreen()
# ---------------------------------------------------------------------------

proc printAt*(row, col: int, text: string, colorStr = "W/N") =
  let cp = parseClipperColor(colorStr)
  gTb.setForegroundColor(cp.fg)
  gTb.setBackgroundColor(bgBlack)
  gTb.write(col, row, text)

proc printAtFg*(row, col: int, text: string, fg: ForegroundColor) =
  gTb.setForegroundColor(fg)
  gTb.setBackgroundColor(bgBlack)
  gTb.write(col, row, text)

proc printAtInverse*(row, col: int, text: string) =
  ## Highlighted / selected text: black on cyan (Clipper selection bar)
  gTb.setForegroundColor(fgBlack)
  gTb.setBackgroundColor(bgCyan)
  gTb.write(col, row, text)
  gTb.setBackgroundColor(bgBlack)

# ---------------------------------------------------------------------------
# Box drawing
# ---------------------------------------------------------------------------

proc drawBox*(r1, c1, r2, c2: int, dbl: bool = false) =
  let tl = if dbl: "╔" else: "┌"
  let tr = if dbl: "╗" else: "┐"
  let bl = if dbl: "╚" else: "└"
  let br = if dbl: "╝" else: "┘"
  let hz = if dbl: "═" else: "─"
  let vt = if dbl: "║" else: "│"

  if r1 == r2:
    gTb.write(c1, r1, tl & hz.repeat(max(0, c2 - c1 - 1)) & tr)
  else:
    gTb.write(c1, r1, tl & hz.repeat(max(0, c2 - c1 - 1)) & tr)
    gTb.write(c1, r2, bl & hz.repeat(max(0, c2 - c1 - 1)) & br)
    for r in r1+1..<r2:
      gTb.write(c1, r, vt)
      gTb.write(c2, r, vt)

# ---------------------------------------------------------------------------
# Save / restore screen
# ---------------------------------------------------------------------------

proc saveScreen*(): SavedScreen =
  SavedScreen(buf: newTerminalBufferFrom(gTb))

proc restoreScreen*(s: SavedScreen) =
  if s.buf != nil:
    gTb.copyFrom(s.buf)
    gTb.display()

# ---------------------------------------------------------------------------
# SCROLL
# ---------------------------------------------------------------------------

proc scrollRegion*(r1, c1, r2, c2, lines: int) =
  for r in r1..r2:
    gTb.write(c1, r, " ".repeat(c2 - c1 + 1))

# ---------------------------------------------------------------------------
# Key reading (legacy wrappers)
# ---------------------------------------------------------------------------

proc readKey*(timeout: int = -1): Key =
  nimGetKey()

proc getMouseInfo*(): MouseInfo =
  nimGetMouse()

# ---------------------------------------------------------------------------
# ALERT modal popup
# ---------------------------------------------------------------------------

proc alertBox*(msg: string, buttons: seq[string]): int =
  ## Display a centered modal box with message and button bar.
  ## Returns 1-based index of selected button, or 0 on Esc.
  let btns = if buttons.len == 0: @["Ok"] else: buttons
  let msgLines = msg.split('\n')
  let innerW   = max(40, max(msg.len, btns.mapIt(it.len + 4).foldl(a + b + 3)) + 4)
  let boxH     = msgLines.len + 4   ## top border + msg lines + blank + buttons + bottom
  let boxW     = innerW + 2
  let boxR     = max(0, (gRows - boxH) div 2)
  let boxC     = max(0, (gCols - boxW) div 2)

  let saved = saveScreen()
  drawBox(boxR, boxC, boxR + boxH - 1, boxC + boxW - 1, true)

  ## Message lines
  for i, line in msgLines:
    let padded = line.alignLeft(innerW)[0..<min(line.alignLeft(innerW).len, innerW)]
    printAt(boxR + 1 + i, boxC + 1, padded, "W+/N")

  var cur = 0

  proc renderButtons() =
    var bar = ""
    var positions: seq[int]
    for i, b in btns:
      positions.add bar.len
      bar &= "[ " & b & " ]"
      if i < btns.len - 1: bar &= "  "
    let startX = boxC + 1 + max(0, (innerW - bar.len) div 2)
    for i, b in btns:
      let btext = "[ " & b & " ]"
      if i == cur:
        printAtInverse(boxR + boxH - 2, startX + positions[i], btext)
      else:
        printAt(boxR + boxH - 2, startX + positions[i], btext, "W/N")
    flushScreen()

  renderButtons()

  result = 0
  while true:
    let k = nimGetKey()
    case k
    of Key.Escape:
      result = 0; break
    of Key.Enter:
      result = cur + 1; break
    of Key.Left:
      if cur > 0: dec cur; renderButtons()
    of Key.Right:
      if cur < btns.len - 1: inc cur; renderButtons()
    of Key.Tab:
      cur = (cur + 1) mod btns.len; renderButtons()
    else: discard

  restoreScreen(saved)
