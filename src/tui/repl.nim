## tui/repl.nim — NimBase interactive dot-command REPL
##
## Layout (bottom 4 rows):
##   row  gRows-4   ─── separator ───────────────────────────────────────
##   row  gRows-3   [F1=Help|F2=Browse|F3=List|F5=Use|F7=<|F8=>|F10=Menu]
##   row  gRows-2   status: Area:1  ALIAS  Rec: N/T  BOF/EOF
##   row  gRows-1   . cmdBuf   (block cursor shown on current char)
##   rows 0..N-5   scrollable output

import illwill
import std/[strutils, sequtils]
import screen
import assist
import browse
import ../interpreter
import ../parser
import ../ast
import ../workarea

# ---------------------------------------------------------------------------
# F-key labels — pure ASCII so illwill column math is exact
# ---------------------------------------------------------------------------

type FkeyDef = tuple[label: string, hint: string]
const Fkeys: array[10, FkeyDef] = [
  ("F1", "Help"),
  ("F2", "Browse"),
  ("F3", "List"),
  ("F4", "Edit"),
  ("F5", "Use"),
  ("F6", "Index"),
  ("F7", "<Rec"),
  ("F8", "Rec>"),
  ("F9", "Append"),
  ("F10","Menu"),
]

proc buildFkeyBar(): string =
  var parts: seq[string]
  for fk in Fkeys:
    parts.add fk.label & "=" & fk.hint
  " " & parts.join(" | ")

# ---------------------------------------------------------------------------
# Parse a single REPL line
# ---------------------------------------------------------------------------

proc parseReplLine(line: string): seq[Stmt] =
  parse(line).stmts

# ---------------------------------------------------------------------------
# Status bar text
# ---------------------------------------------------------------------------

proc statusText(interp: Interpreter): string =
  let wa = interp.db.wa()
  if not wa.inUse:
    return " Area:" & $interp.db.current & "  [no table open]"
  let alias = if wa.alias.len > 0: wa.alias else: wa.tableName
  var flags = ""
  if wa.atBof: flags &= " BOF"
  if wa.atEof: flags &= " EOF"
  " Area:" & $interp.db.current & "  " & alias &
    "  Rec:" & $(wa.cursor+1) & "/" & $wa.rowids.len & flags

# ---------------------------------------------------------------------------
# Output scroll state
# ---------------------------------------------------------------------------

type ReplState = object
  output:   seq[string]
  cmdBuf:   string
  curPos:   int         ## cursor within cmdBuf
  history:  seq[string]
  histIdx:  int         ## -1 = new line
  scrollOff:int         ## how many lines from bottom (0 = show tail)
  running:  bool

# ---------------------------------------------------------------------------
# Main REPL
# ---------------------------------------------------------------------------

proc runRepl*(interp: Interpreter) =
  var st = ReplState(histIdx: -1, running: true)

  # Intercept qout → output buffer
  interp.tui.qout = proc(text: string, newline: bool) =
    st.output.add text

  # Row helpers
  template sepRow():    int = gRows - 4
  template fkeyRow():   int = gRows - 3
  template statusRow(): int = gRows - 2
  template promptRow(): int = gRows - 1
  template outRows():   int = gRows - 4

  let fkBar = buildFkeyBar().alignLeft(gCols)[0..<gCols]

  # ── Rendering ─────────────────────────────────────────────────────────
  proc renderOutput() =
    let avail = outRows()
    let total = st.output.len
    let base  = max(0, total - avail - st.scrollOff)
    for r in 0..<avail:
      let idx = base + r
      let line = if idx < total: st.output[idx] else: ""
      printAt(r, 0, line.alignLeft(gCols), "W/N")

  proc renderSep() =
    printAt(sepRow(), 0, "-".repeat(gCols), "B/N")

  proc renderFkeys() =
    ## Draw entire bar in one write (pure ASCII = 1 byte per column, safe)
    gTb.setForegroundColor(fgBlack)
    gTb.setBackgroundColor(bgCyan)
    gTb.write(0, fkeyRow(), fkBar)
    gTb.setBackgroundColor(bgBlack)
    gTb.setForegroundColor(fgWhite)

  proc renderStatus() =
    printAt(statusRow(), 0, statusText(interp).alignLeft(gCols), "GR/N")

  proc renderPrompt() =
    ## Draw prompt with visible block cursor at curPos
    let prefix = ". "
    let before = st.cmdBuf[0..<st.curPos]
    let atCur  = if st.curPos < st.cmdBuf.len: $st.cmdBuf[st.curPos] else: " "
    let after  = if st.curPos < st.cmdBuf.len: st.cmdBuf[st.curPos+1..^1] else: ""
    ## Blank the row first
    printAt(promptRow(), 0, " ".repeat(gCols), "W/N")
    printAt(promptRow(), 0, prefix, "W+/N")
    let px = prefix.len
    printAt(promptRow(), px, before, "W+/N")
    let cx = px + before.len
    if cx < gCols: printAtInverse(promptRow(), cx, atCur)
    if after.len > 0 and cx + 1 < gCols:
      printAt(promptRow(), cx + 1, after, "W+/N")

  proc render() =
    renderOutput()
    renderSep()
    renderFkeys()
    renderStatus()
    renderPrompt()
    flushScreen()

  # ── Execute a command (shared) ─────────────────────────────────────────
  proc execLine(line: string) =
    let upper = line.toUpperAscii().strip()
    st.output.add ". " & line
    st.scrollOff = 0   ## scroll to bottom on new output

    if upper in ["QUIT", "EXIT"]:
      st.running = false; return
    if upper in ["CLEAR", "CLS"]:
      st.output = @[]; return
    if upper == "ASSIST":
      let saved = saveScreen()
      let res = runAssist()
      restoreScreen(saved)
      if res.action.len > 0:
        st.cmdBuf = res.action & (if res.needsInput: " " else: "")
        st.curPos = st.cmdBuf.len
      return

    try:
      let stmts = parseReplLine(line)
      if stmts.len == 0: st.output.add "(empty)"
      else:
        for stmt in stmts:
          interp.exec(stmt)
          interp.signal = sigNone
    except ParseError as e:
      st.output.add "Parse error: " & e.msg
    except Exception as e:
      st.output.add "Error: " & e.msg

  proc doAssist() =
    let saved = saveScreen()
    clearScreen()
    let res = runAssist()
    restoreScreen(saved)
    if res.action.len > 0:
      if res.needsInput:
        st.cmdBuf = res.action & " "; st.curPos = st.cmdBuf.len
        renderPrompt(); flushScreen()
      else:
        execLine(res.action)
        render()
    else:
      render()

  # ── Initial screen ─────────────────────────────────────────────────────
  clearScreen()
  st.output.add "NimBase  -- dot command REPL  (Ctrl+W or F10 = Menu)"
  st.output.add "Type commands at the . prompt.  QUIT to exit."
  st.output.add ""
  render()

  # ── Event loop ─────────────────────────────────────────────────────────
  while st.running:
    let k = nimGetKey()

    case k

    of Key.Enter:
      let line = st.cmdBuf.strip()
      st.cmdBuf = ""; st.curPos = 0; st.histIdx = -1
      if line.len > 0:
        if st.history.len == 0 or st.history[^1] != line:
          st.history.add line
        execLine(line)
      render()

    of Key.Backspace:
      if st.curPos > 0:
        st.cmdBuf = st.cmdBuf[0..<st.curPos-1] & st.cmdBuf[st.curPos..^1]
        dec st.curPos
        renderPrompt(); flushScreen()

    of Key.Delete:
      if st.curPos < st.cmdBuf.len:
        st.cmdBuf = st.cmdBuf[0..<st.curPos] & st.cmdBuf[st.curPos+1..^1]
        renderPrompt(); flushScreen()

    of Key.Escape:
      st.cmdBuf = ""; st.curPos = 0
      renderPrompt(); flushScreen()

    of Key.Left:
      if st.curPos > 0: dec st.curPos
      renderPrompt(); flushScreen()

    of Key.Right:
      if st.curPos < st.cmdBuf.len: inc st.curPos
      renderPrompt(); flushScreen()

    of Key.Home:
      st.curPos = 0
      renderPrompt(); flushScreen()

    of Key.End:
      st.curPos = st.cmdBuf.len
      renderPrompt(); flushScreen()

    of Key.Up:
      ## With empty cmdBuf: history nav. Otherwise: scroll output
      if st.cmdBuf.len == 0 and st.history.len > 0:
        if st.histIdx == -1: st.histIdx = st.history.len - 1
        elif st.histIdx > 0: dec st.histIdx
        st.cmdBuf = st.history[st.histIdx]; st.curPos = st.cmdBuf.len
        renderPrompt(); flushScreen()
      else:
        ## scroll output up
        let maxScroll = max(0, st.output.len - outRows())
        if st.scrollOff < maxScroll:
          inc st.scrollOff
          renderOutput(); flushScreen()

    of Key.Down:
      if st.histIdx >= 0 and st.cmdBuf.len > 0:
        inc st.histIdx
        if st.histIdx >= st.history.len:
          st.histIdx = -1; st.cmdBuf = ""
        else:
          st.cmdBuf = st.history[st.histIdx]
        st.curPos = st.cmdBuf.len
        renderPrompt(); flushScreen()
      elif st.scrollOff > 0:
        dec st.scrollOff
        renderOutput(); flushScreen()

    of Key.PageUp:
      let ps = outRows() div 2
      let maxScroll = max(0, st.output.len - outRows())
      st.scrollOff = min(st.scrollOff + ps, maxScroll)
      renderOutput(); flushScreen()

    of Key.PageDown:
      st.scrollOff = max(0, st.scrollOff - outRows() div 2)
      renderOutput(); flushScreen()

    # ── Function keys ──────────────────────────────────────────────────
    of Key.F1:
      st.output.add "--- Help ---------------------------------------------------"
      st.output.add "F1=Help  F2=Browse  F3=List  F4=Edit  F5=Use  F6=Index"
      st.output.add "F7=<Rec  F8=Rec>  F9=Append  F10/Ctrl+W=Menu"
      st.output.add "Up/Down=history(empty buf) or scroll output"
      st.output.add "Left/Right/Home/End=move cursor  Del=delete at cursor"
      st.output.add "Commands: USE f  LIST [FOR cond]  GO TOP/BOTTOM/n  SKIP [n]"
      st.output.add "  SEEK e  LOCATE FOR c  APPEND BLANK  REPLACE f WITH v"
      st.output.add "  DELETE  RECALL  PACK  ZAP  CLOSE  SELECT n"
      st.output.add "  BEGIN SEQUENCE...RECOVER USING e...END SEQUENCE"
      st.output.add "  RUN cmd  TYPE file  DIR [mask]  CLEAR MEMORY  RELEASE v"
      st.output.add "------------------------------------------------------------"
      render()

    of Key.F2:
      let wa = interp.db.wa()
      if wa.inUse:
        let saved = saveScreen()
        discard runBrowse(wa, 0, 0, gRows, gCols)
        restoreScreen(saved)
        render()
      else:
        st.output.add "No table open.  Use: USE tablename"
        render()

    of Key.F3:
      execLine("LIST"); render()

    of Key.F4:
      let wa = interp.db.wa()
      if wa.inUse:
        let saved = saveScreen()
        discard runBrowse(wa, 0, 0, gRows, gCols)
        restoreScreen(saved); render()
      else:
        st.output.add "No table open."; render()

    of Key.F5:
      st.cmdBuf = "USE "; st.curPos = st.cmdBuf.len
      renderPrompt(); flushScreen()

    of Key.F6:
      st.cmdBuf = "INDEX ON "; st.curPos = st.cmdBuf.len
      renderPrompt(); flushScreen()

    of Key.F7:
      execLine("SKIP -1"); render()

    of Key.F8:
      execLine("SKIP"); render()

    of Key.F9:
      execLine("APPEND BLANK"); render()

    of Key.F10:
      doAssist()

    of Key.CtrlW:
      ## Ctrl+W as alternative ASSIST trigger (F10 is intercepted by many DEs)
      doAssist()

    of Key.Mouse: discard  ## mapped to keyboard keys in nimGetKey()

    else:
      ## Accept only genuine printable ASCII characters
      ## Use the Key enum value range: Key.Space (32) through Key.Tilde (126)
      let code = ord(k)
      if code >= 32 and code <= 126:
        let ch = char(code)
        st.cmdBuf = st.cmdBuf[0..<st.curPos] & ch & st.cmdBuf[st.curPos..^1]
        inc st.curPos
        renderPrompt(); flushScreen()
