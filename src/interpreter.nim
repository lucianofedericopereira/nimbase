## interpreter.nim — NimBase AST executor
## Walks the AST produced by parser.nim and executes each node.
## Database ops delegate to workarea.nim; TUI ops delegate to tui/screen.nim.

import std/[tables, strutils, math, times, sequtils, algorithm, os, json]
import db_connector/db_sqlite
import ast, scope, builtins, workarea, parser, lexer

# ---------------------------------------------------------------------------
# Forward declarations (TUI procs injected at startup to avoid circular deps)
# ---------------------------------------------------------------------------

type
  SayProc*     = proc(row, col: int, text, color: string)
  GetProc*     = proc(fields: seq[GetField], env: Environment): bool
  ClearProc*   = proc()
  BoxProc*     = proc(r1,c1,r2,c2: int, dbl: bool)
  WaitProc*    = proc(msg: string): string
  QOutProc*    = proc(text: string, newline: bool)
  MenuProc*    = proc(prompts: seq[string], msgs: seq[string]): int
  BrowseProc*  = proc(wa: WorkArea, db: DbEnv, topRow, leftCol, rows, cols: int)
  AChoiceProc* = proc(top, left, bottom, right: int, items: seq[string]): int
  ScrollProc*     = proc(r1,c1,r2,c2,lines: int)
  StructProc*     = proc(db: DbEnv, tableName: string, modify: bool)
  SaveScreenProc* = proc(): int
  RestoreScrnProc* = proc(handle: int)
  MaxRowProc*     = proc(): int
  MaxColProc*     = proc(): int
  InkeyProc*      = proc(wait: bool): int
  AlertProc*      = proc(msg: string, buttons: seq[string]): int
  SetCursorProc*  = proc(n: int)
  SetPosProc*     = proc(r, c: int)
  LastKeyProc*    = proc(): int
  NextKeyProc*    = proc(): int
  VoidProc*       = proc()

  TuiHooks* = object
    say*:          SayProc
    get*:          GetProc
    clear*:        ClearProc
    box*:          BoxProc
    wait*:         WaitProc
    qout*:         QOutProc
    menu*:         MenuProc
    browse*:       BrowseProc
    achoice*:      AChoiceProc
    scroll*:       ScrollProc
    struct*:       StructProc
    savescreen*:   SaveScreenProc
    restorescreen*:RestoreScrnProc
    maxrow*:       MaxRowProc
    maxcol*:       MaxColProc
    inkey*:        InkeyProc
    alert*:        AlertProc
    setcursor*:    SetCursorProc
    setpos*:       SetPosProc
    lastkey*:      LastKeyProc
    nextkey*:      NextKeyProc
    row*:          MaxRowProc   ## reuse proc(): int type
    col*:          MaxRowProc
    deinit*:       VoidProc    ## suspend TUI (for external editor)
    reinit*:       VoidProc    ## resume TUI after external editor

# ---------------------------------------------------------------------------
# Interpreter state
# ---------------------------------------------------------------------------

type
  Signal* = enum
    sigNone, sigReturn, sigExit, sigLoop, sigQuit

  Interpreter* = ref object
    env*:      Environment
    db*:       DbEnv
    tui*:      TuiHooks
    routines*: Table[string, Stmt]   ## name → sProcDef / sFuncDef node
    retVal*:   Value
    signal*:   Signal
    ## PROMPT / MENU TO state
    prompts*:  seq[string]
    promptMsgs*: seq[string]
    ## LOCATE state
    locCondExpr*: Expr
    locRestPos*:  int
    ## GET/READ accumulator
    pendingGetFields*: seq[GetField]
    getUpdated*:      bool         ## set .T. after READ if any GET was modified
    ## Current screen color (SET COLOR TO)
    screenColor*: string
    ## Date display settings
    dateCentury*: bool      ## SET CENTURY ON/OFF
    dateFormat*:  string    ## SET DATEFORMAT TO "DD/MM/YY" etc.
    ## Status message (SET MESSAGE TO)
    statusMsg*:   string
    ## Keyboard stuffing buffer (KEYBOARD cmd)
    keyBuffer*:   seq[int]
    ## Command-line args passed after the .prg filename
    cmdArgs*:     seq[string]
    ## SET flags
    setTalk*:      bool
    setEcho*:      bool
    setBell*:      bool
    setConfirm*:   bool
    setEscape*:    bool
    setScoreboard*: bool
    setWrap*:      bool
    setIntensity*: bool
    setCursor*:    bool
    setTypeahead*: int
    ## Function key / key proc mappings
    functionKeys*: Table[int, string]
    keyProcs*:     Table[int, string]
    ## SET FILTER TO expression (nil = no filter)
    filterExpr*:   Expr
    filterSrc*:    string   ## original source text for DBFILTER()
    ## SET RELATION TO state
    relExpr*:      Expr
    relAlias*:     string
    ## SET PRINTER TO file
    printerFile*:  string
    printerOn*:    bool

proc newInterpreter*(tui: TuiHooks): Interpreter =
  Interpreter(
    env:          newEnv(),
    db:           newDbEnv(),
    tui:          tui,
    retVal:       nilVal(),
    signal:       sigNone,
    prompts:      @[],
    screenColor:  "W/N",
    dateCentury:  false,
    dateFormat:   "DD/MM/YY",
    statusMsg:    "",
    keyBuffer:    @[],
    cmdArgs:      @[],
    setTalk:      true,
    setEcho:      false,
    setBell:      true,
    setConfirm:   false,
    setEscape:    true,
    setScoreboard: true,
    setWrap:      false,
    setIntensity: true,
    setCursor:    true,
    setTypeahead: 50,
    functionKeys: initTable[int, string](),
    keyProcs:     initTable[int, string](),
  )

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

proc toNum(v: Value): float =
  case v.kind
  of vkInt:   float(v.ival)
  of vkFloat: v.fval
  of vkStr:
    try: parseFloat(v.sval)
    except: 0.0
  else: 0.0

proc toInt(v: Value): int = int(v.toNum())

proc toStr(v: Value): string =
  case v.kind
  of vkNil:       ""
  of vkBool:      (if v.bval: ".T." else: ".F.")
  of vkInt:       $v.ival
  of vkFloat:     $v.fval
  of vkStr:       v.sval
  of vkDate:      v.dval.format("dd/MM/yyyy")
  of vkArray:     "[Array:" & $v.aval.len & "]"
  of vkCodeBlock: "{||...}"

proc eval*(interp: Interpreter, e: Expr): Value  ## forward decl for filter/relation helpers

proc applyFilter*(interp: Interpreter) =
  ## Skip past records that don't match the current SET FILTER expression.
  if interp.filterExpr == nil: return
  let wa = interp.db.wa()
  if not wa.inUse: return
  while not wa.atEof:
    if interp.eval(interp.filterExpr).isTruthy: break
    wa.skip(1)

proc applyRelation*(interp: Interpreter) =
  ## After current-WA navigation, position the related WA via SEEK.
  if interp.relExpr == nil or interp.relAlias.len == 0: return
  let relWa = interp.db.waByAlias(interp.relAlias)
  if relWa == nil: return
  let keyVal = interp.eval(interp.relExpr)
  discard relWa.seek(keyVal)

proc filteredGoTop*(interp: Interpreter) =
  let wa = interp.db.wa()
  wa.goTop()
  interp.applyFilter()
  interp.applyRelation()

proc filteredGoBottom*(interp: Interpreter) =
  let wa = interp.db.wa()
  wa.goBottom()
  ## For filter: scan backward from end
  if interp.filterExpr != nil:
    while not wa.atBof:
      if interp.eval(interp.filterExpr).isTruthy: break
      wa.skip(-1)
  interp.applyRelation()

proc filteredSkip*(interp: Interpreter, n: int) =
  let wa = interp.db.wa()
  if interp.filterExpr == nil:
    wa.skip(n)
    interp.applyRelation()
    return
  let dir = if n >= 0: 1 else: -1
  var remaining = abs(n)
  while remaining > 0:
    wa.skip(dir)
    if wa.atEof or wa.atBof: break
    if interp.eval(interp.filterExpr).isTruthy:
      dec remaining
  interp.applyRelation()

proc valEq(a, b: Value, exact: bool = false): bool =
  if a.kind != b.kind:
    # Allow numeric comparisons across int/float
    if a.kind in {vkInt, vkFloat} and b.kind in {vkInt, vkFloat}:
      return a.toNum() == b.toNum()
    return false
  case a.kind
  of vkNil:   true
  of vkBool:  a.bval == b.bval
  of vkInt:   a.ival == b.ival
  of vkFloat: a.fval == b.fval
  of vkStr:
    if exact: a.sval == b.sval
    else:     a.sval.toUpperAscii() == b.sval.toUpperAscii()
  of vkDate:  a.dval == b.dval
  else: false

# ---------------------------------------------------------------------------
# Expression evaluator
# ---------------------------------------------------------------------------

proc exec*(interp: Interpreter, s: Stmt)
proc execBody*(interp: Interpreter, stmts: seq[Stmt])

proc evalArgs(interp: Interpreter, args: seq[Expr]): seq[Value] =
  args.mapIt(interp.eval(it))

proc evalFileName(interp: Interpreter, e: Expr): string =
  ## Evaluate a filename expression: bare idents treated as literal names,
  ## not as field/variable lookups (e.g. USE customers, COPY TO backup).
  if e == nil: return ""
  if e.kind == eIdent: return e.name
  interp.eval(e).toStr()

proc evalBinOp(interp: Interpreter, e: Expr): Value =
  let l = interp.eval(e.left)
  let r = interp.eval(e.right)
  case e.op
  of opAdd:
    if l.kind == vkDate and r.kind in {vkInt, vkFloat}:
      return Value(kind: vkDate, dval: l.dval + initDuration(days = r.toInt()))
    if l.kind in {vkInt, vkFloat} and r.kind == vkDate:
      return Value(kind: vkDate, dval: r.dval + initDuration(days = l.toInt()))
    if l.kind == vkStr or r.kind == vkStr:
      return strVal(l.toStr() & r.toStr())
    if l.kind == vkInt and r.kind == vkInt: return intVal(l.ival + r.ival)
    return floatVal(l.toNum() + r.toNum())
  of opSub:
    if l.kind == vkDate and r.kind in {vkInt, vkFloat}:
      return Value(kind: vkDate, dval: l.dval - initDuration(days = r.toInt()))
    if l.kind == vkDate and r.kind == vkDate:
      return intVal(int((l.dval.toTime().toUnix() - r.dval.toTime().toUnix()) div 86400))
    if l.kind == vkStr and r.kind == vkStr:
      # Clipper - trims trailing spaces from left before concat
      return strVal(l.sval.strip(leading = false) & r.sval)
    if l.kind == vkInt and r.kind == vkInt: return intVal(l.ival - r.ival)
    return floatVal(l.toNum() - r.toNum())
  of opMul:
    if l.kind == vkInt and r.kind == vkInt: return intVal(l.ival * r.ival)
    return floatVal(l.toNum() * r.toNum())
  of opDiv:
    let d = r.toNum()
    if d == 0.0: raise newException(DivByZeroDefect, "division by zero")
    return floatVal(l.toNum() / d)
  of opPow:
    return floatVal(pow(l.toNum(), r.toNum()))
  of opEq:     return boolVal(valEq(l, r, interp.db.setExact))
  of opNeq:    return boolVal(not valEq(l, r, interp.db.setExact))
  of opLt:
    if l.kind == vkDate and r.kind == vkDate:
      return boolVal(l.dval.toTime().toUnix() < r.dval.toTime().toUnix())
    return boolVal(l.toNum() < r.toNum())
  of opGt:
    if l.kind == vkDate and r.kind == vkDate:
      return boolVal(l.dval.toTime().toUnix() > r.dval.toTime().toUnix())
    return boolVal(l.toNum() > r.toNum())
  of opLe:
    if l.kind == vkDate and r.kind == vkDate:
      return boolVal(l.dval.toTime().toUnix() <= r.dval.toTime().toUnix())
    return boolVal(l.toNum() <= r.toNum())
  of opGe:
    if l.kind == vkDate and r.kind == vkDate:
      return boolVal(l.dval.toTime().toUnix() >= r.dval.toTime().toUnix())
    return boolVal(l.toNum() >= r.toNum())
  of opAnd:    return boolVal(l.isTruthy and r.isTruthy)
  of opOr:     return boolVal(l.isTruthy or r.isTruthy)
  of opConcat: return strVal(l.toStr() & r.toStr())
  of opTrimConcat:
    return strVal(l.toStr().strip(leading = false) & r.toStr())

proc eval(interp: Interpreter, e: Expr): Value =
  if e == nil: return nilVal()
  case e.kind
  of eNil:       nilVal()
  of eLitBool:   boolVal(e.bval)
  of eLitInt:    intVal(e.ival)
  of eLitFloat:  floatVal(e.fval)
  of eLitStr:    strVal(e.sval)
  of eLitDate:
    ## e.dval is "YYYYMMDD" (digits only, from lexer)
    var dt = now()
    try:
      dt = parse(e.dval, "yyyyMMdd")
    except: discard
    Value(kind: vkDate, dval: dt)
  of eArray:
    arrayVal(e.elems.mapIt(interp.eval(it)))
  of eCodeBlock:
    Value(kind: vkCodeBlock, cbParams: e.cbParams, cbExpr: e.cbExpr)
  of eIdent:
    ## Check current work area field first
    let wa = interp.db.wa()
    if wa.inUse:
      for f in wa.fields:
        if f.name == e.name.toUpperAscii():
          return wa.getField(e.name)
    interp.env.get(e.name)
  of eAliasField:
    let wa = interp.db.waByAlias(e.alias)
    if wa != nil: wa.getField(e.field) else: nilVal()
  of eBinOp:    interp.evalBinOp(e)
  of eUnOp:
    let v = interp.eval(e.operand)
    case e.uop
    of uopNeg:
      if v.kind == vkInt: intVal(-v.ival) else: floatVal(-v.toNum())
    of uopNot:
      boolVal(not v.isTruthy)
  of eCall:
    let name = e.callee.toUpperAscii()

    # ── Codeblock-aware built-ins (need interp context) ──────────────────
    proc evalCodeBlock(cb: Value, cbArgs: seq[Value]): Value =
      if cb.kind != vkCodeBlock:
        raise newException(ValueError, "Expected a codeblock")
      interp.env.pushFrame("{||}")
      for i, p in cb.cbParams:
        let av = if i < cbArgs.len: cbArgs[i] else: nilVal()
        interp.env.declarePrivate(p, av)
      let rv = interp.eval(cb.cbExpr)
      interp.env.popFrame()
      rv

    case name
    of "EVAL":
      if e.args.len < 1: return nilVal()
      let cb = interp.eval(e.args[0])
      let cbArgs = interp.evalArgs(e.args[1..^1])
      return evalCodeBlock(cb, cbArgs)
    of "AEVAL":
      ## AEVAL(arr, block [, start [, count]]) → arr
      if e.args.len < 2: return nilVal()
      let arr = interp.eval(e.args[0])
      let cb  = interp.eval(e.args[1])
      if arr.kind != vkArray: return arr
      let start = if e.args.len >= 3: max(1, interp.eval(e.args[2]).toInt()) - 1 else: 0
      let count = if e.args.len >= 4: interp.eval(e.args[3]).toInt() else: arr.aval.len
      for i in start..<min(start + count, arr.aval.len):
        discard evalCodeBlock(cb, @[arr.aval[i], intVal(i + 1)])
      return arr
    of "ASORT":
      ## ASORT(arr [, start [, count [, block]]]) → arr sorted in place
      if e.args.len < 1: return nilVal()
      let arr = interp.eval(e.args[0])
      if arr.kind != vkArray: return arr
      let start = if e.args.len >= 2: max(1, interp.eval(e.args[1]).toInt()) - 1 else: 0
      let count = if e.args.len >= 3: interp.eval(e.args[2]).toInt() else: arr.aval.len
      let hasCb = e.args.len >= 4
      let cb    = if hasCb: interp.eval(e.args[3]) else: nilVal()
      let slice = arr.aval[start..<min(start + count, arr.aval.len)]
      let sorted = slice.sorted(proc(a, b: Value): int =
        if hasCb and cb.kind == vkCodeBlock:
          let r = evalCodeBlock(cb, @[a, b])
          if r.isTruthy: -1 else: 1
        else:
          case a.kind
          of vkInt:   cmp(a.ival, b.toInt())
          of vkFloat: cmp(a.fval, b.toNum())
          of vkStr:   cmp(a.sval, (if b.kind == vkStr: b.sval else: $b))
          else: 0)
      for i in 0..<sorted.len:
        arr.aval[start + i] = sorted[i]
      return arr
    else: discard

    # Check user-defined routines first
    if name in interp.routines:
      let fn = interp.routines[name]
      interp.env.pushFrame(name)
      for i, p in fn.routineParams:
        let av = if i < e.args.len: interp.eval(e.args[i]) else: nilVal()
        interp.env.declarePrivate(p, av)
      for s in fn.routineBody:
        interp.exec(s)
        if interp.signal == sigReturn:
          interp.signal = sigNone
          break
      let rv = interp.retVal
      interp.retVal = nilVal()
      interp.env.popFrame()
      return rv
    # Built-ins
    if name in BuiltinTable:
      return BuiltinTable[name](interp.evalArgs(e.args))
    # DB pseudo-functions
    case name
    of "EOF":      return boolVal(interp.db.wa().eof())
    of "BOF":      return boolVal(interp.db.wa().bof())
    of "RECNO":    return intVal(interp.db.wa().recno())
    of "RECCOUNT": return intVal(interp.db.wa().reccount())
    of "FOUND":    return boolVal(interp.db.wa().found)
    of "DELETED":  return boolVal(interp.db.wa().isDeleted())
    of "ALIAS":
      let a = if e.args.len > 0: interp.db.waByAlias(
                                    interp.eval(e.args[0]).toStr)
              else: interp.db.wa()
      return strVal(if a != nil: a.alias else: "")
    of "SELECT":
      return intVal(interp.db.current)
    of "FIELDNAME":
      let wa = interp.db.wa()
      let n = if e.args.len > 0: interp.eval(e.args[0]).toInt() else: 1
      if n >= 1 and n <= wa.fields.len:
        return strVal(wa.fields[n-1].name)
      return strVal("")
    of "FCOUNT":
      return intVal(interp.db.wa().fields.len)
    of "FIELDPOS":
      let wa = interp.db.wa()
      let nm = if e.args.len > 0: interp.eval(e.args[0]).toStr() else: ""
      for i, f in wa.fields:
        if f.name.toUpperAscii() == nm.toUpperAscii():
          return intVal(i + 1)
      return intVal(0)
    of "FIELDTYPE":
      let wa = interp.db.wa()
      let n = if e.args.len > 0: interp.eval(e.args[0]).toInt() else: 1
      if n >= 1 and n <= wa.fields.len:
        return strVal(case wa.fields[n-1].ftype
          of ftChar:    "C"
          of ftNumeric: "N"
          of ftDate:    "D"
          of ftLogical: "L"
          of ftMemo:    "M")
      return strVal("")
    of "FIELDLEN":
      let wa = interp.db.wa()
      let n = if e.args.len > 0: interp.eval(e.args[0]).toInt() else: 1
      if n >= 1 and n <= wa.fields.len: return intVal(wa.fields[n-1].length)
      return intVal(0)
    of "FIELDDEC":
      let wa = interp.db.wa()
      let n = if e.args.len > 0: interp.eval(e.args[0]).toInt() else: 1
      if n >= 1 and n <= wa.fields.len: return intVal(wa.fields[n-1].dec)
      return intVal(0)
    of "USED":
      if e.args.len > 0:
        let a = interp.db.waByAlias(interp.eval(e.args[0]).toStr())
        return boolVal(a != nil and a.inUse)
      return boolVal(interp.db.wa().inUse)
    of "LUPDATE":
      ## Last update date — simplified: return today
      return Value(kind: vkDate, dval: now())
    of "LASTREC":
      return intVal(interp.db.wa().reccount())
    of "RECSIZE":
      ## Approximate: sum of field lengths
      var total = 1  ## +1 for delete flag
      for f in interp.db.wa().fields: total += max(1, f.length)
      return intVal(total)
    of "HEADER":
      return intVal(0)  ## not meaningful for SQLite
    of "PARAM":
      let n = if e.args.len > 0: interp.eval(e.args[0]).toInt() else: 1
      if n >= 1 and n <= interp.cmdArgs.len:
        return strVal(interp.cmdArgs[n-1])
      return strVal("")
    of "PCOUNT":
      return intVal(interp.cmdArgs.len)
    of "INKEY":
      let doWait2 = e.args.len > 0 and interp.eval(e.args[0]).toInt() != 0
      if interp.tui.inkey != nil: return intVal(interp.tui.inkey(doWait2))
      return intVal(0)
    of "ROW":
      if interp.tui.row != nil: return intVal(interp.tui.row())
      return intVal(0)
    of "COL":
      if interp.tui.col != nil: return intVal(interp.tui.col())
      return intVal(0)
    of "SETPOS":
      if e.args.len >= 2 and interp.tui.setpos != nil:
        interp.tui.setpos(interp.eval(e.args[0]).toInt(),
                          interp.eval(e.args[1]).toInt())
      return nilVal()
    of "SETCURSOR":
      if e.args.len > 0 and interp.tui.setcursor != nil:
        interp.tui.setcursor(interp.eval(e.args[0]).toInt())
      return intVal(1)  ## previous cursor state (always 1 = normal)
    of "SETCOLOR":
      let prev = interp.screenColor
      if e.args.len > 0:
        interp.screenColor = interp.eval(e.args[0]).toStr()
      return strVal(prev)
    of "UPDATED": return boolVal(interp.getUpdated)
    of "SETKEY":
      ## SETKEY(nInkey, cProc) — register or retrieve key proc
      if e.args.len >= 2:
        let k = interp.eval(e.args[0]).toInt()
        let p = interp.eval(e.args[1]).toStr()
        if p.len > 0: interp.keyProcs[k] = p
        else: interp.keyProcs.del(k)
      elif e.args.len == 1:
        let k = interp.eval(e.args[0]).toInt()
        return strVal(if k in interp.keyProcs: interp.keyProcs[k] else: "")
      return nilVal()
    of "ISSETKEY":
      if e.args.len < 1: return boolVal(false)
      let k = interp.eval(e.args[0]).toInt()
      return boolVal(k in interp.keyProcs)
    of "VERSION":
      return strVal("NimBase 0.1.0 / CA-Clipper 5.2e Compatible")
    of "OS":
      return strVal("GNU+Linux")
    of "ERRORLEVEL":
      return intVal(0)
    of "PROCNAME":
      return strVal(interp.env.currentFrame().name)
    of "PROCLINE":
      return intVal(0)
    of "ISCOLOR":
      return boolVal(true)
    of "COLORSTR":
      return strVal(interp.screenColor)
    of "NETNAME":
      return strVal("")
    of "NETERR", "NETERROR":
      return boolVal(false)
    of "MAXROW":
      if interp.tui.maxrow != nil: return intVal(interp.tui.maxrow())
      return intVal(24)
    of "MAXCOL":
      if interp.tui.maxcol != nil: return intVal(interp.tui.maxcol())
      return intVal(79)
    of "SAVESCREEN":
      if interp.tui.savescreen != nil: return intVal(interp.tui.savescreen())
      return intVal(0)
    of "RESTORESCREEN":
      if interp.tui.restorescreen != nil and e.args.len > 0:
        interp.tui.restorescreen(interp.eval(e.args[0]).toInt())
      return nilVal()
    of "DISPOUT":
      ## DISPOUT(str [, color]) — print at current ROW()/COL(), advance COL
      if e.args.len > 0:
        let txt   = interp.eval(e.args[0]).toStr()
        let color = if e.args.len >= 2: interp.eval(e.args[1]).toStr()
                    else: interp.screenColor
        if interp.tui.say != nil:
          let r = if interp.tui.row != nil: interp.tui.row() else: 0
          let c = if interp.tui.col != nil: interp.tui.col() else: 0
          interp.tui.say(r, c, txt, color)
      return nilVal()
    of "DISPBOX":
      ## DISPBOX(r1,c1,r2,c2 [,color [,pattern]])
      if e.args.len >= 4 and interp.tui.box != nil:
        let r1 = interp.eval(e.args[0]).toInt()
        let c1 = interp.eval(e.args[1]).toInt()
        let r2 = interp.eval(e.args[2]).toInt()
        let c2 = interp.eval(e.args[3]).toInt()
        interp.tui.box(r1, c1, r2, c2, false)
      return nilVal()
    of "DISPBEGIN", "DISPEND":
      return nilVal()
    of "RLOCK", "FLOCK":
      return boolVal(true)
    of "UNLOCK":
      return boolVal(true)
    of "DBRLOCK":
      return boolVal(true)
    of "DBRUNLOCK":
      return nilVal()
    of "DBRLOCKLIST":
      return arrayVal(@[])
    of "DBAPPEND":
      let wa = interp.db.wa()
      if wa.inUse: wa.appendBlank()
      return nilVal()
    of "DBDELETE":
      let wa = interp.db.wa()
      if wa.inUse: wa.deleteRecord()
      return nilVal()
    of "DBRECALL":
      let wa = interp.db.wa()
      if wa.inUse: wa.recallRecord()
      return nilVal()
    of "DBCLOSEALL":
      for i in 1..10: interp.db.areas[i].closeWorkArea()
      return nilVal()
    of "DBGOTOP":
      interp.filteredGoTop()
      return nilVal()
    of "DBGOBOTTOM":
      interp.filteredGoBottom()
      return nilVal()
    of "DBGOBOT":
      interp.filteredGoBottom()
      return nilVal()
    of "DBGOTO":
      if e.args.len > 0:
        interp.db.wa().goRecord(interp.eval(e.args[0]).toInt())
        interp.applyRelation()
      return nilVal()
    of "DBSKIP":
      let n = if e.args.len > 0: interp.eval(e.args[0]).toInt() else: 1
      interp.filteredSkip(n)
      return nilVal()
    of "DBSEEK":
      if e.args.len > 0:
        let v = interp.eval(e.args[0])
        let soft = e.args.len > 1 and interp.eval(e.args[1]).isTruthy
        discard interp.db.wa().seek(v, soft)
        interp.applyRelation()
      return boolVal(interp.db.wa().found)
    of "DBEVAL":
      ## DBEVAL(block [, forBlock [, whileBlock [, next [, rec [, rest]]]]])
      if e.args.len < 1: return nilVal()
      let cb  = interp.eval(e.args[0])
      let forCb   = if e.args.len > 1: interp.eval(e.args[1]) else: nilVal()
      let whileCb = if e.args.len > 2: interp.eval(e.args[2]) else: nilVal()
      let nextN   = if e.args.len > 3: interp.eval(e.args[3]).toInt() else: int.high
      let rest    = e.args.len > 5 and interp.eval(e.args[5]).isTruthy
      let wa = interp.db.wa()
      if not rest: interp.filteredGoTop()
      var count = 0
      while not wa.atEof and count < nextN:
        if forCb.kind == vkCodeBlock:
          if not evalCodeBlock(forCb, @[]).isTruthy:
            interp.filteredSkip(1); continue
        if whileCb.kind == vkCodeBlock:
          if not evalCodeBlock(whileCb, @[]).isTruthy: break
        if cb.kind == vkCodeBlock: discard evalCodeBlock(cb, @[])
        inc count
        interp.filteredSkip(1)
      return nilVal()
    of "DBCREATE":
      ## DBCREATE(file, aStruct) — aStruct is array of {name, type, len, dec}
      if e.args.len < 2: return boolVal(false)
      let fname = interp.eval(e.args[0]).toStr()
      let arr   = interp.eval(e.args[1])
      if arr.kind != vkArray: return boolVal(false)
      var fields: seq[FieldDef]
      for elem in arr.aval:
        if elem.kind != vkArray or elem.aval.len < 4: continue
        let ftStr = elem.aval[1].toStr().toUpperAscii()
        let ft = case ftStr
          of "N": ftNumeric
          of "D": ftDate
          of "L": ftLogical
          of "M": ftMemo
          else:   ftChar
        fields.add FieldDef(
          name:   elem.aval[0].toStr().toUpperAscii(),
          ftype:  ft,
          length: elem.aval[2].toInt(),
          dec:    elem.aval[3].toInt())
      let path = dbfToSqlite(fname)
      let newDb = open(path, "", "", "")
      defer: newDb.close()
      let tbl = splitPath(fname).tail.toLowerAscii()
      createTable(newDb, tbl, fields)
      return boolVal(true)
    of "DBUSE":
      ## DBUSE([file]) — same as USE
      if e.args.len > 0:
        let fname = interp.eval(e.args[0]).toStr()
        let wa = interp.db.wa()
        wa.openWorkArea(fname, "", false, interp.db.setDeleted)
      else:
        interp.db.wa().closeWorkArea()
      return nilVal()
    of "DBSTRUCT":
      ## DBSTRUCT() → array of {name, type, len, dec}
      let wa = interp.db.wa()
      var result2: seq[Value]
      for f in wa.fields:
        let ftStr = case f.ftype
          of ftChar:    "C"
          of ftNumeric: "N"
          of ftDate:    "D"
          of ftLogical: "L"
          of ftMemo:    "M"
        result2.add arrayVal(@[strVal(f.name), strVal(ftStr),
                               intVal(f.length), intVal(f.dec)])
      return arrayVal(result2)
    of "MEMOEDIT":
      ## MEMOEDIT(str [, topRow, leftCol, botRow, botCol]) → edited string
      ## Suspends TUI, opens $EDITOR/$VISUAL on a temp file, returns contents.
      let content = if e.args.len > 0: interp.eval(e.args[0]).toStr() else: ""
      let tmpFile = getTempDir() / "nimbase_memo_" & $getTime().toUnix() & ".txt"
      try:
        writeFile(tmpFile, content)
        if interp.tui.deinit != nil: interp.tui.deinit()
        let editor = getEnv("VISUAL", getEnv("EDITOR", "nano"))
        discard execShellCmd(editor & " " & quoteShell(tmpFile))
        if interp.tui.reinit != nil: interp.tui.reinit()
        let result2 = try: readFile(tmpFile) except: content
        try: removeFile(tmpFile) except: discard
        return strVal(result2)
      except:
        if interp.tui.reinit != nil: interp.tui.reinit()
        return strVal(content)
    of "DBFILTER":
      return strVal(interp.filterSrc)
    of "FIELDGET":
      ## FIELDGET(n) → value of field n (1-based)
      let wa = interp.db.wa()
      let n = if e.args.len > 0: interp.eval(e.args[0]).toInt() else: 0
      if wa.inUse and n >= 1 and n <= wa.fields.len:
        return wa.getField(wa.fields[n-1].name)
      return nilVal()
    of "FIELDPUT":
      ## FIELDPUT(n, val) → val; sets field n
      let wa = interp.db.wa()
      if e.args.len >= 2:
        let n = interp.eval(e.args[0]).toInt()
        let v = interp.eval(e.args[1])
        if wa.inUse and n >= 1 and n <= wa.fields.len:
          wa.setField(wa.fields[n-1].name, v)
          return v
      return nilVal()
    of "INDEXKEY":
      ## INDEXKEY([n]) → key expression string of active index
      let wa = interp.db.wa()
      return strVal(if wa.inUse: wa.indexCol else: "")
    of "INDEXORD":
      ## INDEXORD() → 1 if an index is active, 0 otherwise
      let wa = interp.db.wa()
      return intVal(if wa.inUse and wa.indexCol.len > 0: 1 else: 0)
    of "ALERT":
      ## ALERT(msg [, aButtons]) → 1-based button index, 0=Esc
      if e.args.len < 1: return intVal(0)
      let msg = interp.eval(e.args[0]).toStr()
      var btns: seq[string]
      if e.args.len >= 2:
        let ba = interp.eval(e.args[1])
        if ba.kind == vkArray:
          for b in ba.aval: btns.add b.toStr()
      if interp.tui.alert != nil:
        return intVal(interp.tui.alert(msg, btns))
      return intVal(0)
    of "LASTKEY":
      if interp.tui.lastkey != nil: return intVal(interp.tui.lastkey())
      return intVal(0)
    of "NEXTKEY":
      if interp.tui.nextkey != nil: return intVal(interp.tui.nextkey())
      return intVal(0)
    of "MEMVARBLOCK":
      ## MEMVARBLOCK(cVarName) → codeblock that gets/sets a memvar
      if e.args.len < 1: return nilVal()
      let vname = interp.eval(e.args[0]).toStr()
      ## Return a simple getter codeblock (simplified)
      return Value(kind: vkCodeBlock, cbParams: @["x"],
        cbExpr: Expr(kind: eIdent, name: vname, line: 0))
    else:
      raise newException(ValueError,
        "Unknown function: " & e.callee & " (line " & $e.line & ")")
  of eIndex:
    let arr = interp.eval(e.arr)
    let idx = interp.eval(e.idx).toInt()
    if arr.kind != vkArray:
      raise newException(ValueError, "Cannot index non-array value")
    let i = idx - 1  ## 1-based
    if i < 0 or i >= arr.aval.len:
      raise newException(ValueError, "Array index out of bounds: " & $idx)
    arr.aval[i]
  of eMacro:
    let s = interp.env.get(e.macroName).toStr()
    let toks = tokenise(s)
    var mp = Parser(toks: toks, pos: 0)
    try: interp.eval(mp.parseExpr())
    except: strVal(s)

# ---------------------------------------------------------------------------
# Statement executor
# ---------------------------------------------------------------------------

proc exec*(interp: Interpreter, s: Stmt) =
  if s == nil: return
  if interp.signal in {sigExit, sigLoop, sigReturn, sigQuit}: return

  case s.kind

  # ---- Variables ----
  of sVarDecl:
    for i, name in s.varNames:
      let v = if s.varInits[i] != nil: interp.eval(s.varInits[i]) else: nilVal()
      case s.varScope
      of vsLocal:   interp.env.declareLocal(name, v)
      of vsPrivate: interp.env.declarePrivate(name, v)
      of vsPublic:  interp.env.declarePublic(name, v)
      of vsStatic:
        let rn = interp.env.currentFrame().name
        interp.env.declareStatic(rn, name, v)

  of sDimension:
    let sizes = s.dimSizes.mapIt(interp.eval(it).toInt())
    var arr = arrayVal(newSeq[Value](sizes[0]).mapIt(nilVal()))
    interp.env.set(s.dimName, arr)

  # ---- Assignment ----
  of sAssign:
    let v = interp.eval(s.assignValue)
    case s.assignTarget.kind
    of eIdent:
      ## Check if it's a field in the current work area
      let wa = interp.db.wa()
      if wa.inUse:
        for f in wa.fields:
          if f.name == s.assignTarget.name.toUpperAscii():
            wa.setField(s.assignTarget.name, v)
            return
      interp.env.set(s.assignTarget.name, v)
    of eAliasField:
      let wa = interp.db.waByAlias(s.assignTarget.alias)
      if wa != nil: wa.setField(s.assignTarget.field, v)
    of eIndex:
      let arr = interp.eval(s.assignTarget.arr)
      let idx = interp.eval(s.assignTarget.idx).toInt()
      if arr.kind == vkArray:
        setArrayElem(arr, idx, v)
    else:
      interp.env.set(s.assignTarget.name, v)

  # ---- Control flow ----
  of sIf:
    if interp.eval(s.ifCond).isTruthy:
      interp.execBody(s.ifBody)
    else:
      var done = false
      for ei in s.elseIfs:
        if interp.eval(ei.cond).isTruthy:
          interp.execBody(ei.body)
          done = true
          break
      if not done:
        interp.execBody(s.elseBody)

  of sDoWhile:
    while interp.eval(s.whileCond).isTruthy:
      interp.execBody(s.whileBody)
      if interp.signal == sigExit:
        interp.signal = sigNone; break
      if interp.signal == sigLoop:
        interp.signal = sigNone; continue
      if interp.signal in {sigReturn, sigQuit}: break

  of sFor:
    interp.env.set(s.forVar, interp.eval(s.forFrom))
    let step = if s.forStep != nil: interp.eval(s.forStep).toNum() else: 1.0
    while true:
      let cur  = interp.env.get(s.forVar).toNum()
      let toV  = interp.eval(s.forTo).toNum()
      if (step > 0 and cur > toV) or (step < 0 and cur < toV): break
      interp.execBody(s.forBody)
      if interp.signal == sigExit:
        interp.signal = sigNone; break
      if interp.signal == sigLoop:
        interp.signal = sigNone
      if interp.signal in {sigReturn, sigQuit}: break
      let next = interp.env.get(s.forVar).toNum() + step
      interp.env.set(s.forVar, floatVal(next))

  of sDoCase:
    for clause in s.caseClauses:
      if clause.cond == nil or interp.eval(clause.cond).isTruthy:
        interp.execBody(clause.body)
        break

  of sDoProc:
    let uname = s.procName.toUpperAscii()
    if uname in interp.routines:
      let fn = interp.routines[uname]
      interp.env.pushFrame(uname)
      for i, p in fn.routineParams:
        let av = if i < s.procArgs.len: interp.eval(s.procArgs[i]) else: nilVal()
        interp.env.declarePrivate(p, av)
      interp.execBody(fn.routineBody)
      if interp.signal == sigReturn: interp.signal = sigNone
      interp.retVal = nilVal()
      interp.env.popFrame()
    else:
      # Try as external .prg file
      var candidates = @[s.procName, s.procName.toLowerAscii()]
      if not s.procName.toLowerAscii().endsWith(".prg"):
        candidates.add s.procName.toLowerAscii() & ".prg"
      var loaded = false
      for fname in candidates:
        let searchDirs = @[interp.db.setDefault, "."]
        for dir in searchDirs:
          let path = if dir.len > 0 and dir != ".": dir / fname else: fname
          if fileExists(path):
            let src = readFile(path)
            try:
              let prog = parse(src)
              for st in prog.stmts:
                if st.kind in {sProcDef, sFuncDef}:
                  interp.routines[st.routineName.toUpperAscii()] = st
              interp.execBody(prog.stmts)
            except: discard
            loaded = true
            break
        if loaded: break
      if not loaded:
        raise newException(ValueError, "Unknown procedure: " & s.procName)

  of sReturn:
    interp.retVal = if s.retVal != nil: interp.eval(s.retVal) else: nilVal()
    interp.signal = sigReturn

  of sExit:  interp.signal = sigExit
  of sLoop:  interp.signal = sigLoop
  of sQuit:  interp.signal = sigQuit

  # ---- Procedure / function definition ----
  of sProcDef, sFuncDef:
    interp.routines[s.routineName] = s

  # ---- Screen ----
  of sSay:
    let row = interp.eval(s.sayRow).toInt()
    let col = interp.eval(s.sayCol).toInt()
    var text = interp.eval(s.sayExpr).toStr()
    if s.sayPicture.len > 0:
      let pic = s.sayPicture
      if pic.startsWith("@"):
        let sp = pic.find(' ')
        let flags = if sp > 0: pic[1..<sp].toUpperAscii() else: pic[1..^1].toUpperAscii()
        let mask = if sp > 0: pic[sp+1..^1] else: ""
        if "B" in flags: text = text.alignLeft(if mask.len > 0: mask.len else: text.len)
        elif "R" in flags: text = text.align(if mask.len > 0: mask.len else: text.len)
      else:
        let w = pic.len
        text = if text.len >= w: text[0..<w] else: text.alignLeft(w)
    let color = if s.sayColor.len > 0: s.sayColor else: interp.screenColor
    interp.tui.say(row, col, text, color)

  of sGet:
    let r = interp.eval(s.getRow).toInt()
    var c = interp.eval(s.getCol).toInt()
    if s.getSayExpr != nil:
      c += interp.eval(s.getSayExpr).toStr().len
    var gf = GetField(row: r, col: c, varName: s.getVar,
                      picture: s.getPicture, color: s.getColor)
    if s.getValid != nil:
      let ve = s.getValid
      gf.validFn = proc(): bool = interp.eval(ve).isTruthy
    if s.getWhen != nil:
      let we = s.getWhen
      gf.whenFn = proc(): bool = interp.eval(we).isTruthy
    interp.pendingGetFields.add gf

  of sRead:
    let accepted = interp.tui.get(interp.pendingGetFields, interp.env)
    interp.getUpdated = accepted
    interp.pendingGetFields = @[]

  of sClearScreen:
    interp.tui.clear()

  of sClearGets:
    interp.pendingGetFields = @[]

  of sBox:
    let r1 = interp.eval(s.boxR1).toInt()
    let c1 = interp.eval(s.boxC1).toInt()
    let r2 = interp.eval(s.boxR2).toInt()
    let c2 = interp.eval(s.boxC2).toInt()
    interp.tui.box(r1, c1, r2, c2, s.boxDouble)

  of sWait:
    let msg = if s.waitMsg != nil: interp.eval(s.waitMsg).toStr() else: "Press any key..."
    let k = interp.tui.wait(msg)
    if s.waitVar.len > 0:
      interp.env.set(s.waitVar, strVal(k))

  of sAccept, sInput:
    let msg = interp.eval(s.aiMsg).toStr()
    let k = interp.tui.wait(msg)
    interp.env.set(s.aiVar, strVal(k))

  of sQOut:
    var parts: seq[string]
    for e in s.qoutExprs:
      parts.add interp.eval(e).toStr()
    interp.tui.qout(parts.join(", "), s.qoutNewline)

  of sMenuTo:
    let idx = interp.tui.menu(interp.prompts, interp.promptMsgs)
    interp.env.set(s.menuVar, intVal(idx))
    interp.prompts = @[]
    interp.promptMsgs = @[]

  of sPrompt:
    let lbl = interp.eval(s.promptLabel).toStr()
    let msg = if s.promptMsg != nil: interp.eval(s.promptMsg).toStr() else: ""
    interp.prompts.add lbl
    interp.promptMsgs.add msg

  of sAChoice:
    let t  = interp.eval(s.acTop).toInt()
    let l  = interp.eval(s.acLeft).toInt()
    let b  = interp.eval(s.acBot).toInt()
    let r  = interp.eval(s.acRight).toInt()
    let av = interp.eval(s.acItems)
    var items: seq[string]
    if av.kind == vkArray:
      for v in av.aval: items.add $v
    if interp.tui.achoice != nil:
      let idx = interp.tui.achoice(t, l, b, r, items)
      interp.retVal = intVal(idx + 1)  ## 1-based return

  of sTBrowse:
    let wa = if s.tbAlias.len > 0: interp.db.waByAlias(s.tbAlias)
             else: interp.db.wa()
    if wa == nil or not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      let r  = interp.eval(s.tbRow).toInt()
      let c  = interp.eval(s.tbCol).toInt()
      let nr = interp.eval(s.tbRows).toInt()
      let nc = interp.eval(s.tbCols).toInt()
      interp.tui.browse(wa, interp.db, r, c, nr, nc)

  of sKeyboard:
    let str = interp.eval(s.kbExpr).toStr()
    for ch in str: interp.keyBuffer.add ord(ch)

  of sScroll:
    if interp.tui.scroll != nil:
      let r1 = interp.eval(s.scR1).toInt()
      let c1 = interp.eval(s.scC1).toInt()
      let r2 = interp.eval(s.scR2).toInt()
      let c2 = interp.eval(s.scC2).toInt()
      let n  = interp.eval(s.scLines).toInt()
      interp.tui.scroll(r1, c1, r2, c2, n)

  # ---- SET ----
  of sSet:
    case s.setCmd
    of setExact:   interp.db.setExact   = s.setOn
    of setDeleted: interp.db.setDeleted = s.setOn
    of setCentury: interp.dateCentury = s.setOn
    of setDateFormat:
      if s.setParam != nil:
        interp.dateFormat = interp.eval(s.setParam).toStr()
    of setDefault:
      interp.db.setDefault = interp.eval(s.setParam).toStr()
    of setPath:
      interp.db.setPath = interp.eval(s.setParam).toStr()
    of setIndex:
      ## SET INDEX TO col — activate an existing SQLite index on that column
      let wa = interp.db.wa()
      if wa.inUse and s.setParam != nil:
        let col = interp.eval(s.setParam).toStr()
        wa.indexOn(col, col, false)
    of setOrder:
      ## SET ORDER TO col — same effect as SET INDEX TO for our purposes
      let wa = interp.db.wa()
      if wa.inUse and s.setParam != nil:
        let col = interp.eval(s.setParam).toStr()
        if col.len > 0:
          wa.indexOn(col, col, false)
        else:
          wa.indexCol = ""
          wa.buildRowids()
          wa.goTop()
    of setColor:
      if s.setParam != nil:
        interp.screenColor = interp.eval(s.setParam).toStr()
    of setMessage:
      if s.setParam != nil:
        interp.statusMsg = interp.eval(s.setParam).toStr()
        interp.tui.qout(interp.statusMsg, false)
    of setTalk:      interp.setTalk      = s.setOn
    of setEcho:      interp.setEcho      = s.setOn
    of setBell:      interp.setBell      = s.setOn
    of setConfirm:   interp.setConfirm   = s.setOn
    of setEscape:    interp.setEscape    = s.setOn
    of setScoreboard: interp.setScoreboard = s.setOn
    of setWrap:      interp.setWrap      = s.setOn
    of setIntensity: interp.setIntensity = s.setOn
    of setCursor:    interp.setCursor    = s.setOn
    of setTypeahead:
      if s.setParam != nil:
        interp.setTypeahead = interp.eval(s.setParam).toInt()
    of setFunction:
      if s.setParam != nil and s.setParam2 != nil:
        let k = interp.eval(s.setParam).toInt()
        let v = interp.eval(s.setParam2).toStr()
        if v.len > 0: interp.functionKeys[k] = v
        else: interp.functionKeys.del(k)
    of setKey:
      if s.setParam != nil:
        let k = interp.eval(s.setParam).toInt()
        let v = if s.setParam2 != nil: interp.eval(s.setParam2).toStr() else: ""
        if v.len > 0: interp.keyProcs[k] = v
        else: interp.keyProcs.del(k)
    of setFilter:
      interp.filterExpr = s.setParam  ## nil clears filter
      interp.filterSrc  = if s.setExtra.len > 0: s.setExtra else: ""
    of setRelation:
      interp.relExpr  = s.setParam
      interp.relAlias = s.setExtra
    of setProcedure:
      ## SET PROCEDURE TO file — load and register procedures from file
      if s.setParam != nil:
        let fname = interp.eval(s.setParam).toStr()
        let path = if fname.len > 0: fname & (if fname.endsWith(".prg"): "" else: ".prg") else: ""
        if path.len > 0 and fileExists(path):
          try:
            let src  = readFile(path)
            let prog = parse(src)
            for stmt in prog.stmts:
              if stmt.kind in {sProcDef, sFuncDef}:
                interp.routines[stmt.routineName] = stmt
          except: discard
    of setPrinter:
      interp.printerOn   = s.setOn
      if s.setParam != nil:
        interp.printerFile = interp.eval(s.setParam).toStr()

  of sSetDefault:
    interp.db.setDefault = interp.eval(s.pathExpr).toStr()
  of sSetPath:
    interp.db.setPath = interp.eval(s.pathExpr).toStr()

  # ---- Database ----
  of sUse:
    let wa = interp.db.wa()
    wa.openWorkArea(interp.evalFileName(s.useFile),
                   s.useAlias, s.useExclusive, interp.db.setDeleted)

  of sClose:
    if s.closeAll:
      for i in 1..10: interp.db.areas[i].closeWorkArea()
    elif s.closeAlias.len > 0:
      let wa = interp.db.waByAlias(s.closeAlias)
      if wa != nil: wa.closeWorkArea()
    else:
      interp.db.wa().closeWorkArea()

  of sSelect:
    let v = interp.eval(s.selectArea)
    if v.kind == vkInt and v.ival >= 1 and v.ival <= 10:
      interp.db.current = v.ival
    elif v.kind == vkStr:
      for i in 1..10:
        if interp.db.areas[i].inUse and
           interp.db.areas[i].alias.toUpperAscii() == v.sval.toUpperAscii():
          interp.db.current = i
          break

  of sAppendBlank:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      wa.appendBlank()

  of sReplace:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      for rf in s.replFields:
        let v = interp.eval(rf.value)
        wa.setField(rf.field, v)

  of sDelete:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else: wa.deleteRecord()

  of sRecall:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else: wa.recallRecord()

  of sPack:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else: wa.pack()

  of sZap:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else: wa.zap()

  of sGo:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      if s.goTop:        interp.filteredGoTop()
      elif s.goBottom:   interp.filteredGoBottom()
      elif s.goExpr != nil:
        wa.goRecord(interp.eval(s.goExpr).toInt())
        interp.applyRelation()

  of sSkip:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else:
      let n = if s.skipN != nil: interp.eval(s.skipN).toInt() else: 1
      interp.filteredSkip(n)

  of sSeek:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      let v = interp.eval(s.seekExpr)
      discard wa.seek(v, s.seekSoft)
      interp.applyRelation()

  of sLocate:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      interp.locCondExpr = s.locFor
      wa.locateStart()
      var found = false
      while not wa.eof():
        let cond = interp.eval(s.locFor)
        if cond.isTruthy:
          found = true
          break
        wa.skip(1)
      wa.found = found
      if not found: wa.atEof = true

  of sContinue:
    ## Continue a LOCATE from current position
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    elif interp.locCondExpr == nil:
      discard
    else:
      wa.skip(1)
      var found = false
      while not wa.eof():
        if interp.eval(interp.locCondExpr).isTruthy:
          found = true; break
        wa.skip(1)
      wa.found = found

  of sIndexOn:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      ## Extract column name: for a bare field ident use the name directly;
      ## for a compound expression fall back to string evaluation.
      let colExpr = if s.indexExpr != nil and s.indexExpr.kind == eIdent:
                      s.indexExpr.name.toUpperAscii()
                    else:
                      interp.eval(s.indexExpr).toStr()
      wa.indexOn(colExpr, s.indexFile, s.indexUnique)

  of sReindex:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else: wa.reindex()

  of sCopyTo:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    elif s.copyDelimited or s.copySdf:
      # Export to text file
      let fname = interp.evalFileName(s.copyFile)
      let cols = if s.copyFields.len > 0: s.copyFields
                 else: wa.fields.mapIt(it.name)
      var outLines: seq[string]
      if not s.copySdf:
        # Header line for DELIMITED
        outLines.add cols.mapIt("\"" & it & "\"").join(s.copyDelimChar)
      let savedCursor = wa.cursor
      interp.filteredGoTop()
      while not wa.eof():
        if s.copyFor == nil or interp.eval(s.copyFor).isTruthy:
          if s.copySdf:
            var parts: seq[string]
            for c in cols:
              let v = wa.getField(c).toStr()
              let fd = wa.fields.filterIt(it.name.toUpperAscii() == c.toUpperAscii())
              let w = if fd.len > 0: fd[0].length else: 10
              parts.add v.alignLeft(w)[0..<w]
            outLines.add parts.join("")
          else:
            var parts: seq[string]
            for c in cols:
              let v = wa.getField(c).toStr()
              parts.add "\"" & v.replace("\"","\"\"") & "\""
            outLines.add parts.join(s.copyDelimChar)
        interp.filteredSkip(1)
      wa.cursor = savedCursor
      wa.updateEofBof()
      writeFile(fname, outLines.join("\n") & "\n")
    else:
      wa.copyTo(interp.evalFileName(s.copyFile), s.copyFields)

  of sCopyStruct:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else: wa.copyStructure(interp.evalFileName(s.copyStructFile))

  of sAppendFrom:
    let wa = interp.db.wa()
    if not wa.inUse: interp.tui.qout("No table open", true)
    else: wa.appendFrom(interp.evalFileName(s.appendFile))

  of sCountTo:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      var n = 0
      let savedCursor = wa.cursor
      interp.filteredGoTop()
      while not wa.eof():
        if s.countFor == nil or interp.eval(s.countFor).isTruthy:
          inc n
        interp.filteredSkip(1)
      wa.cursor = savedCursor
      wa.updateEofBof()
      if s.countVar.len > 0:
        interp.env.set(s.countVar, intVal(n))

  of sSumTo:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      var total = 0.0
      let savedCursor = wa.cursor
      interp.filteredGoTop()
      while not wa.eof():
        if s.sumFor == nil or interp.eval(s.sumFor).isTruthy:
          let fv = wa.getField(interp.eval(s.sumExpr).toStr())
          total += fv.toNum()
        interp.filteredSkip(1)
      wa.cursor = savedCursor
      wa.updateEofBof()
      interp.env.set(s.sumVar, floatVal(total))

  of sAverage:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true)
    else:
      var total = 0.0
      var count = 0
      let savedCursor = wa.cursor
      interp.filteredGoTop()
      while not wa.eof():
        if s.avgFor == nil or interp.eval(s.avgFor).isTruthy:
          total += wa.getField(interp.eval(s.avgExpr).toStr()).toNum()
          inc count
        interp.filteredSkip(1)
      wa.cursor = savedCursor
      wa.updateEofBof()
      let avg = if count > 0: total / float(count) else: 0.0
      interp.env.set(s.avgVar, floatVal(avg))

  # ---- LIST / DISPLAY ----
  of sListDisplay:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open.", true); return
    let cols = if s.ldFields.len > 0: s.ldFields
               else: wa.fields.mapIt(it.name)
    # header
    var hdr = (if s.ldOff: "" else: "Rec  ")
    for c in cols: hdr &= c.alignLeft(12)
    interp.tui.qout(hdr, true)
    interp.tui.qout("-".repeat(hdr.len), true)
    if not s.ldRest: interp.filteredGoTop()
    var count = 0
    let maxN = if s.ldNext != nil: interp.eval(s.ldNext).toInt() else: int.high
    while not wa.eof() and count < maxN:
      var skip = false
      if s.ldFor != nil and not interp.eval(s.ldFor).isTruthy: skip = true
      if s.ldWhile != nil and not interp.eval(s.ldWhile).isTruthy: break
      if not skip:
        var line = if s.ldOff: "" else: ($( wa.cursor + 1)).alignLeft(5)
        for c in cols:
          line &= ($wa.getField(c)).alignLeft(12)
        interp.tui.qout(line, true)
        inc count
      wa.skip(1)
    interp.tui.qout("--- " & $count & " record(s) ---", true)

  # ---- SORT TO ----
  of sSortTo:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open", true); return
    let destPath = interp.evalFileName(s.sortFile)
    let cols = if s.sortFields.len > 0: s.sortFields
               else: wa.fields.mapIt(it.name)
    wa.copyStructure(destPath)
    let dest = open(dbfToSqlite(destPath), "", "", "")
    defer: dest.close()
    let orderBy = s.sortFields.join(", ")
    let where = if wa.setDeleted: " WHERE _deleted=0" else: ""
    let allCols = wa.fields.mapIt(it.name)
    for row in wa.db.fastRows(sql("SELECT " & allCols.join(", ") &
                                   " FROM " & wa.tableName &
                                   where & " ORDER BY " & orderBy)):
      dest.exec(sql("INSERT INTO " & wa.tableName &
        " (" & allCols.join(", ") & ") VALUES (" &
        allCols.mapIt("?").join(", ") & ")"), row)
    interp.tui.qout("Sorted " & $dest.getRow(sql("SELECT COUNT(*) FROM " & wa.tableName))[0] & " records.", true)

  # ---- TOTAL ON ----
  of sTotalOn:
    let wa = interp.db.wa()
    if not wa.inUse: return
    let keyCol = interp.eval(s.totalExpr).toStr()
    let sumCols = s.totalFields
    let destPath = interp.evalFileName(s.totalFile)
    wa.copyStructure(destPath)
    let dest = open(dbfToSqlite(destPath), "", "", "")
    defer: dest.close()
    let sumList = if sumCols.len > 0:
        sumCols.mapIt("SUM(" & it & ")").join(", ") & ", " & keyCol
      else: keyCol
    let where = if wa.setDeleted: " WHERE _deleted=0" else: ""
    for row in wa.db.fastRows(sql("SELECT " & sumList &
                                   " FROM " & wa.tableName & where &
                                   " GROUP BY " & keyCol)):
      let keyCols = if sumCols.len > 0: sumCols & @[keyCol] else: @[keyCol]
      dest.exec(sql("INSERT INTO " & wa.tableName &
        " (" & keyCols.join(", ") & ") VALUES (" &
        keyCols.mapIt("?").join(", ") & ")"), row)

  # ---- ERASE / RENAME ----
  of sErase:
    let path = interp.evalFileName(s.eraseFile)
    try: removeFile(path)
    except: discard
    try: removeFile(dbfToSqlite(path))
    except: discard

  of sRename:
    let oldPath = interp.evalFileName(s.renameFrom)
    let newPath = interp.evalFileName(s.renameTo)
    try: moveFile(oldPath, newPath)
    except: discard

  # ---- SAVE TO / RESTORE FROM ----
  of sSaveTo:
    let path = interp.evalFileName(s.saveFile) & ".mem"
    var obj = newJObject()
    proc saveVal(name: string, val: Value) =
      case val.kind
      of vkStr:   obj[name] = %val.sval
      of vkInt:   obj[name] = %val.ival
      of vkFloat: obj[name] = %val.fval
      of vkBool:  obj[name] = %val.bval
      else: discard
    let cf = interp.env.currentFrame()
    for name, val in cf.privates: saveVal(name, val)
    for name, val in cf.locals:   saveVal(name, val)
    for name, val in interp.env.globals: saveVal(name, val)
    writeFile(path, $obj)

  of sRestoreFrom:
    let path = interp.evalFileName(s.restoreFile) & ".mem"
    if not fileExists(path): return
    try:
      let obj = parseJson(readFile(path))
      for name, jval in obj:
        let v = case jval.kind
          of JString: strVal(jval.str)
          of JInt:    intVal(int(jval.num))
          of JFloat:  floatVal(jval.fnum)
          of JBool:   boolVal(jval.bval)
          else: nilVal()
        interp.env.set(name, v)
    except: discard

  # ---- CREATE / MODIFY STRUCTURE ----
  of sCreate, sModifyStruct:
    if interp.tui.struct != nil:
      let tableName = if s.structFile != nil:
                        interp.evalFileName(s.structFile)
                      else: interp.db.wa().tableName
      interp.tui.struct(interp.db, tableName, s.kind == sModifyStruct)

  # ---- REPORT FORM ----
  of sReportForm:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open.", true); return
    if not s.formPlain:
      let title = if s.formHeading.len > 0: s.formHeading
                  else: "Report: " & wa.alias
      interp.tui.qout(title, true)
      interp.tui.qout("=".repeat(min(title.len, 78)), true)
    var hdr = ""
    for f in wa.fields: hdr &= f.name.alignLeft(max(f.length, f.name.len) + 1)
    interp.tui.qout(hdr, true)
    interp.tui.qout("-".repeat(min(hdr.len, 78)), true)
    interp.filteredGoTop()
    var count = 0
    while not wa.eof():
      if s.formFor != nil and not interp.eval(s.formFor).isTruthy:
        interp.filteredSkip(1); continue
      if s.formWhile != nil and not interp.eval(s.formWhile).isTruthy: break
      var line = ""
      for f in wa.fields:
        let v = wa.getField(f.name)
        let w = max(f.length, f.name.len) + 1
        line &= ($v).alignLeft(w)[0..<w]
      interp.tui.qout(line, true)
      inc count
      interp.filteredSkip(1)
    interp.tui.qout("-".repeat(min(hdr.len, 78)), true)
    interp.tui.qout($count & " record(s)", true)

  # ---- LABEL FORM ----
  of sLabelForm:
    let wa = interp.db.wa()
    if not wa.inUse:
      interp.tui.qout("No table open.", true); return
    ## Print 3-across mailing labels using the first few fields
    let fnames = wa.fields.mapIt(it.name)
    interp.filteredGoTop()
    const labW = 26  ## label width
    var cols: array[3, seq[string]]
    var colIdx = 0
    while not wa.eof():
      if s.formFor != nil and not interp.eval(s.formFor).isTruthy:
        interp.filteredSkip(1); continue
      if s.formWhile != nil and not interp.eval(s.formWhile).isTruthy: break
      ## Build lines for one label (up to 5 fields)
      var lines: seq[string]
      for fn in fnames[0..<min(5, fnames.len)]:
        let v = $wa.getField(fn)
        if v.strip().len > 0:
          lines.add v.alignLeft(labW)[0..<labW]
      while lines.len < 5: lines.add " ".repeat(labW)
      cols[colIdx] = lines
      inc colIdx
      if colIdx == 3:
        for i in 0..<5:
          interp.tui.qout(cols[0][i] & "  " & cols[1][i] & "  " & cols[2][i], true)
        interp.tui.qout("", true)
        colIdx = 0
        cols = [newSeq[string](), newSeq[string](), newSeq[string]()]
      interp.filteredSkip(1)
    ## Flush remaining partial row
    if colIdx > 0:
      for i in 0..<5:
        var ln = ""
        for c in 0..<colIdx:
          if cols[c].len > i: ln &= cols[c][i] & "  "
        interp.tui.qout(ln, true)

  # ---- BEGIN SEQUENCE (error trapping) ----
  of sBeginSeq:
    try:
      interp.execBody(s.seqBody)
    except Exception as ex:
      if s.recoverBody.len > 0:
        if s.recoverVar.len > 0:
          interp.env.set(s.recoverVar, strVal(ex.msg))
        interp.execBody(s.recoverBody)

  # ---- RUN / ! ----
  of sRun:
    let cmd = if s.runExpr != nil: interp.eval(s.runExpr).toStr() else: ""
    if cmd.len > 0:
      discard execShellCmd(cmd)

  # ---- CLEAR MEMORY ----
  of sClearMem:
    interp.env.clearMemory()

  # ---- RELEASE ----
  of sRelease:
    if s.releaseAll:
      interp.env.releaseAll(s.releaseLike, s.releaseExcept)
    else:
      interp.env.releaseVars(s.releaseNames)

  # ---- TYPE ----
  of sType:
    let fname = interp.evalFileName(s.typeFile)
    if fileExists(fname):
      for line in fname.lines:
        interp.tui.qout(line, true)
    else:
      interp.tui.qout("File not found: " & fname, true)

  # ---- DIR ----
  of sDir:
    let mask = if s.dirMask != nil: interp.eval(s.dirMask).toStr() else: "*"
    var count = 0
    for f in walkFiles(if mask.len > 0: mask else: "*"):
      interp.tui.qout(f, true)
      inc count
    interp.tui.qout($count & " file(s)", true)

  # ---- PARAMETERS (assign PARAM() args to variables) ----
  of sParameters:
    for i, name in s.paramNames:
      let v = if i < interp.cmdArgs.len: strVal(interp.cmdArgs[i]) else: nilVal()
      interp.env.declarePrivate(name, v)

  of sExprStmt:
    discard interp.eval(s.exprStmt)

proc execBody(interp: Interpreter, stmts: seq[Stmt]) =
  for s in stmts:
    interp.exec(s)
    if interp.signal != sigNone: break

# ---------------------------------------------------------------------------
# Top-level program runner
# ---------------------------------------------------------------------------

proc run*(interp: Interpreter, prog: Program) =
  ## First pass: register all procedures and functions
  for s in prog.stmts:
    if s.kind in {sProcDef, sFuncDef}:
      interp.routines[s.routineName] = s

  ## Second pass: execute top-level statements
  ## In Clipper, top-level code runs until the first PROCEDURE/FUNCTION def
  for s in prog.stmts:
    if s.kind in {sProcDef, sFuncDef}: break
    interp.exec(s)
    if interp.signal in {sigReturn, sigQuit}: break

  ## If there's a Main/MAIN procedure, call it
  if "MAIN" in interp.routines and interp.signal == sigNone:
    interp.env.pushFrame("MAIN")
    interp.execBody(interp.routines["MAIN"].routineBody)
    interp.env.popFrame()
