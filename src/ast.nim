## ast.nim — NimBase AST node types
## All mutually-recursive types live in one `type` section so Nim can resolve them.

import std/times

type
  # -------------------------------------------------------------------------
  # Runtime value
  # -------------------------------------------------------------------------
  ValueKind* = enum
    vkNil
    vkBool
    vkInt
    vkFloat
    vkStr
    vkDate
    vkArray
    vkCodeBlock   ## { |params| expr }

  Value* = ref object
    case kind*: ValueKind
    of vkNil:       discard
    of vkBool:      bval*: bool
    of vkInt:       ival*: int
    of vkFloat:     fval*: float
    of vkStr:       sval*: string
    of vkDate:      dval*: DateTime
    of vkArray:     aval*: seq[Value]
    of vkCodeBlock:
      cbParams*: seq[string]
      cbExpr*:   Expr           ## body expression — resolved below

  # -------------------------------------------------------------------------
  # Expressions
  # -------------------------------------------------------------------------
  ExprKind* = enum
    eNil
    eLitBool
    eLitInt
    eLitFloat
    eLitStr
    eLitDate      ## raw "YYYYMMDD" string
    eArray
    eCodeBlock    ## { |params| expr }
    eIdent
    eAliasField   ## alias->field
    eBinOp
    eUnOp
    eCall
    eIndex        ## arr[i]
    eMacro        ## &varName macro expansion

  BinOp* = enum
    opAdd = "+",  opSub = "-",  opMul = "*",  opDiv = "/",  opPow = "^"
    opEq  = "=",  opNeq = "<>", opLt  = "<",  opGt  = ">",  opLe  = "<=", opGe = ">="
    opAnd = ".AND.", opOr = ".OR."
    opConcat    = "++"   ## kept distinct for future optimisation
    opTrimConcat = "-"

  UnOp* = enum
    uopNeg = "-", uopNot = ".NOT."

  Expr* = ref object
    line*: int
    case kind*: ExprKind
    of eNil:        discard
    of eLitBool:    bval*: bool
    of eLitInt:     ival*: int
    of eLitFloat:   fval*: float
    of eLitStr:     sval*: string
    of eLitDate:    dval*: string
    of eArray:      elems*: seq[Expr]
    of eCodeBlock:
      cbParams*: seq[string]
      cbExpr*:   Expr
    of eIdent:
      name*: string
    of eAliasField:
      alias*: string
      field*: string
    of eBinOp:
      op*:    BinOp
      left*:  Expr
      right*: Expr
    of eUnOp:
      uop*:     UnOp
      operand*: Expr
    of eCall:
      callee*: string
      args*:   seq[Expr]
    of eIndex:
      arr*: Expr
      idx*: Expr
    of eMacro:
      macroName*: string   ## variable name to expand

  # -------------------------------------------------------------------------
  # GET field descriptor
  # -------------------------------------------------------------------------
  GetField* = object
    row*, col*:  int
    varName*:    string
    picture*:    string
    validExpr*:  Expr
    whenExpr*:   Expr
    validFn*:    proc(): bool  ## runtime callback set by interpreter
    whenFn*:     proc(): bool  ## runtime callback set by interpreter
    color*:      string

  # -------------------------------------------------------------------------
  # Statements
  # -------------------------------------------------------------------------
  VarScope* = enum vsLocal, vsPrivate, vsPublic, vsStatic

  SetCmd* = enum
    setExact, setDeleted, setCentury, setDateFormat,
    setDefault, setPath, setIndex, setOrder, setColor, setMessage,
    setTalk, setEcho, setBell, setConfirm, setEscape,
    setFunction, setKey, setTypeahead, setScoreboard,
    setWrap, setIntensity, setCursor,
    setFilter, setRelation,
    setProcedure, setPrinter

  StmtKind* = enum
    sVarDecl, sDimension, sAssign,
    sIf, sDoWhile, sFor, sDoCase, sDoProc, sReturn, sExit, sLoop, sQuit,
    sProcDef, sFuncDef,
    sSay, sGet, sRead, sClearScreen, sClearGets, sBox,
    sWait, sAccept, sInput, sQOut,
    sMenuTo, sPrompt, sAChoice, sTBrowse, sKeyboard, sScroll,
    sSet, sSetDefault, sSetPath,
    sUse, sClose, sSelect, sAppendBlank, sReplace,
    sDelete, sRecall, sPack, sZap, sGo, sSkip,
    sSeek, sLocate, sContinue, sIndexOn, sReindex,
    sCopyTo, sCopyStruct, sAppendFrom, sCountTo, sSumTo, sAverage,
    sListDisplay, sSortTo, sTotalOn,
    sErase, sRename, sSaveTo, sRestoreFrom,
    sCreate, sModifyStruct,
    sReportForm, sLabelForm,
    sBeginSeq, sRun, sClearMem, sRelease, sType, sDir,
    sParameters,
    sExprStmt

  ElseIf* = object
    cond*: Expr
    body*: seq[Stmt]

  CaseClause* = object
    cond*: Expr          ## nil = OTHERWISE
    body*: seq[Stmt]

  ReplaceField* = object
    field*: string
    value*: Expr

  Stmt* = ref object
    line*: int
    case kind*: StmtKind

    of sVarDecl:
      varScope*:   VarScope
      varNames*:   seq[string]
      varInits*:   seq[Expr]

    of sDimension:
      dimName*:    string
      dimSizes*:   seq[Expr]

    of sAssign:
      assignTarget*: Expr
      assignValue*:  Expr

    of sIf:
      ifCond*:   Expr
      ifBody*:   seq[Stmt]
      elseIfs*:  seq[ElseIf]
      elseBody*: seq[Stmt]

    of sDoWhile:
      whileCond*: Expr
      whileBody*: seq[Stmt]

    of sFor:
      forVar*:  string
      forFrom*: Expr
      forTo*:   Expr
      forStep*: Expr
      forBody*: seq[Stmt]

    of sDoCase:
      caseClauses*: seq[CaseClause]

    of sDoProc:
      procName*: string
      procArgs*: seq[Expr]

    of sReturn:
      retVal*: Expr

    of sExit, sLoop, sClearScreen, sClearGets, sRead,
       sPack, sZap, sReindex, sContinue, sAppendBlank, sRecall, sQuit,
       sClearMem:
      discard

    of sBeginSeq:
      seqBody*:     seq[Stmt]
      recoverVar*:  string
      recoverBody*: seq[Stmt]

    of sRun:
      runExpr*: Expr

    of sRelease:
      releaseAll*:    bool
      releaseLike*:   string
      releaseExcept*: string
      releaseNames*:  seq[string]

    of sType:
      typeFile*: Expr

    of sDir:
      dirMask*: Expr

    of sParameters:
      paramNames*: seq[string]

    of sProcDef, sFuncDef:
      routineName*:   string
      routineParams*: seq[string]
      routineBody*:   seq[Stmt]
      routineStatic*: bool

    of sSay:
      sayRow*, sayCol*: Expr
      sayExpr*:         Expr
      sayColor*:        string
      sayPicture*:      string

    of sGet:
      getRow*, getCol*: Expr
      getVar*:          string
      getPicture*:      string
      getValid*:        Expr
      getWhen*:         Expr
      getColor*:        string
      getSayExpr*:      Expr   ## SAY text expr when combined @ SAY ... GET; col is offset by its len at runtime

    of sBox:
      boxR1*, boxC1*, boxR2*, boxC2*: Expr
      boxDouble*: bool

    of sWait:
      waitMsg*: Expr
      waitVar*: string

    of sAccept, sInput:
      aiMsg*: Expr
      aiVar*: string

    of sQOut:
      qoutNewline*: bool
      qoutExprs*:   seq[Expr]

    of sMenuTo:
      menuVar*: string

    of sPrompt:
      promptLabel*: Expr
      promptMsg*:   Expr

    of sAChoice:
      acTop*, acLeft*, acBot*, acRight*: Expr
      acItems*: Expr

    of sTBrowse:
      tbRow*, tbCol*:   Expr
      tbRows*, tbCols*: Expr
      tbAlias*:         string

    of sKeyboard:
      kbExpr*: Expr

    of sScroll:
      scR1*, scC1*, scR2*, scC2*: Expr
      scLines*: Expr

    of sSet:
      setCmd*:    SetCmd
      setParam*:  Expr
      setParam2*: Expr    ## second expr (e.g. SET FUNCTION key TO str)
      setOn*:     bool
      setExtra*:  string  ## alias for SET RELATION, etc.

    of sUse:
      useFile*:      Expr
      useAlias*:     string
      useExclusive*: bool

    of sClose:
      closeAll*:   bool
      closeAlias*: string

    of sSelect:
      selectArea*: Expr

    of sReplace:
      replFields*: seq[ReplaceField]

    of sDelete:
      delRecord*: Expr

    of sGo:
      goTop*, goBottom*: bool
      goExpr*: Expr

    of sSkip:
      skipN*: Expr

    of sSeek:
      seekExpr*: Expr
      seekSoft*: bool

    of sLocate:
      locFor*:   Expr
      locWhile*: Expr
      locNext*:  Expr
      locRest*:  bool

    of sIndexOn:
      indexExpr*:   Expr
      indexFile*:   string
      indexUnique*: bool

    of sCopyTo:
      copyFile*:      Expr
      copyFields*:    seq[string]
      copyFor*:       Expr
      copyDelimited*: bool
      copySdf*:       bool
      copyDelimChar*: string  ## delimiter char (default comma) for DELIMITED WITH char

    of sCopyStruct:
      copyStructFile*: Expr

    of sAppendFrom:
      appendFile*: Expr
      appendFor*:  Expr

    of sCountTo:
      countVar*: string
      countFor*: Expr

    of sSumTo:
      sumExpr*: Expr
      sumVar*:  string
      sumFor*:  Expr

    of sAverage:
      avgExpr*:  Expr
      avgVar*:   string
      avgFor*:   Expr

    of sSetDefault, sSetPath:
      pathExpr*: Expr

    of sListDisplay:
      ldFields*:  seq[string]   ## empty = all fields
      ldFor*:     Expr          ## FOR condition
      ldWhile*:   Expr          ## WHILE condition
      ldNext*:    Expr          ## NEXT n records
      ldRest*:    bool          ## REST (from current pos)
      ldOff*:     bool          ## OFF (suppress recno prefix)
      ldDisplay*: bool          ## true = DISPLAY, false = LIST

    of sSortTo:
      sortFile*:   Expr
      sortFields*: seq[string]
      sortFor*:    Expr

    of sTotalOn:
      totalExpr*:   Expr
      totalFile*:   Expr
      totalFields*: seq[string]
      totalFor*:    Expr

    of sErase:
      eraseFile*: Expr

    of sRename:
      renameFrom*: Expr
      renameTo*:   Expr

    of sSaveTo:
      saveFile*:  Expr
      saveAll*:   bool     ## ALL vs ALL LIKE
      saveLike*:  string   ## pattern for LIKE

    of sRestoreFrom:
      restoreFile*:     Expr
      restoreAdditive*: bool

    of sCreate, sModifyStruct:
      structFile*: Expr

    of sReportForm, sLabelForm:
      formFile*:    Expr
      formFor*:     Expr
      formWhile*:   Expr
      formHeading*: string
      formToPrint*: bool
      formPlain*:   bool

    of sExprStmt:
      exprStmt*: Expr

  # -------------------------------------------------------------------------
  # Top-level program
  # -------------------------------------------------------------------------
  Program* = object
    stmts*: seq[Stmt]

# ---------------------------------------------------------------------------
# Value constructors
# ---------------------------------------------------------------------------

proc nilVal*(): Value = Value(kind: vkNil)
proc boolVal*(b: bool): Value = Value(kind: vkBool, bval: b)
proc intVal*(i: int): Value = Value(kind: vkInt, ival: i)
proc floatVal*(f: float): Value = Value(kind: vkFloat, fval: f)
proc strVal*(s: string): Value = Value(kind: vkStr, sval: s)
proc arrayVal*(a: seq[Value]): Value = Value(kind: vkArray, aval: a)

proc isTruthy*(v: Value): bool =
  case v.kind
  of vkNil:       false
  of vkBool:      v.bval
  of vkInt:       v.ival != 0
  of vkFloat:     v.fval != 0.0
  of vkStr:       v.sval.len > 0
  of vkDate:      true
  of vkArray:     v.aval.len > 0
  of vkCodeBlock: true

proc `$`*(v: Value): string =
  case v.kind
  of vkNil:       "NIL"
  of vkBool:      (if v.bval: ".T." else: ".F.")
  of vkInt:       $v.ival
  of vkFloat:     $v.fval
  of vkStr:       v.sval
  of vkDate:      v.dval.format("dd/MM/yyyy")
  of vkArray:     "[Array:" & $v.aval.len & "]"
  of vkCodeBlock: "{||...}"
