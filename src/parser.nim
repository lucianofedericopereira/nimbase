## parser.nim — NimBase CA-Clipper recursive-descent parser
## Produces a seq[Stmt] (Program) from the token stream emitted by lexer.nim

import std/strutils
import lexer, ast

# ---------------------------------------------------------------------------
# Parser state
# ---------------------------------------------------------------------------

type
  ParseError* = object of CatchableError

  Parser* = object
    toks*:  seq[Token]
    pos*:   int

proc cur(p: Parser): Token {.inline.} =
  if p.pos < p.toks.len: p.toks[p.pos] else: Token(kind: tkEof)

proc peek(p: Parser, offset = 1): Token {.inline.} =
  let i = p.pos + offset
  if i < p.toks.len: p.toks[i] else: Token(kind: tkEof)

proc advance(p: var Parser): Token {.discardable.} =
  result = p.cur
  inc p.pos

proc expect(p: var Parser, kind: TokKind, msg = ""): Token =
  if p.cur.kind != kind:
    let m = if msg.len > 0: msg else: "expected " & $kind & " got " & p.cur.value
    raise newException(ParseError, "line " & $p.cur.line & ": " & m)
  p.advance()

proc expectIdent(p: var Parser, word: string): Token =
  if p.cur.kind != tkIdent or p.cur.value != word.toUpperAscii():
    raise newException(ParseError,
      "line " & $p.cur.line & ": expected '" & word & "' got '" & p.cur.value & "'")
  p.advance()

proc skipNewlines(p: var Parser) =
  while p.cur.kind == tkNewline: discard p.advance()

proc atNewlineOrEof(p: Parser): bool =
  p.cur.kind in {tkNewline, tkEof, tkSemi}

proc consumeNewlines(p: var Parser) =
  while p.cur.kind in {tkNewline, tkSemi}: discard p.advance()

proc matchIdent(p: Parser, word: string): bool {.inline.} =
  p.cur.kind == tkIdent and p.cur.value == word.toUpperAscii()

proc matchIdentOpt(p: var Parser, word: string): bool =
  if p.matchIdent(word): discard p.advance(); true else: false

# ---------------------------------------------------------------------------
# Forward declarations
# ---------------------------------------------------------------------------

proc parseExpr*(p: var Parser): Expr
proc parseStmt(p: var Parser): Stmt
proc parseBody(p: var Parser, endWords: varargs[string]): seq[Stmt]

# ---------------------------------------------------------------------------
# Expression parsing (Pratt-style precedence)
# ---------------------------------------------------------------------------

proc parsePrimary(p: var Parser): Expr =
  let t = p.cur
  case t.kind
  of tkNil:
    discard p.advance()
    return Expr(kind: eNil, line: t.line)
  of tkTrue:
    discard p.advance()
    return Expr(kind: eLitBool, bval: true, line: t.line)
  of tkFalse:
    discard p.advance()
    return Expr(kind: eLitBool, bval: false, line: t.line)
  of tkInt:
    discard p.advance()
    return Expr(kind: eLitInt, ival: parseInt(t.value), line: t.line)
  of tkFloat:
    discard p.advance()
    return Expr(kind: eLitFloat, fval: parseFloat(t.value), line: t.line)
  of tkStr:
    discard p.advance()
    return Expr(kind: eLitStr, sval: t.value, line: t.line)
  of tkDate:
    discard p.advance()
    return Expr(kind: eLitDate, dval: t.value, line: t.line)

  # Unary minus
  of tkMinus:
    discard p.advance()
    return Expr(kind: eUnOp, uop: uopNeg, operand: parsePrimary(p), line: t.line)

  # Parenthesised expression
  of tkLParen:
    discard p.advance()
    let e = p.parseExpr()
    discard p.expect(tkRParen)
    return e

  # Array / codeblock literal  {  }
  of tkLBrace:
    discard p.advance()
    # codeblock:  { |params| expr }
    if p.cur.kind == tkPipe:
      discard p.advance()
      var params: seq[string]
      while p.cur.kind == tkIdent:
        params.add p.advance().value
        if p.cur.kind == tkComma: discard p.advance()
      discard p.expect(tkPipe)
      let body = p.parseExpr()
      discard p.expect(tkRBrace)
      return Expr(kind: eCodeBlock, cbParams: params, cbExpr: body, line: t.line)
    # Empty codeblock { || expr }
    if p.cur.kind == tkIdent and p.cur.value == "||":
      discard p.advance()
      let body = p.parseExpr()
      discard p.expect(tkRBrace)
      return Expr(kind: eCodeBlock, cbParams: @[], cbExpr: body, line: t.line)
    # Array literal
    var elems: seq[Expr]
    if p.cur.kind != tkRBrace:
      elems.add p.parseExpr()
      while p.cur.kind == tkComma:
        discard p.advance()
        elems.add p.parseExpr()
    discard p.expect(tkRBrace)
    return Expr(kind: eArray, elems: elems, line: t.line)

  # Identifier: variable, function call, or alias->field; also .NOT.
  of tkIdent:
    if t.value == ".NOT.":
      discard p.advance()
      return Expr(kind: eUnOp, uop: uopNot, operand: p.parseExpr(), line: t.line)
    let name = t.value
    discard p.advance()
    # alias->field
    if p.cur.kind == tkArrow:
      discard p.advance()
      let field = p.expect(tkIdent).value
      return Expr(kind: eAliasField, alias: name, field: field, line: t.line)
    # function call
    if p.cur.kind == tkLParen:
      discard p.advance()
      var args: seq[Expr]
      if p.cur.kind != tkRParen:
        args.add p.parseExpr()
        while p.cur.kind == tkComma:
          discard p.advance()
          if p.cur.kind == tkRParen: break  ## trailing comma ok
          args.add p.parseExpr()
      discard p.expect(tkRParen)
      return Expr(kind: eCall, callee: name, args: args, line: t.line)
    return Expr(kind: eIdent, name: name, line: t.line)

  of tkAmpersand:
    discard p.advance()
    let name = p.expect(tkIdent).value
    return Expr(kind: eMacro, macroName: name, line: t.line)

  else:
    raise newException(ParseError,
      "line " & $t.line & ": unexpected token '" & t.value & "' in expression")

  discard p.advance()
  Expr(kind: eNil, line: t.line)

proc parsePostfix(p: var Parser, left: Expr): Expr =
  var e = left
  while true:
    if p.cur.kind == tkLBracket:
      # array indexing   arr[i]
      discard p.advance()
      let idx = p.parseExpr()
      discard p.expect(tkRBracket)
      e = Expr(kind: eIndex, arr: e, idx: idx, line: e.line)
    elif p.cur.kind == tkArrow and e.kind == eIdent:
      # handled in parsePrimary already, but just in case
      discard p.advance()
      let field = p.expect(tkIdent).value
      e = Expr(kind: eAliasField, alias: e.name, field: field, line: e.line)
    else:
      break
  e

type OpPrec = tuple[op: BinOp; prec: int]

proc tokenToBinOp(t: Token): (BinOp, int, bool) =
  ## Returns (op, precedence, isOp).  prec=0 means not an operator.
  case t.kind
  of tkIdent:
    case t.value
    of ".OR.":  return (opOr,  1, true)
    of ".AND.": return (opAnd, 2, true)
    else: return (opAdd, 0, false)
  of tkEq:    return (opEq,  3, true)
  of tkExact: return (opEq,  3, true)
  of tkNeq:   return (opNeq, 3, true)
  of tkLt:    return (opLt,  3, true)
  of tkGt:    return (opGt,  3, true)
  of tkLe:    return (opLe,  3, true)
  of tkGe:    return (opGe,  3, true)
  of tkPlus:  return (opAdd, 4, true)
  of tkMinus: return (opSub, 4, true)
  of tkStar:  return (opMul, 5, true)
  of tkSlash: return (opDiv, 5, true)
  of tkPow:   return (opPow, 6, true)
  else: return (opAdd, 0, false)

proc parseBinary(p: var Parser, minPrec: int): Expr =
  var left = p.parsePostfix(p.parsePrimary())
  while true:
    let (op, prec, isOp) = tokenToBinOp(p.cur)
    if not isOp or prec < minPrec: break
    discard p.advance()
    let right = p.parseBinary(prec + 1)
    left = Expr(kind: eBinOp, op: op, left: left, right: right, line: left.line)
  left

proc parseExpr*(p: var Parser): Expr =
  p.parseBinary(1)

# ---------------------------------------------------------------------------
# Utility: parse comma-separated expression list
# ---------------------------------------------------------------------------

proc parseExprList(p: var Parser): seq[Expr] =
  result.add p.parseExpr()
  while p.cur.kind == tkComma:
    discard p.advance()
    result.add p.parseExpr()

# ---------------------------------------------------------------------------
# @ ROW, COL SAY/GET  (and @ r,c TO r2,c2)
# ---------------------------------------------------------------------------

proc parseAtStmt(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## consume @
  let row = p.parseExpr()
  discard p.expect(tkComma)
  let col = p.parseExpr()

  if p.matchIdent("SAY"):
    discard p.advance()
    let expr = p.parseExpr()
    var color = ""
    var picture = ""
    while not p.matchIdent("GET") and not p.atNewlineOrEof():
      if p.matchIdent("COLOR"):
        discard p.advance(); color = p.expect(tkStr).value
      elif p.matchIdent("PICTURE"):
        discard p.advance(); picture = p.expect(tkStr).value
      else: break
    # @ r,c SAY expr GET var ... (combined SAY+GET form)
    if not p.matchIdent("GET"):
      return Stmt(kind: sSay, line: ln,
        sayRow: row, sayCol: col, sayExpr: expr, sayColor: color, sayPicture: picture)
    let sayStmt = Stmt(kind: sSay, line: ln,
      sayRow: row, sayCol: col, sayExpr: expr, sayColor: color, sayPicture: picture)
    discard p.advance()  # consume GET
    let varName2 = p.expect(tkIdent).value
    var pic2, color2 = ""
    var valid2, when2: Expr
    while not p.atNewlineOrEof():
      if p.matchIdent("PICTURE"):
        discard p.advance(); pic2 = p.expect(tkStr).value
      elif p.matchIdent("VALID"):
        discard p.advance(); valid2 = p.parseExpr()
      elif p.matchIdent("WHEN"):
        discard p.advance(); when2 = p.parseExpr()
      elif p.matchIdent("COLOR"):
        discard p.advance(); color2 = p.expect(tkStr).value
      else: break
    let getStmt = Stmt(kind: sGet, line: ln,
      getRow: row, getCol: col, getVar: varName2,
      getPicture: pic2, getValid: valid2, getWhen: when2, getColor: color2,
      getSayExpr: expr)
    # Wrap both in a transparent always-true block
    return Stmt(kind: sIf, line: ln,
      ifCond:  Expr(kind: eLitBool, bval: true),
      ifBody:  @[sayStmt, getStmt],
      elseIfs: @[], elseBody: @[])

  if p.matchIdent("GET"):
    discard p.advance()
    let varName = p.expect(tkIdent).value
    var pic, color = ""
    var valid, whenE: Expr
    while not p.atNewlineOrEof():
      if p.matchIdent("PICTURE"):
        discard p.advance()
        pic = p.expect(tkStr).value
      elif p.matchIdent("VALID"):
        discard p.advance()
        valid = p.parseExpr()
      elif p.matchIdent("WHEN"):
        discard p.advance()
        whenE = p.parseExpr()
      elif p.matchIdent("COLOR"):
        discard p.advance()
        color = p.expect(tkStr).value
      else: break
    return Stmt(kind: sGet, line: ln,
      getRow: row, getCol: col, getVar: varName,
      getPicture: pic, getValid: valid, getWhen: whenE, getColor: color)

  if p.matchIdent("TO"):
    discard p.advance()
    let r2 = p.parseExpr()
    discard p.expect(tkComma)
    let c2 = p.parseExpr()
    var dbl = false
    if p.matchIdent("DOUBLE"): discard p.advance(); dbl = true
    return Stmt(kind: sBox, line: ln,
      boxR1: row, boxC1: col, boxR2: r2, boxC2: c2, boxDouble: dbl)

  raise newException(ParseError, "line " & $ln & ": @ without SAY/GET/TO")

# ---------------------------------------------------------------------------
# Statement parsers
# ---------------------------------------------------------------------------

proc parseVarDecl(p: var Parser, scope: VarScope): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## consume LOCAL/PRIVATE/PUBLIC/STATIC
  var names: seq[string]
  var inits: seq[Expr]
  names.add p.expect(tkIdent).value
  var init: Expr
  if p.cur.kind == tkAssign or p.cur.kind == tkEq:
    discard p.advance()
    init = p.parseExpr()
  inits.add init
  while p.cur.kind == tkComma:
    discard p.advance()
    names.add p.expect(tkIdent).value
    var ini2: Expr
    if p.cur.kind == tkAssign or p.cur.kind == tkEq:
      discard p.advance()
      ini2 = p.parseExpr()
    inits.add ini2
  Stmt(kind: sVarDecl, line: ln, varScope: scope, varNames: names, varInits: inits)

proc parseIf(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## IF
  let cond = p.parseExpr()
  consumeNewlines(p)
  var body = p.parseBody("ELSEIF", "ELSE", "ENDIF")
  var elseIfs: seq[ElseIf]
  var elseBody: seq[Stmt]
  while p.matchIdent("ELSEIF"):
    discard p.advance()
    let ec = p.parseExpr()
    consumeNewlines(p)
    let eb = p.parseBody("ELSEIF", "ELSE", "ENDIF")
    elseIfs.add ElseIf(cond: ec, body: eb)
  if p.matchIdent("ELSE"):
    discard p.advance()
    consumeNewlines(p)
    elseBody = p.parseBody("ENDIF")
  discard p.expectIdent("ENDIF")
  Stmt(kind: sIf, line: ln, ifCond: cond, ifBody: body,
       elseIfs: elseIfs, elseBody: elseBody)

proc parseDoWhile(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## WHILE
  let cond = p.parseExpr()
  consumeNewlines(p)
  let body = p.parseBody("ENDDO")
  discard p.expectIdent("ENDDO")
  Stmt(kind: sDoWhile, line: ln, whileCond: cond, whileBody: body)

proc parseFor(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## FOR
  let varN = p.expect(tkIdent).value
  discard p.expect(tkEq, ":= or =")
  let fromE = p.parseExpr()
  discard p.expectIdent("TO")
  let toE = p.parseExpr()
  var stepE: Expr
  if p.matchIdent("STEP"):
    discard p.advance()
    stepE = p.parseExpr()
  consumeNewlines(p)
  let body = p.parseBody("NEXT")
  discard p.expectIdent("NEXT")
  Stmt(kind: sFor, line: ln, forVar: varN, forFrom: fromE,
       forTo: toE, forStep: stepE, forBody: body)

proc parseDoCase(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## CASE (already consumed DO)
  consumeNewlines(p)
  var clauses: seq[CaseClause]
  while not p.matchIdent("ENDCASE"):
    if p.matchIdent("CASE"):
      discard p.advance()
      let cond = p.parseExpr()
      consumeNewlines(p)
      let body = p.parseBody("CASE", "OTHERWISE", "ENDCASE")
      clauses.add CaseClause(cond: cond, body: body)
    elif p.matchIdent("OTHERWISE"):
      discard p.advance()
      consumeNewlines(p)
      let body = p.parseBody("ENDCASE")
      clauses.add CaseClause(cond: nil, body: body)
    else:
      raise newException(ParseError,
        "line " & $p.cur.line & ": expected CASE/OTHERWISE/ENDCASE")
  discard p.expectIdent("ENDCASE")
  Stmt(kind: sDoCase, line: ln, caseClauses: clauses)

proc parseProcOrFunc(p: var Parser, isFunc: bool): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## PROCEDURE / FUNCTION
  let name = p.expect(tkIdent).value
  consumeNewlines(p)
  var params: seq[string]
  if p.matchIdent("PARAMETERS"):
    discard p.advance()
    params.add p.expect(tkIdent).value
    while p.cur.kind == tkComma:
      discard p.advance()
      params.add p.expect(tkIdent).value
    consumeNewlines(p)
  let body = p.parseBody("PROCEDURE", "FUNCTION", "RETURN")
  # Consume trailing RETURN if present
  var hasReturn = false
  if p.matchIdent("RETURN"):
    discard p.advance()
    hasReturn = true
  var stmts = body
  if hasReturn and not p.atNewlineOrEof():
    let retVal = p.parseExpr()
    stmts.add Stmt(kind: sReturn, line: p.cur.line, retVal: retVal)
  elif hasReturn:
    stmts.add Stmt(kind: sReturn, line: p.cur.line, retVal: nil)
  if isFunc:
    Stmt(kind: sFuncDef, line: ln, routineName: name,
         routineParams: params, routineBody: stmts, routineStatic: false)
  else:
    Stmt(kind: sProcDef, line: ln, routineName: name,
         routineParams: params, routineBody: stmts, routineStatic: false)

proc parseUse(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## USE
  let file = p.parseExpr()
  var alias = ""
  var exclusive = false
  while not p.atNewlineOrEof():
    if p.matchIdent("ALIAS"):
      discard p.advance()
      alias = p.expect(tkIdent).value
    elif p.matchIdent("EXCLUSIVE"):
      discard p.advance(); exclusive = true
    elif p.matchIdent("SHARED"):
      discard p.advance()
    else: break
  Stmt(kind: sUse, line: ln, useFile: file, useAlias: alias, useExclusive: exclusive)

proc parseReplace(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## REPLACE
  var fields: seq[ReplaceField]
  let fname = p.expect(tkIdent).value
  discard p.expectIdent("WITH")
  let fval = p.parseExpr()
  fields.add ReplaceField(field: fname, value: fval)
  while p.cur.kind == tkComma:
    discard p.advance()
    let fn2 = p.expect(tkIdent).value
    discard p.expectIdent("WITH")
    let fv2 = p.parseExpr()
    fields.add ReplaceField(field: fn2, value: fv2)
  Stmt(kind: sReplace, line: ln, replFields: fields)

proc parseSet(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## SET
  let cmd = p.expect(tkIdent).value
  case cmd
  of "EXACT":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setExact, setOn: on)
  of "DELETED":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setDeleted, setOn: on)
  of "CENTURY":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setCentury, setOn: on)
  of "DATE":
    discard p.matchIdentOpt("FORMAT")
    discard p.matchIdentOpt("TO")
    let e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setDateFormat, setParam: e)
  of "DEFAULT":
    discard p.matchIdentOpt("TO")
    let e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setDefault, setParam: e)
  of "PATH":
    discard p.matchIdentOpt("TO")
    let e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setPath, setParam: e)
  of "INDEX":
    discard p.matchIdentOpt("TO")
    var e: Expr
    if not p.atNewlineOrEof(): e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setIndex, setParam: e)
  of "ORDER":
    discard p.matchIdentOpt("TO")
    var e: Expr
    if not p.atNewlineOrEof(): e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setOrder, setParam: e)
  of "COLOR":
    discard p.matchIdentOpt("TO")
    let e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setColor, setParam: e)
  of "MESSAGE":
    discard p.matchIdentOpt("TO")
    let e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setMessage, setParam: e)
  of "TALK":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setTalk, setOn: on)
  of "ECHO":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setEcho, setOn: on)
  of "BELL":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setBell, setOn: on)
  of "CONFIRM":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setConfirm, setOn: on)
  of "ESCAPE":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setEscape, setOn: on)
  of "SCOREBOARD":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setScoreboard, setOn: on)
  of "WRAP":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setWrap, setOn: on)
  of "INTENSITY":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setIntensity, setOn: on)
  of "CURSOR":
    let on = p.matchIdentOpt("ON"); if not on: discard p.matchIdentOpt("OFF")
    return Stmt(kind: sSet, line: ln, setCmd: setCursor, setOn: on)
  of "TYPEAHEAD":
    var e: Expr
    if not p.atNewlineOrEof(): e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setTypeahead, setParam: e)
  of "FUNCTION":
    ## SET FUNCTION <nKey> TO <cString>
    let keyExpr = p.parseExpr()
    discard p.matchIdentOpt("TO")
    var valExpr: Expr
    if not p.atNewlineOrEof(): valExpr = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setFunction,
                setParam: keyExpr, setParam2: valExpr)
  of "KEY":
    ## SET KEY <nInkey> TO [procName]
    let keyExpr = p.parseExpr()
    discard p.matchIdentOpt("TO")
    var procExpr: Expr
    if not p.atNewlineOrEof(): procExpr = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setKey,
                setParam: keyExpr, setParam2: procExpr)
  of "FILTER":
    discard p.matchIdentOpt("TO")
    var e: Expr
    if not p.atNewlineOrEof(): e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setFilter, setParam: e)
  of "RELATION":
    discard p.matchIdentOpt("TO")
    var e: Expr
    var alias = ""
    if not p.atNewlineOrEof():
      e = p.parseExpr()
      if p.matchIdent("INTO"):
        discard p.advance()
        alias = p.expect(tkIdent).value
    return Stmt(kind: sSet, line: ln, setCmd: setRelation,
                setParam: e, setExtra: alias)
  of "PROCEDURE":
    discard p.matchIdentOpt("TO")
    var e: Expr
    if not p.atNewlineOrEof(): e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setProcedure, setParam: e)
  of "PRINTER":
    discard p.matchIdentOpt("TO")
    var e: Expr
    var on = true
    if p.matchIdent("ON"):  discard p.advance()
    elif p.matchIdent("OFF"): discard p.advance(); on = false
    elif not p.atNewlineOrEof(): e = p.parseExpr()
    return Stmt(kind: sSet, line: ln, setCmd: setPrinter, setParam: e, setOn: on)
  else:
    ## Unknown SET — silently skip the rest of the line rather than crash
    while not p.atNewlineOrEof(): discard p.advance()
    return Stmt(kind: sExprStmt, line: ln, exprStmt: Expr(kind: eNil, line: ln))

proc parseIndexOn(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## INDEX
  discard p.expectIdent("ON")
  let expr = p.parseExpr()
  discard p.expectIdent("TO")
  let file = p.expect(tkIdent).value
  var unique = false
  if p.matchIdent("UNIQUE"): discard p.advance(); unique = true
  Stmt(kind: sIndexOn, line: ln, indexExpr: expr,
       indexFile: file, indexUnique: unique)

proc parseCopyTo(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## COPY
  if p.matchIdent("STRUCTURE"):
    discard p.advance()
    discard p.matchIdentOpt("TO")
    let f = p.parseExpr()
    return Stmt(kind: sCopyStruct, line: ln, copyStructFile: f)
  discard p.matchIdentOpt("TO")
  let f = p.parseExpr()
  var fields: seq[string]
  var forE: Expr
  if p.matchIdent("FIELDS"):
    discard p.advance()
    fields.add p.expect(tkIdent).value
    while p.cur.kind == tkComma:
      discard p.advance()
      fields.add p.expect(tkIdent).value
  if p.matchIdent("FOR"):
    discard p.advance()
    forE = p.parseExpr()
  var delimited = false
  var sdf = false
  var delimChar = ","
  if p.matchIdent("DELIMITED"):
    discard p.advance(); delimited = true
    if p.matchIdent("WITH"):
      discard p.advance()
      if not p.atNewlineOrEof():
        delimChar = p.expect(tkStr).value
  elif p.matchIdent("SDF"):
    discard p.advance(); sdf = true
  Stmt(kind: sCopyTo, line: ln, copyFile: f, copyFields: fields, copyFor: forE,
       copyDelimited: delimited, copySdf: sdf, copyDelimChar: delimChar)

proc parseLocate(p: var Parser): Stmt =
  let ln = p.cur.line
  discard p.advance()   ## LOCATE
  discard p.matchIdentOpt("FOR")
  let forE = p.parseExpr()
  var whileE, nextE: Expr
  var rest = false
  while not p.atNewlineOrEof():
    if p.matchIdent("WHILE"):
      discard p.advance(); whileE = p.parseExpr()
    elif p.matchIdent("NEXT"):
      discard p.advance(); nextE = p.parseExpr()
    elif p.matchIdent("REST"):
      discard p.advance(); rest = true
    else: break
  Stmt(kind: sLocate, line: ln, locFor: forE, locWhile: whileE,
       locNext: nextE, locRest: rest)

# ---------------------------------------------------------------------------
# Main statement dispatcher
# ---------------------------------------------------------------------------

proc parseStmt(p: var Parser): Stmt =
  p.skipNewlines()
  let t = p.cur
  let ln = t.line

  case t.kind
  of tkAt:
    return p.parseAtStmt()

  of tkIdent:
    case t.value
    of "LOCAL":    return p.parseVarDecl(vsLocal)
    of "PRIVATE":  return p.parseVarDecl(vsPrivate)
    of "PUBLIC":   return p.parseVarDecl(vsPublic)
    of "STATIC":
      # STATIC FUNCTION / PROCEDURE is possible
      if p.peek().kind == tkIdent and p.peek().value in ["FUNCTION","PROCEDURE"]:
        discard p.advance()   # consume STATIC
        let s = p.parseProcOrFunc(p.cur.value == "FUNCTION")
        s.routineStatic = true
        return s
      return p.parseVarDecl(vsStatic)
    of "DECLARE", "DIMENSION":
      discard p.advance()
      let name = p.expect(tkIdent).value
      discard p.expect(tkLBracket)
      var sizes: seq[Expr]
      sizes.add p.parseExpr()
      while p.cur.kind == tkComma:
        discard p.advance()
        sizes.add p.parseExpr()
      discard p.expect(tkRBracket)
      return Stmt(kind: sDimension, line: ln, dimName: name, dimSizes: sizes)

    of "IF":   return p.parseIf()
    of "DO":
      discard p.advance()
      if p.matchIdent("WHILE"):  return p.parseDoWhile()
      if p.matchIdent("CASE"):   return p.parseDoCase()
      # DO procname[.EXT] [WITH args]
      var pname = p.expect(tkIdent).value
      # Handle optional .EXT suffix  (e.g. DO myfile.prg)
      if p.cur.kind == tkDot and p.peek(1).kind == tkIdent:
        discard p.advance()  # consume dot
        pname &= "." & p.advance().value
      var args: seq[Expr]
      if p.matchIdent("WITH"):
        discard p.advance()
        args = p.parseExprList()
      return Stmt(kind: sDoProc, line: ln, procName: pname, procArgs: args)

    of "FOR":        return p.parseFor()
    of "RETURN":
      discard p.advance()
      var rv: Expr
      if not p.atNewlineOrEof(): rv = p.parseExpr()
      return Stmt(kind: sReturn, line: ln, retVal: rv)
    of "EXIT":   discard p.advance(); return Stmt(kind: sExit, line: ln)
    of "LOOP":   discard p.advance(); return Stmt(kind: sLoop, line: ln)
    of "QUIT", "CANCEL": discard p.advance(); return Stmt(kind: sQuit, line: ln)

    of "PROCEDURE": return p.parseProcOrFunc(false)
    of "FUNCTION":  return p.parseProcOrFunc(true)

    # Screen
    of "READ":       discard p.advance(); return Stmt(kind: sRead, line: ln)
    of "CLEAR":
      discard p.advance()
      if p.matchIdent("SCREEN"): discard p.advance()
      elif p.matchIdent("GETS"):   discard p.advance(); return Stmt(kind: sClearGets, line: ln)
      elif p.matchIdent("MEMORY"): discard p.advance(); return Stmt(kind: sClearMem, line: ln)
      elif p.matchIdent("ALL"):    discard p.advance(); return Stmt(kind: sClearMem, line: ln)
      return Stmt(kind: sClearScreen, line: ln)
    of "CLS": discard p.advance(); return Stmt(kind: sClearScreen, line: ln)

    of "WAIT":
      discard p.advance()
      var msg, varN: Expr
      var toVar = ""
      if not p.atNewlineOrEof(): msg = p.parseExpr()
      if p.matchIdent("TO"):
        discard p.advance()
        toVar = p.expect(tkIdent).value
      return Stmt(kind: sWait, line: ln, waitMsg: msg, waitVar: toVar)

    of "ACCEPT":
      discard p.advance()
      let msg = p.parseExpr()
      discard p.expectIdent("TO")
      let v = p.expect(tkIdent).value
      return Stmt(kind: sAccept, line: ln, aiMsg: msg, aiVar: v)

    of "INPUT":
      discard p.advance()
      let msg = p.parseExpr()
      discard p.expectIdent("TO")
      let v = p.expect(tkIdent).value
      return Stmt(kind: sInput, line: ln, aiMsg: msg, aiVar: v)

    of "?", "QOUT":
      discard p.advance()
      var exprs: seq[Expr]
      if not p.atNewlineOrEof(): exprs = p.parseExprList()
      return Stmt(kind: sQOut, line: ln, qoutNewline: true, qoutExprs: exprs)

    of "??", "QQOUT":
      discard p.advance()
      var exprs: seq[Expr]
      if not p.atNewlineOrEof(): exprs = p.parseExprList()
      return Stmt(kind: sQOut, line: ln, qoutNewline: false, qoutExprs: exprs)

    of "MENU":
      discard p.advance()
      discard p.expectIdent("TO")
      let v = p.expect(tkIdent).value
      return Stmt(kind: sMenuTo, line: ln, menuVar: v)

    of "PROMPT":
      discard p.advance()
      let lbl = p.parseExpr()
      var msg: Expr
      if p.matchIdent("MESSAGE"):
        discard p.advance()
        msg = p.parseExpr()
      return Stmt(kind: sPrompt, line: ln, promptLabel: lbl, promptMsg: msg)

    of "KEYBOARD":
      discard p.advance()
      return Stmt(kind: sKeyboard, line: ln, kbExpr: p.parseExpr())

    of "SCROLL":
      discard p.advance()
      let r1 = p.parseExpr(); discard p.expect(tkComma)
      let c1 = p.parseExpr(); discard p.expect(tkComma)
      let r2 = p.parseExpr(); discard p.expect(tkComma)
      let c2 = p.parseExpr(); discard p.expect(tkComma)
      let n  = p.parseExpr()
      return Stmt(kind: sScroll, line: ln,
                  scR1: r1, scC1: c1, scR2: r2, scC2: c2, scLines: n)

    of "TBROWSE":
      discard p.advance()
      discard p.expectIdent("AT")
      let tbr = p.parseExpr(); discard p.expect(tkComma)
      let tbc = p.parseExpr()
      discard p.expectIdent("SIZE")
      let tbrows = p.parseExpr(); discard p.expect(tkComma)
      let tbcols = p.parseExpr()
      var alias = ""
      if p.matchIdent("OF"):
        discard p.advance()
        alias = p.advance().value
      return Stmt(kind: sTBrowse, line: ln,
                  tbRow: tbr, tbCol: tbc, tbRows: tbrows, tbCols: tbcols,
                  tbAlias: alias)

    # Database
    of "USE":          return p.parseUse()
    of "CLOSE":
      discard p.advance()
      if p.matchIdent("DATABASES"):
        discard p.advance()
        return Stmt(kind: sClose, line: ln, closeAll: true, closeAlias: "")
      var alias = ""
      if not p.atNewlineOrEof(): alias = p.advance().value
      return Stmt(kind: sClose, line: ln, closeAll: false, closeAlias: alias)
    of "SELECT":
      discard p.advance()
      return Stmt(kind: sSelect, line: ln, selectArea: p.parseExpr())
    of "APPEND":
      discard p.advance()
      if p.matchIdent("BLANK"): discard p.advance()
      elif p.matchIdent("FROM"):
        discard p.advance()
        let f = p.parseExpr()
        var forE: Expr
        if p.matchIdent("FOR"): discard p.advance(); forE = p.parseExpr()
        return Stmt(kind: sAppendFrom, line: ln, appendFile: f, appendFor: forE)
      return Stmt(kind: sAppendBlank, line: ln)
    of "REPLACE":      return p.parseReplace()
    of "DELETE":
      discard p.advance()
      var recE: Expr
      if p.matchIdent("RECORD"):
        discard p.advance(); recE = p.parseExpr()
      return Stmt(kind: sDelete, line: ln, delRecord: recE)
    of "RECALL": discard p.advance(); return Stmt(kind: sRecall, line: ln)
    of "PACK":   discard p.advance(); return Stmt(kind: sPack, line: ln)
    of "ZAP":    discard p.advance(); return Stmt(kind: sZap, line: ln)
    of "REINDEX": discard p.advance(); return Stmt(kind: sReindex, line: ln)
    of "CONTINUE": discard p.advance(); return Stmt(kind: sContinue, line: ln)
    of "GO", "GOTO":
      discard p.advance()
      if p.matchIdent("TOP"):    discard p.advance(); return Stmt(kind: sGo, line: ln, goTop: true)
      if p.matchIdent("BOTTOM"): discard p.advance(); return Stmt(kind: sGo, line: ln, goBottom: true)
      return Stmt(kind: sGo, line: ln, goExpr: p.parseExpr())
    of "SKIP":
      discard p.advance()
      var n: Expr
      if not p.atNewlineOrEof(): n = p.parseExpr()
      return Stmt(kind: sSkip, line: ln, skipN: n)
    of "SEEK":
      discard p.advance()
      let e = p.parseExpr()
      var soft = false
      if p.matchIdent("SOFTSEEK"): discard p.advance(); soft = true
      return Stmt(kind: sSeek, line: ln, seekExpr: e, seekSoft: soft)
    of "LOCATE":  return p.parseLocate()
    of "INDEX":   return p.parseIndexOn()
    of "COPY":    return p.parseCopyTo()
    of "COUNT":
      discard p.advance()
      var v = ""; var forE: Expr
      if p.matchIdent("TO"):  discard p.advance(); v = p.expect(tkIdent).value
      if p.matchIdent("FOR"): discard p.advance(); forE = p.parseExpr()
      return Stmt(kind: sCountTo, line: ln, countVar: v, countFor: forE)
    of "SUM":
      discard p.advance()
      let e = p.parseExpr()
      discard p.expectIdent("TO")
      let v = p.expect(tkIdent).value
      var forE: Expr
      if p.matchIdent("FOR"): discard p.advance(); forE = p.parseExpr()
      return Stmt(kind: sSumTo, line: ln, sumExpr: e, sumVar: v, sumFor: forE)

    of "AVERAGE":
      discard p.advance()
      let e = p.parseExpr()
      discard p.expectIdent("TO")
      let v = p.expect(tkIdent).value
      var forE: Expr
      if p.matchIdent("FOR"): discard p.advance(); forE = p.parseExpr()
      return Stmt(kind: sAverage, line: ln, avgExpr: e, avgVar: v, avgFor: forE)

    of "STORE":
      discard p.advance()
      let e = p.parseExpr()
      discard p.expectIdent("TO")
      let target = Expr(kind: eIdent, name: p.expect(tkIdent).value, line: ln)
      return Stmt(kind: sAssign, line: ln, assignTarget: target, assignValue: e)

    of "LIST", "DISPLAY":
      let isDisplay = t.value == "DISPLAY"
      discard p.advance()
      var fields: seq[string]
      var forE, whileE, nextE: Expr
      var rest, off = false
      # Optional OFF keyword
      if p.matchIdent("OFF"): discard p.advance(); off = true
      # Optional field list (bare idents not followed by keywords)
      while p.cur.kind == tkIdent and
            p.cur.value notin ["FOR","WHILE","NEXT","REST","OFF","TO"] and
            not p.atNewlineOrEof():
        fields.add p.advance().value
        if p.cur.kind == tkComma: discard p.advance()
        else: break
      if p.matchIdent("FOR"):   discard p.advance(); forE   = p.parseExpr()
      if p.matchIdent("WHILE"): discard p.advance(); whileE = p.parseExpr()
      if p.matchIdent("NEXT"):  discard p.advance(); nextE  = p.parseExpr()
      if p.matchIdent("REST"):  discard p.advance(); rest   = true
      return Stmt(kind: sListDisplay, line: ln,
        ldFields: fields, ldFor: forE, ldWhile: whileE,
        ldNext: nextE, ldRest: rest, ldOff: off, ldDisplay: isDisplay)

    of "SORT":
      discard p.advance()
      discard p.expectIdent("TO")
      let f = p.parseExpr()
      discard p.expectIdent("ON")
      var flds: seq[string]
      flds.add p.expect(tkIdent).value
      while p.cur.kind == tkComma:
        discard p.advance(); flds.add p.expect(tkIdent).value
      var forE: Expr
      if p.matchIdent("FOR"): discard p.advance(); forE = p.parseExpr()
      return Stmt(kind: sSortTo, line: ln, sortFile: f, sortFields: flds, sortFor: forE)

    of "TOTAL":
      discard p.advance()
      discard p.expectIdent("ON")
      let expr = p.parseExpr()
      discard p.expectIdent("TO")
      let f = p.parseExpr()
      var flds: seq[string]
      if p.matchIdent("FIELDS"):
        discard p.advance()
        flds.add p.expect(tkIdent).value
        while p.cur.kind == tkComma:
          discard p.advance(); flds.add p.expect(tkIdent).value
      var forE: Expr
      if p.matchIdent("FOR"): discard p.advance(); forE = p.parseExpr()
      return Stmt(kind: sTotalOn, line: ln,
        totalExpr: expr, totalFile: f, totalFields: flds, totalFor: forE)

    of "ERASE", "DELETE FILE":
      discard p.advance()
      if t.value == "DELETE" and p.matchIdent("FILE"): discard p.advance()
      return Stmt(kind: sErase, line: ln, eraseFile: p.parseExpr())

    of "RENAME":
      discard p.advance()
      let oldF = p.parseExpr()
      discard p.expectIdent("TO")
      let newF = p.parseExpr()
      return Stmt(kind: sRename, line: ln, renameFrom: oldF, renameTo: newF)

    of "SAVE":
      discard p.advance()
      discard p.expectIdent("TO")
      let f = p.parseExpr()
      var saveAll = false; var saveLike = ""
      if p.matchIdent("ALL"):
        discard p.advance(); saveAll = true
        if p.matchIdent("LIKE"):
          discard p.advance()
          saveLike = p.expect(tkStr).value
      return Stmt(kind: sSaveTo, line: ln, saveFile: f, saveAll: saveAll, saveLike: saveLike)

    of "RESTORE":
      discard p.advance()
      discard p.expectIdent("FROM")
      let f = p.parseExpr()
      var additive = false
      if p.matchIdent("ADDITIVE"): discard p.advance(); additive = true
      return Stmt(kind: sRestoreFrom, line: ln, restoreFile: f, restoreAdditive: additive)

    of "CREATE":
      discard p.advance()
      return Stmt(kind: sCreate, line: ln, structFile: p.parseExpr())

    of "MODIFY":
      discard p.advance()
      if p.matchIdent("STRUCTURE"):
        discard p.advance()
        var f: Expr
        if not p.atNewlineOrEof(): f = p.parseExpr()
        return Stmt(kind: sModifyStruct, line: ln, structFile: f)
      # MODIFY COMMAND / FILE — treat as no-op
      if not p.atNewlineOrEof(): discard p.parseExpr()
      return Stmt(kind: sExprStmt, line: ln,
        exprStmt: Expr(kind: eNil, line: ln))

    of "SET": return p.parseSet()

    of "BEGIN":
      discard p.advance()
      discard p.matchIdentOpt("SEQUENCE")
      let body = p.parseBody(["RECOVER","END"])
      var recVar = ""
      var recBody: seq[Stmt]
      if p.matchIdent("RECOVER"):
        discard p.advance()
        if p.matchIdent("USING"):
          discard p.advance()
          recVar = p.expect(tkIdent).value
        recBody = p.parseBody(["END"])
      discard p.matchIdentOpt("END")
      discard p.matchIdentOpt("SEQUENCE")
      return Stmt(kind: sBeginSeq, line: ln,
                  seqBody: body, recoverVar: recVar, recoverBody: recBody)

    of "RUN", "!":
      discard p.advance()
      var e: Expr
      if not p.atNewlineOrEof(): e = p.parseExpr()
      return Stmt(kind: sRun, line: ln, runExpr: e)

    of "RELEASE":
      discard p.advance()
      var releaseAll = false
      var likePat = ""
      var exceptPat = ""
      var names: seq[string]
      if p.matchIdent("ALL"):
        discard p.advance(); releaseAll = true
        if p.matchIdent("LIKE"):
          discard p.advance()
          likePat = p.expect(tkIdent).value
        elif p.matchIdent("EXCEPT"):
          discard p.advance()
          exceptPat = p.expect(tkIdent).value
      else:
        while not p.atNewlineOrEof():
          names.add p.expect(tkIdent).value
          if p.cur.kind == tkComma: discard p.advance()
          else: break
      return Stmt(kind: sRelease, line: ln,
                  releaseAll: releaseAll, releaseLike: likePat,
                  releaseExcept: exceptPat, releaseNames: names)

    of "TYPE":
      discard p.advance()
      return Stmt(kind: sType, line: ln, typeFile: p.parseExpr())

    of "DIR":
      discard p.advance()
      var mask: Expr
      if not p.atNewlineOrEof(): mask = p.parseExpr()
      return Stmt(kind: sDir, line: ln, dirMask: mask)

    of "PARAMETERS":
      discard p.advance()
      var names: seq[string]
      names.add p.expect(tkIdent).value
      while p.cur.kind == tkComma:
        discard p.advance()
        names.add p.expect(tkIdent).value
      return Stmt(kind: sParameters, line: ln, paramNames: names)

    of "REPORT":
      discard p.advance()
      discard p.matchIdentOpt("FORM")
      let f = p.parseExpr()
      var forE, whileE: Expr
      var heading = ""
      var toPrint, plain = false
      while not p.atNewlineOrEof():
        if p.matchIdent("FOR"):     discard p.advance(); forE = p.parseExpr()
        elif p.matchIdent("WHILE"): discard p.advance(); whileE = p.parseExpr()
        elif p.matchIdent("HEADING"):
          discard p.advance()
          heading = p.expect(tkStr).value
        elif p.matchIdent("TO"):
          discard p.advance()
          if p.matchIdent("PRINT"): discard p.advance(); toPrint = true
        elif p.matchIdent("PLAIN"): discard p.advance(); plain = true
        elif p.matchIdent("NOEJECT"): discard p.advance()
        else: break
      return Stmt(kind: sReportForm, line: ln,
        formFile: f, formFor: forE, formWhile: whileE,
        formHeading: heading, formToPrint: toPrint, formPlain: plain)

    of "LABEL":
      discard p.advance()
      discard p.matchIdentOpt("FORM")
      let f = p.parseExpr()
      var forE, whileE: Expr
      var toPrint, sample = false
      while not p.atNewlineOrEof():
        if p.matchIdent("FOR"):     discard p.advance(); forE = p.parseExpr()
        elif p.matchIdent("WHILE"): discard p.advance(); whileE = p.parseExpr()
        elif p.matchIdent("TO"):
          discard p.advance()
          if p.matchIdent("PRINT"): discard p.advance(); toPrint = true
        elif p.matchIdent("SAMPLE"): discard p.advance(); sample = true
        else: break
      return Stmt(kind: sLabelForm, line: ln,
        formFile: f, formFor: forE, formWhile: whileE,
        formToPrint: toPrint)

    of "DEFAULT":
      ## DEFAULT var1 TO val1 [, var2 TO val2 ...]
      ## Assigns val to var only if var is currently NIL.
      discard p.advance()
      var assigns: seq[Stmt]
      while true:
        let vname = p.expect(tkIdent).value
        discard p.expectIdent("TO")
        let val = p.parseExpr()
        # Build: IF var == NIL THEN var := val
        assigns.add Stmt(kind: sIf, line: ln,
          ifCond: Expr(kind: eBinOp, op: opEq, line: ln,
            left: Expr(kind: eIdent, name: vname, line: ln),
            right: Expr(kind: eNil, line: ln)),
          ifBody: @[Stmt(kind: sAssign, line: ln,
            assignTarget: Expr(kind: eIdent, name: vname, line: ln),
            assignValue: val)],
          elseIfs: @[], elseBody: @[])
        if p.cur.kind != tkComma: break
        discard p.advance()
      if assigns.len == 1: return assigns[0]
      # Wrap multiple in a sequence using IF true to group
      return Stmt(kind: sIf, line: ln,
        ifCond: Expr(kind: eLitBool, bval: true, line: ln),
        ifBody: assigns, elseIfs: @[], elseBody: @[])

    else:
      # Could be:  ident := expr  or  ident = expr (assignment)
      #        or  funcall(args)  (expression statement)
      let name = t.value
      discard p.advance()
      if p.cur.kind == tkAssign or (p.cur.kind == tkEq and
          p.peek().kind notin {tkNewline, tkEof}):
        discard p.advance()
        let rhs = p.parseExpr()
        return Stmt(kind: sAssign, line: ln,
          assignTarget: Expr(kind: eIdent, name: name, line: ln),
          assignValue: rhs)
      # Put back and treat as expression statement
      dec p.pos
      let e = p.parseExpr()
      return Stmt(kind: sExprStmt, line: ln, exprStmt: e)

  else:
    raise newException(ParseError,
      "line " & $ln & ": unexpected token '" & t.value & "'")

# ---------------------------------------------------------------------------
# Body parser — reads statements until one of the stop words
# ---------------------------------------------------------------------------

proc parseBody(p: var Parser, endWords: varargs[string]): seq[Stmt] =
  result = @[]
  while true:
    p.skipNewlines()
    if p.cur.kind == tkEof: break
    # Check stop words
    if p.cur.kind == tkIdent:
      for w in endWords:
        if p.cur.value == w.toUpperAscii(): return
    result.add p.parseStmt()
    if not p.atNewlineOrEof():
      discard p.advance()   ## consume separator

# ---------------------------------------------------------------------------
# Top-level parse entry point
# ---------------------------------------------------------------------------

proc parse*(src: string): Program =
  let toks = tokenise(src)
  var p = Parser(toks: toks, pos: 0)
  var stmts: seq[Stmt]
  while p.cur.kind != tkEof:
    p.skipNewlines()
    if p.cur.kind == tkEof: break
    stmts.add p.parseStmt()
  Program(stmts: stmts)
