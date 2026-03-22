## lexer.nim — NimBase CA-Clipper tokenizer
## Case-insensitive. All identifiers/keywords emitted in UPPERCASE.
## Handles: @ commands, DO WHILE vs DO proc, codeblocks, date literals.

import std/strutils

type
  TokKind* = enum
    # Literals
    tkInt, tkFloat, tkStr, tkDate    ## {2024/01/15} or CTOD-style
    # Identifiers and keywords
    tkIdent                          ## upcase identifier / keyword
    # Punctuation
    tkAt                             ## @
    tkComma                          ## ,
    tkDot                            ## .
    tkColon                          ## :
    tkAssign                         ## :=
    tkArrow                          ## ->  (alias->field)
    tkLParen, tkRParen               ## ( )
    tkLBracket, tkRBracket           ## [ ]
    tkLBrace, tkRBrace               ## { }
    tkPipe                           ## |  (codeblock params)
    tkSemi                           ## ;  (line continuation / separator)
    tkAmpersand                      ## &  (macro substitution)
    # Arithmetic
    tkPlus, tkMinus, tkStar, tkSlash, tkPow  ## + - * / ^
    # Comparison / logical (also returned as tkIdent for .AND. .OR. .NOT.)
    tkEq                             ## =
    tkNeq                            ## <>  or  !=
    tkLt, tkGt, tkLe, tkGe          ## <  >  <=  >=
    tkExact                          ## ==  (exact equality)
    # Boolean literals
    tkTrue, tkFalse                  ## .T. .TRUE.  /  .F. .FALSE.
    tkNil                            ## NIL
    # Special
    tkNewline                        ## end of logical line
    tkEof

  Token* = object
    kind*:  TokKind
    value*: string    ## raw text (uppercased for idents/keywords)
    line*:  int

  Lexer* = object
    src*:   string
    pos*:   int
    line*:  int
    tokens*: seq[Token]

# ---------------------------------------------------------------------------
# Reserved words that are NOT identifiers in expressions
# (kept here for reference — the parser distinguishes them by value)
# ---------------------------------------------------------------------------
const Keywords* = [
  "IF", "ELSEIF", "ELSE", "ENDIF",
  "DO", "WHILE", "ENDDO",
  "FOR", "TO", "STEP", "NEXT",
  "CASE", "OTHERWISE", "ENDCASE",
  "RETURN", "EXIT", "LOOP",
  "PROCEDURE", "FUNCTION", "PARAMETERS",
  "LOCAL", "PRIVATE", "PUBLIC", "STATIC",
  "DECLARE", "DIMENSION",
  # DB commands
  "USE", "CLOSE", "SELECT", "APPEND", "REPLACE", "WITH",
  "DELETE", "RECALL", "PACK", "ZAP",
  "GO", "GOTO", "TOP", "BOTTOM", "SKIP",
  "SEEK", "LOCATE", "CONTINUE", "INDEX", "ON", "REINDEX",
  "COPY", "STRUCTURE", "FIELDS",
  "COUNT", "SUM", "AVERAGE",
  # Screen
  "SAY", "GET", "READ", "CLEAR", "SCREEN", "GETS",
  "WAIT", "ACCEPT", "INPUT",
  "MENU", "PROMPT", "MESSAGE",
  "PICTURE", "VALID", "WHEN", "COLOR",
  # SET
  "SET", "EXACT", "DELETED", "CENTURY", "DATE", "FORMAT",
  "DEFAULT", "PATH", "ORDER",
  # Misc
  "NIL", "QUIT", "CANCEL", "STORE",
]

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

proc peek(l: Lexer, offset = 0): char {.inline.} =
  let i = l.pos + offset
  if i < l.src.len: l.src[i] else: '\0'

proc advance(l: var Lexer): char {.inline.} =
  result = l.src[l.pos]
  inc l.pos

proc addTok(l: var Lexer, kind: TokKind, value = "") =
  l.tokens.add Token(kind: kind, value: value, line: l.line)

proc skipLineComment(l: var Lexer) =
  ## Skip from // or && to end of line
  while l.pos < l.src.len and l.src[l.pos] != '\n':
    inc l.pos

proc skipBlockComment(l: var Lexer) =
  ## Skip /* … */
  while l.pos + 1 < l.src.len:
    if l.src[l.pos] == '*' and l.src[l.pos+1] == '/':
      l.pos += 2
      return
    if l.src[l.pos] == '\n': inc l.line
    inc l.pos

proc readString(l: var Lexer, delim: char): Token =
  ## Read a quoted string; handles doubled-quote escaping
  var s = ""
  while l.pos < l.src.len:
    let c = l.src[l.pos]
    if c == delim:
      inc l.pos
      # doubled delimiter = escaped quote
      if l.pos < l.src.len and l.src[l.pos] == delim:
        s.add(delim)
        inc l.pos
      else:
        break
    elif c == '\n':
      inc l.line
      s.add(c)
      inc l.pos
    else:
      s.add(c)
      inc l.pos
  Token(kind: tkStr, value: s, line: l.line)

proc readNumber(l: var Lexer): Token =
  var s = ""
  var isFloat = false
  while l.pos < l.src.len and (l.src[l.pos].isDigit or l.src[l.pos] == '.'):
    if l.src[l.pos] == '.':
      # look-ahead: make sure it's decimal point, not .AND. etc.
      if l.pos + 1 < l.src.len and l.src[l.pos+1].isDigit:
        isFloat = true
        s.add(l.src[l.pos])
        inc l.pos
      else:
        break
    else:
      s.add(l.src[l.pos])
      inc l.pos
  if isFloat:
    Token(kind: tkFloat, value: s, line: l.line)
  else:
    Token(kind: tkInt, value: s, line: l.line)

proc readIdent(l: var Lexer): Token =
  ## Read identifier, upcase it, check for boolean literals
  var s = ""
  while l.pos < l.src.len:
    let c = l.src[l.pos]
    if c.isAlphaNumeric or c == '_':
      s.add(c)
      inc l.pos
    else:
      break
  let up = s.toUpperAscii()
  let kind = case up
    of "T", "TRUE":   tkTrue
    of "F", "FALSE":  tkFalse
    of "NIL":         tkNil
    else:             tkIdent
  Token(kind: kind, value: up, line: l.line)

proc readDotKeyword(l: var Lexer): Token =
  ## Called after consuming first '.'; reads .T. .F. .AND. .OR. .NOT. .TRUE. .FALSE.
  ## On failure returns a tkDot token.
  let start = l.pos
  var s = ""
  while l.pos < l.src.len and (l.src[l.pos].isAlphaNumeric):
    s.add(l.src[l.pos])
    inc l.pos
  let up = s.toUpperAscii()
  if l.pos < l.src.len and l.src[l.pos] == '.':
    inc l.pos   ## consume closing dot
    case up
    of "T", "TRUE":  return Token(kind: tkTrue,  value: ".T.", line: l.line)
    of "F", "FALSE": return Token(kind: tkFalse, value: ".F.", line: l.line)
    of "AND":        return Token(kind: tkIdent,  value: ".AND.", line: l.line)
    of "OR":         return Token(kind: tkIdent,  value: ".OR.",  line: l.line)
    of "NOT":        return Token(kind: tkIdent,  value: ".NOT.", line: l.line)
    else: discard
  # Not a recognised .keyword. — back up and return plain dot
  l.pos = start
  Token(kind: tkDot, value: ".", line: l.line)

proc readDateLiteral(l: var Lexer): Token =
  ## Read {YYYY/MM/DD} or {} (empty date / codeblock start is handled elsewhere)
  ## Called after consuming '{'; if no digit follows, caller treats as tkLBrace.
  let start = l.pos
  var s = ""
  while l.pos < l.src.len and l.src[l.pos] != '}' and l.src[l.pos] != '\n':
    s.add(l.src[l.pos])
    inc l.pos
  if l.pos < l.src.len and l.src[l.pos] == '}':
    inc l.pos
    return Token(kind: tkDate, value: s.replace("/","").replace("-",""), line: l.line)
  # No closing brace — not a date, reset
  l.pos = start
  Token(kind: tkLBrace, value: "{", line: l.line)

# ---------------------------------------------------------------------------
# Main tokenise procedure
# ---------------------------------------------------------------------------

proc tokenise*(src: string): seq[Token] =
  var l = Lexer(src: src, pos: 0, line: 1)

  while l.pos < l.src.len:
    let c = l.src[l.pos]

    # Whitespace (non-newline)
    if c in {' ', '\t', '\r'}:
      inc l.pos
      continue

    # Newline
    if c == '\n':
      # Emit newline only if last token was meaningful (not another newline)
      if l.tokens.len > 0 and l.tokens[^1].kind != tkNewline:
        l.addTok(tkNewline)
      inc l.pos
      inc l.line
      continue

    # Line continuation with semicolon at end of line
    if c == ';':
      # peek to end of line — if ; is used as statement separator emit it,
      # but if used as continuation (CA-Clipper style) skip newline
      inc l.pos
      # skip trailing whitespace then newline
      while l.pos < l.src.len and l.src[l.pos] in {' ', '\t', '\r'}:
        inc l.pos
      if l.pos < l.src.len and l.src[l.pos] == '\n':
        inc l.pos
        inc l.line
      else:
        l.addTok(tkSemi)
      continue

    # Line comments: NOTE, *, //
    if c == '*' and (l.tokens.len == 0 or l.tokens[^1].kind == tkNewline):
      l.skipLineComment()
      continue
    if c == '/' and l.peek(1) == '/':
      l.skipLineComment()
      continue
    if c == '&' and l.peek(1) == '&':
      l.skipLineComment()
      continue
    if (c == 'N' or c == 'n') and l.src[l.pos..min(l.pos+3, l.src.len-1)].toUpperAscii() == "NOTE":
      l.skipLineComment()
      continue

    # Block comment
    if c == '/' and l.peek(1) == '*':
      l.pos += 2
      l.skipBlockComment()
      continue

    # Strings
    if c in {'"', '\'', '`'}:
      inc l.pos
      l.tokens.add l.readString(c)
      continue

    # Numbers
    if c.isDigit:
      l.tokens.add l.readNumber()
      continue

    # Identifiers / keywords
    if c.isAlphaAscii or c == '_':
      l.tokens.add l.readIdent()
      continue

    # @ command prefix
    if c == '@':
      inc l.pos
      l.addTok(tkAt, "@")
      continue

    # . operator or .T. .F. .AND. etc
    if c == '.':
      inc l.pos
      if l.pos < l.src.len and l.src[l.pos].isAlphaAscii:
        l.tokens.add l.readDotKeyword()
      else:
        l.addTok(tkDot, ".")
      continue

    # { — could be date literal or codeblock/array
    if c == '{':
      inc l.pos
      if l.pos < l.src.len and l.src[l.pos].isDigit:
        l.tokens.add l.readDateLiteral()
      else:
        l.addTok(tkLBrace, "{")
      continue

    # Two-char operators
    if c == ':' and l.peek(1) == '=':
      l.pos += 2; l.addTok(tkAssign, ":="); continue
    if c == '-' and l.peek(1) == '>':
      l.pos += 2; l.addTok(tkArrow, "->"); continue
    if c == '<' and l.peek(1) == '>':
      l.pos += 2; l.addTok(tkNeq, "<>"); continue
    if c == '!' and l.peek(1) == '=':
      l.pos += 2; l.addTok(tkNeq, "!="); continue
    if c == '<' and l.peek(1) == '=':
      l.pos += 2; l.addTok(tkLe, "<="); continue
    if c == '>' and l.peek(1) == '=':
      l.pos += 2; l.addTok(tkGe, ">="); continue
    if c == '=' and l.peek(1) == '=':
      l.pos += 2; l.addTok(tkExact, "=="); continue

    # Single-char operators
    inc l.pos
    case c
    of '=': l.addTok(tkEq,       "=")
    of '<': l.addTok(tkLt,       "<")
    of '>': l.addTok(tkGt,       ">")
    of '+': l.addTok(tkPlus,     "+")
    of '-': l.addTok(tkMinus,    "-")
    of '*': l.addTok(tkStar,     "*")
    of '/': l.addTok(tkSlash,    "/")
    of '^': l.addTok(tkPow,      "^")
    of ',': l.addTok(tkComma,    ",")
    of ':': l.addTok(tkColon,    ":")
    of '(': l.addTok(tkLParen,   "(")
    of ')': l.addTok(tkRParen,   ")")
    of '[': l.addTok(tkLBracket, "[")
    of ']': l.addTok(tkRBracket, "]")
    of '}': l.addTok(tkRBrace,   "}")
    of '|': l.addTok(tkPipe,     "|")
    of '&': l.addTok(tkAmpersand,"&")
    of '!': l.addTok(tkIdent,    ".NOT.")   ## ! = .NOT. in Clipper
    else: discard   ## unknown char — skip silently

  # Ensure final newline
  if l.tokens.len > 0 and l.tokens[^1].kind != tkNewline:
    l.addTok(tkNewline)
  l.addTok(tkEof)

  l.tokens
