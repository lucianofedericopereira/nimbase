## builtins.nim — NimBase built-in function library
## ~40 CA-Clipper built-in functions mapped to Nim equivalents.

import std/[strutils, math, times, tables, sequtils, unicode, random, os]
import ast

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

proc requireN(name: string, args: seq[Value], n: int) =
  if args.len < n:
    raise newException(ValueError,
      name & "() requires at least " & $n & " argument(s), got " & $args.len)

proc toNum(v: Value): float =
  case v.kind
  of vkInt:   float(v.ival)
  of vkFloat: v.fval
  of vkStr:
    try: parseFloat(v.sval)
    except: 0.0
  else: 0.0

proc toInt(v: Value): int =
  case v.kind
  of vkInt:   v.ival
  of vkFloat: int(v.fval)
  of vkStr:
    try: parseInt(v.sval)
    except: 0
  else: 0

proc toStr(v: Value): string =
  case v.kind
  of vkNil:       ""
  of vkBool:      (if v.bval: ".T." else: ".F.")
  of vkInt:       $v.ival
  of vkFloat:     $v.fval
  of vkStr:       v.sval
  of vkDate:      v.dval.format("dd/MM/yyyy")
  of vkArray:     "[Array]"
  of vkCodeBlock: "{||...}"

proc parseDateStr(s: string): DateTime =
  ## Parse YYYYMMDD or YYYY/MM/DD or DD/MM/YYYY
  let clean = s.replace("/","").replace("-","")
  if clean.len == 8:
    try:
      let y = parseInt(clean[0..3])
      let m = parseInt(clean[4..5])
      let d = parseInt(clean[6..7])
      return dateTime(y, Month(m), MonthdayRange(d))
    except: discard
  now()  ## fallback

# ---------------------------------------------------------------------------
# String functions
# ---------------------------------------------------------------------------

proc bfSubstr(args: seq[Value]): Value =
  requireN("SUBSTR", args, 2)
  let s = toStr(args[0])
  let start = max(1, toInt(args[1])) - 1  # 1-based → 0-based
  let length = if args.len >= 3: toInt(args[2]) else: s.len
  let runes = s.toRunes()
  let i = min(start, runes.len)
  let j = min(i + length, runes.len)
  strVal($runes[i..<j])

proc bfLeft(args: seq[Value]): Value =
  requireN("LEFT", args, 2)
  let s = toStr(args[0])
  let n = max(0, toInt(args[1]))
  let runes = s.toRunes()
  strVal($runes[0..<min(n, runes.len)])

proc bfRight(args: seq[Value]): Value =
  requireN("RIGHT", args, 2)
  let s = toStr(args[0])
  let n = max(0, toInt(args[1]))
  let runes = s.toRunes()
  let start = max(0, runes.len - n)
  strVal($runes[start..^1])

proc bfTrim(args: seq[Value]): Value =
  requireN("TRIM", args, 1)
  strVal(toStr(args[0]).strip(leading = false))

proc bfLTrim(args: seq[Value]): Value =
  requireN("LTRIM", args, 1)
  strVal(toStr(args[0]).strip(trailing = false))

proc bfRTrim(args: seq[Value]): Value = bfTrim(args)

proc bfAllTrim(args: seq[Value]): Value =
  requireN("ALLTRIM", args, 1)
  strVal(toStr(args[0]).strip())

proc bfUpper(args: seq[Value]): Value =
  requireN("UPPER", args, 1)
  strVal(toStr(args[0]).toUpperAscii())

proc bfLower(args: seq[Value]): Value =
  requireN("LOWER", args, 1)
  strVal(toStr(args[0]).toLowerAscii())

proc bfLen(args: seq[Value]): Value =
  requireN("LEN", args, 1)
  case args[0].kind
  of vkStr:   intVal(args[0].sval.runeLen)
  of vkArray: intVal(args[0].aval.len)
  else:       intVal(toStr(args[0]).len)

proc bfStr(args: seq[Value]): Value =
  ## STR(n, width, dec) → right-justified numeric string
  requireN("STR", args, 1)
  let n = toNum(args[0])
  let width = if args.len >= 2: toInt(args[1]) else: 10
  let dec   = if args.len >= 3: toInt(args[2]) else: 0
  var s: string
  if dec > 0:
    s = n.formatFloat(ffDecimal, dec)
  else:
    s = $int(n)
  # right-justify
  while s.len < width: s = " " & s
  strVal(s)

proc bfVal(args: seq[Value]): Value =
  requireN("VAL", args, 1)
  let s = toStr(args[0]).strip()
  if '.' in s:
    try: floatVal(parseFloat(s)) except: floatVal(0.0)
  else:
    try: intVal(parseInt(s)) except: intVal(0)

proc bfReplicate(args: seq[Value]): Value =
  requireN("REPLICATE", args, 2)
  strVal(toStr(args[0]).repeat(toInt(args[1])))

proc bfSpace(args: seq[Value]): Value =
  requireN("SPACE", args, 1)
  strVal(" ".repeat(toInt(args[0])))

proc bfPadL(args: seq[Value]): Value =
  requireN("PADL", args, 2)
  let s = toStr(args[0])
  let n = toInt(args[1])
  let pad = if args.len >= 3: toStr(args[2])[0] else: ' '
  var r = s
  while r.runeLen < n: r = $pad & r
  strVal(r)

proc bfPadR(args: seq[Value]): Value =
  requireN("PADR", args, 2)
  let s = toStr(args[0])
  let n = toInt(args[1])
  let pad = if args.len >= 3: toStr(args[2])[0] else: ' '
  var r = s
  while r.runeLen < n: r = r & $pad
  strVal(r)

proc bfPadC(args: seq[Value]): Value =
  requireN("PADC", args, 2)
  let s = toStr(args[0])
  let n = toInt(args[1])
  let pad = if args.len >= 3: toStr(args[2])[0] else: ' '
  var r = s
  var left = true
  while r.runeLen < n:
    if left: r = $pad & r else: r = r & $pad
    left = not left
  strVal(r)

proc bfAt(args: seq[Value]): Value =
  ## AT(needle, haystack [, occurrence]) → 1-based position or 0
  requireN("AT", args, 2)
  let needle = toStr(args[0])
  let hay    = toStr(args[1])
  let occ    = if args.len >= 3: toInt(args[2]) else: 1
  var count = 0
  var i = 0
  while i <= hay.len - needle.len:
    if hay[i..<i+needle.len] == needle:
      inc count
      if count == occ: return intVal(i + 1)  ## 1-based
      i += needle.len
    else:
      inc i
  intVal(0)

proc bfRAt(args: seq[Value]): Value =
  requireN("RAT", args, 2)
  let needle = toStr(args[0])
  let hay    = toStr(args[1])
  var last = 0
  var i = 0
  while i <= hay.len - needle.len:
    if hay[i..<i+needle.len] == needle:
      last = i + 1
      i += needle.len
    else:
      inc i
  intVal(last)

proc bfStrTran(args: seq[Value]): Value =
  requireN("STRTRAN", args, 3)
  let src  = toStr(args[0])
  let old  = toStr(args[1])
  let repl = toStr(args[2])
  strVal(src.replace(old, repl))

proc bfChr(args: seq[Value]): Value =
  requireN("CHR", args, 1)
  strVal($chr(toInt(args[0])))

proc bfAsc(args: seq[Value]): Value =
  requireN("ASC", args, 1)
  let s = toStr(args[0])
  intVal(if s.len > 0: int(s[0]) else: 0)

proc bfTransform(args: seq[Value]): Value =
  ## TRANSFORM(expr, picture) — format value according to Clipper picture string.
  ## Supported: @! (upper), @E (European date), 9 (digit), A (alpha),
  ##            X (any char), # (digit/space/sign), L (logical), N (numeric+neg),
  ##            comma in template, . (decimal point)
  requireN("TRANSFORM", args, 2)
  let pic = toStr(args[1])
  let v   = args[0]

  ## Split @-functions from template (picture = "@funcs template" or just "template")
  var funcs = ""
  var tmpl  = pic
  if pic.len > 0 and pic[0] == '@':
    let sp = pic.find(' ')
    if sp < 0:
      funcs = pic[1..^1].toUpperAscii()
      tmpl  = ""
    else:
      funcs = pic[1..<sp].toUpperAscii()
      tmpl  = pic[sp+1..^1]

  var s = toStr(v)

  ## Apply function codes
  if 'E' in funcs:
    ## @E — European date DD/MM/YY
    if v.kind == vkDate: s = v.dval.format("dd/MM/yy")
  if 'D' in funcs:
    if v.kind == vkDate: s = v.dval.format("dd/MM/yyyy")
  if '!' in funcs: s = s.toUpperAscii()
  if 'R' in funcs and tmpl.len > 0:
    ## @R — insert literals from template into string
    var res = ""
    var si = 0
    for ch in tmpl:
      if ch in {'9','A','X','#','L','N'}:
        if si < s.len: res &= s[si]; inc si
        else: res &= ' '
      else:
        res &= ch  ## literal passthrough
    return strVal(res)

  if tmpl.len == 0:
    return strVal(s)

  ## Template-driven formatting
  var res = ""
  var si = 0
  for ch in tmpl:
    case ch
    of '9', '#':
      if si < s.len: res &= s[si]; inc si
      else: res &= ' '
    of 'A':
      if si < s.len: res &= s[si]; inc si
      else: res &= ' '
    of 'X':
      if si < s.len: res &= s[si]; inc si
      else: res &= ' '
    of 'L':
      res &= (if v.isTruthy: "T" else: "F")
      inc si
    of 'N':
      if si < s.len: res &= s[si]; inc si
      else: res &= ' '
    else:
      res &= ch   ## literal (comma, period, dash, etc.)
  strVal(res)

# ---------------------------------------------------------------------------
# Date functions
# ---------------------------------------------------------------------------

proc bfDate(args: seq[Value]): Value =
  Value(kind: vkDate, dval: now())

proc bfCToD(args: seq[Value]): Value =
  requireN("CTOD", args, 1)
  Value(kind: vkDate, dval: parseDateStr(toStr(args[0])))

proc bfDToC(args: seq[Value]): Value =
  requireN("DTOC", args, 1)
  if args[0].kind == vkDate:
    strVal(args[0].dval.format("dd/MM/yyyy"))
  else:
    strVal(toStr(args[0]))

proc bfDToS(args: seq[Value]): Value =
  ## DTOS → "YYYYMMDD" string for index use
  requireN("DTOS", args, 1)
  if args[0].kind == vkDate:
    strVal(args[0].dval.format("yyyyMMdd"))
  else:
    strVal("")

proc bfYear(args: seq[Value]): Value =
  requireN("YEAR", args, 1)
  intVal(if args[0].kind == vkDate: args[0].dval.year else: 0)

proc bfMonth(args: seq[Value]): Value =
  requireN("MONTH", args, 1)
  intVal(if args[0].kind == vkDate: int(args[0].dval.month) else: 0)

proc bfDay(args: seq[Value]): Value =
  requireN("DAY", args, 1)
  intVal(if args[0].kind == vkDate: int(args[0].dval.monthday) else: 0)

proc bfDow(args: seq[Value]): Value =
  ## DOW → 1=Sunday … 7=Saturday
  requireN("DOW", args, 1)
  intVal(if args[0].kind == vkDate: (int(args[0].dval.weekday) + 1) mod 7 + 1 else: 0)

# ---------------------------------------------------------------------------
# Numeric functions
# ---------------------------------------------------------------------------

proc bfInt(args: seq[Value]): Value =
  requireN("INT", args, 1)
  intVal(int(toNum(args[0])))

proc bfAbs(args: seq[Value]): Value =
  requireN("ABS", args, 1)
  let n = toNum(args[0])
  if args[0].kind == vkInt: intVal(int(abs(n))) else: floatVal(abs(n))

proc bfMax(args: seq[Value]): Value =
  requireN("MAX", args, 2)
  let a = toNum(args[0]); let b = toNum(args[1])
  if a >= b: args[0] else: args[1]

proc bfMin(args: seq[Value]): Value =
  requireN("MIN", args, 2)
  let a = toNum(args[0]); let b = toNum(args[1])
  if a <= b: args[0] else: args[1]

proc bfRound(args: seq[Value]): Value =
  requireN("ROUND", args, 2)
  let n = toNum(args[0])
  let d = toInt(args[1])
  let m = pow(10.0, float(d))
  floatVal(round(n * m) / m)

proc bfMod(args: seq[Value]): Value =
  requireN("MOD", args, 2)
  let a = toNum(args[0]); let b = toNum(args[1])
  floatVal(a - (int(a / b).float * b))

proc bfSqrt(args: seq[Value]): Value =
  requireN("SQRT", args, 1)
  floatVal(sqrt(toNum(args[0])))

proc bfExp(args: seq[Value]): Value =
  requireN("EXP", args, 1)
  floatVal(exp(toNum(args[0])))

proc bfLog(args: seq[Value]): Value =
  requireN("LOG", args, 1)
  floatVal(ln(toNum(args[0])))

# ---------------------------------------------------------------------------
# Array functions
# ---------------------------------------------------------------------------

proc bfArray(args: seq[Value]): Value =
  requireN("ARRAY", args, 1)
  let n = toInt(args[0])
  arrayVal(newSeq[Value](n).mapIt(nilVal()))

proc bfAAdd(args: seq[Value]): Value =
  requireN("AADD", args, 2)
  if args[0].kind != vkArray:
    raise newException(ValueError, "AADD: first arg must be array")
  args[0].aval.add args[1]
  args[1]

proc bfASize(args: seq[Value]): Value =
  requireN("ASIZE", args, 2)
  if args[0].kind != vkArray:
    raise newException(ValueError, "ASIZE: first arg must be array")
  let newLen = toInt(args[1])
  let cur = args[0].aval.len
  if newLen > cur:
    for _ in cur..<newLen: args[0].aval.add nilVal()
  elif newLen < cur:
    args[0].aval.setLen(newLen)
  args[0]

proc bfAScan(args: seq[Value]): Value =
  ## ASCAN(arr, value/block [, start [, count]]) → 1-based index or 0
  requireN("ASCAN", args, 2)
  if args[0].kind != vkArray:
    return intVal(0)
  let arr = args[0].aval
  let needle = args[1]
  let start = if args.len >= 3: max(1, toInt(args[2])) - 1 else: 0
  let count = if args.len >= 4: toInt(args[3]) else: arr.len
  for i in start..<min(start + count, arr.len):
    # simple equality for string/numeric; codeblock eval deferred to interpreter
    let e = arr[i]
    var eq = false
    if e.kind == vkStr and needle.kind == vkStr:
      eq = e.sval == needle.sval
    elif e.kind == vkInt and needle.kind == vkInt:
      eq = e.ival == needle.ival
    elif e.kind == vkFloat and needle.kind == vkFloat:
      eq = e.fval == needle.fval
    elif e.kind == vkBool and needle.kind == vkBool:
      eq = e.bval == needle.bval
    if eq: return intVal(i + 1)
  intVal(0)

proc bfADel(args: seq[Value]): Value =
  requireN("ADEL", args, 2)
  if args[0].kind != vkArray: return args[0]
  let idx = toInt(args[1]) - 1
  if idx >= 0 and idx < args[0].aval.len:
    args[0].aval.delete(idx)
    args[0].aval.add nilVal()
  args[0]

proc bfAFill(args: seq[Value]): Value =
  requireN("AFILL", args, 2)
  if args[0].kind != vkArray: return args[0]
  let v = args[1]
  let start = if args.len >= 3: max(1, toInt(args[2])) - 1 else: 0
  let count = if args.len >= 4: toInt(args[3]) else: args[0].aval.len
  for i in start..<min(start + count, args[0].aval.len):
    args[0].aval[i] = v
  args[0]

# ---------------------------------------------------------------------------
# Logic / type functions
# ---------------------------------------------------------------------------

proc bfIIf(args: seq[Value]): Value =
  requireN("IIF", args, 3)
  if args[0].isTruthy: args[1] else: args[2]

proc bfValType(args: seq[Value]): Value =
  requireN("VALTYPE", args, 1)
  let c = case args[0].kind
    of vkNil:       "U"
    of vkBool:      "L"
    of vkInt, vkFloat: "N"
    of vkStr:       "C"
    of vkDate:      "D"
    of vkArray:     "A"
    of vkCodeBlock: "B"
  strVal(c)

proc bfType(args: seq[Value]): Value =
  ## TYPE(expr_string) — simplified: just return valtype
  bfValType(args)

proc bfEmpty(args: seq[Value]): Value =
  requireN("EMPTY", args, 1)
  let v = args[0]
  boolVal(case v.kind
    of vkNil:   true
    of vkBool:  not v.bval
    of vkInt:   v.ival == 0
    of vkFloat: v.fval == 0.0
    of vkStr:   v.sval.strip().len == 0
    of vkArray: v.aval.len == 0
    else: false)

proc bfIsAlpha(args: seq[Value]): Value =
  requireN("ISALPHA", args, 1)
  let s = toStr(args[0])
  boolVal(s.len > 0 and s[0].isAlphaAscii)

proc bfIsDigit(args: seq[Value]): Value =
  requireN("ISDIGIT", args, 1)
  let s = toStr(args[0])
  boolVal(s.len > 0 and s[0].isDigit)

proc bfIsLower(args: seq[Value]): Value =
  requireN("ISLOWER", args, 1)
  let s = toStr(args[0])
  boolVal(s.len > 0 and s[0].isLowerAscii)

proc bfIsUpper(args: seq[Value]): Value =
  requireN("ISUPPER", args, 1)
  let s = toStr(args[0])
  boolVal(s.len > 0 and s[0].isUpperAscii)

# ---------------------------------------------------------------------------
# String extras
# ---------------------------------------------------------------------------

proc bfStuff(args: seq[Value]): Value =
  ## STUFF(str, start, nDelete, insert) → inserts string at position
  requireN("STUFF", args, 4)
  let s   = toStr(args[0])
  let pos = max(1, toInt(args[1])) - 1
  let del = toInt(args[2])
  let ins = toStr(args[3])
  let before = if pos > 0: s[0..<min(pos, s.len)] else: ""
  let after  = if pos + del < s.len: s[pos + del .. ^1] else: ""
  strVal(before & ins & after)

proc bfLike(args: seq[Value]): Value =
  ## LIKE(pattern, string) — wildcard: * = any, ? = one char
  requireN("LIKE", args, 2)
  let pat = toStr(args[0]).toUpperAscii()
  let str = toStr(args[1]).toUpperAscii()
  proc match(p, s: string, pi, si: int): bool =
    if pi == p.len: return si == s.len
    if p[pi] == '*':
      for i in si..s.len:
        if match(p, s, pi + 1, i): return true
      return false
    if si == s.len: return false
    if p[pi] == '?' or p[pi] == s[si]:
      return match(p, s, pi + 1, si + 1)
    false
  boolVal(match(pat, str, 0, 0))

proc bfCDow(args: seq[Value]): Value =
  requireN("CDOW", args, 1)
  if args[0].kind != vkDate: return strVal("")
  const days = ["Sunday","Monday","Tuesday","Wednesday","Thursday","Friday","Saturday"]
  let wd = args[0].dval.weekday().ord  ## weekday: Mon=0..Sun=6
  let idx = (wd + 1) mod 7            ## shift so Sun=0
  strVal(days[idx])

proc bfCMonth(args: seq[Value]): Value =
  requireN("CMONTH", args, 1)
  if args[0].kind != vkDate: return strVal("")
  const months = ["","January","February","March","April","May","June",
                  "July","August","September","October","November","December"]
  strVal(months[args[0].dval.month.ord])

proc bfStoD(args: seq[Value]): Value =
  ## STOD("YYYYMMDD") → date
  requireN("STOD", args, 1)
  let s = toStr(args[0])
  var dt = now()
  try: dt = parse(s, "yyyyMMdd")
  except: discard
  Value(kind: vkDate, dval: dt)

proc bfSeconds(args: seq[Value]): Value =
  ## SECONDS() → seconds elapsed since midnight
  let t = now()
  floatVal(float(t.hour * 3600 + t.minute * 60 + t.second))

# ---------------------------------------------------------------------------
# Math extras
# ---------------------------------------------------------------------------

proc bfRandom(args: seq[Value]): Value =
  ## RANDOM(n) → random int 0..n-1; RANDOM() → 0.0..1.0
  if args.len == 0: return floatVal(rand(1.0))
  let n = toInt(args[0])
  intVal(if n > 0: rand(n - 1) else: 0)

proc bfSign(args: seq[Value]): Value =
  requireN("SIGN", args, 1)
  let n = toNum(args[0])
  intVal(if n > 0: 1 elif n < 0: -1 else: 0)

proc bfPi(args: seq[Value]): Value = floatVal(PI)

proc bfSin(args: seq[Value]): Value =
  requireN("SIN", args, 1); floatVal(sin(toNum(args[0])))
proc bfCos(args: seq[Value]): Value =
  requireN("COS", args, 1); floatVal(cos(toNum(args[0])))
proc bfTan(args: seq[Value]): Value =
  requireN("TAN", args, 1); floatVal(tan(toNum(args[0])))
proc bfAtan(args: seq[Value]): Value =
  requireN("ATAN", args, 1); floatVal(arctan(toNum(args[0])))
proc bfLog10(args: seq[Value]): Value =
  requireN("LOG10", args, 1); floatVal(log10(toNum(args[0])))
proc bfCeil(args: seq[Value]): Value =
  requireN("CEILING", args, 1); intVal(int(ceil(toNum(args[0]))))
proc bfFloor(args: seq[Value]): Value =
  requireN("FLOOR", args, 1); intVal(int(floor(toNum(args[0]))))
proc bfPow(args: seq[Value]): Value =
  requireN("POWER", args, 2); floatVal(pow(toNum(args[0]), toNum(args[1])))

# ---------------------------------------------------------------------------
# Array extras
# ---------------------------------------------------------------------------

proc bfACopy(args: seq[Value]): Value =
  ## ACOPY(src, dst [, srcStart [, count [, dstStart]]]) → dst
  requireN("ACOPY", args, 2)
  if args[0].kind != vkArray or args[1].kind != vkArray: return args[1]
  let src      = args[0].aval
  let srcStart = if args.len >= 3: max(1, toInt(args[2])) - 1 else: 0
  let count    = if args.len >= 4: toInt(args[3]) else: src.len
  let dstStart = if args.len >= 5: max(1, toInt(args[4])) - 1 else: 0
  for i in 0..<count:
    let si = srcStart + i
    let di = dstStart + i
    if si < src.len and di < args[1].aval.len:
      args[1].aval[di] = src[si]
  args[1]

proc bfAClone(args: seq[Value]): Value =
  requireN("ACLONE", args, 1)
  if args[0].kind != vkArray: return args[0]
  arrayVal(args[0].aval.mapIt(it))

proc bfATail(args: seq[Value]): Value =
  requireN("ATAIL", args, 1)
  if args[0].kind != vkArray or args[0].aval.len == 0: return nilVal()
  args[0].aval[^1]

proc bfAIns(args: seq[Value]): Value =
  ## AINS(arr, pos) — insert NIL at pos (shifts right, last elem lost)
  requireN("AINS", args, 2)
  if args[0].kind != vkArray: return args[0]
  let pos = max(1, toInt(args[1])) - 1
  let arr = args[0]
  if pos <= arr.aval.len:
    arr.aval.insert(nilVal(), pos)
    if arr.aval.len > 0: discard arr.aval.pop()
  arr

# ---------------------------------------------------------------------------
# File I/O functions
# ---------------------------------------------------------------------------

## File handle table — uses cast(gcsafe) since File objects are not GC'd
type FileTable = object
  handles: seq[tuple[id: int, f: File]]
  nextId: int

var gFT: FileTable

proc ftOpen(path: string, fm: FileMode): int =
  var f: File
  if open(f, path, fm):
    inc gFT.nextId
    gFT.handles.add((gFT.nextId, f))
    return gFT.nextId
  -1

proc ftClose(h: int): bool =
  for i, e in gFT.handles:
    if e.id == h:
      e.f.close()
      gFT.handles.delete(i)
      return true
  false

proc ftGet(h: int): File =
  for e in gFT.handles:
    if e.id == h: return e.f
  nil

proc bfFOpen(args: seq[Value]): Value =
  {.cast(gcsafe).}:
    requireN("FOPEN", args, 1)
    let path = toStr(args[0])
    let mode = if args.len >= 2: toInt(args[1]) else: 0
    let fm = case mode
      of 1: fmWrite
      of 2: fmReadWrite
      else: fmRead
    intVal(ftOpen(path, fm))

proc bfFClose(args: seq[Value]): Value =
  {.cast(gcsafe).}:
    requireN("FCLOSE", args, 1)
    boolVal(ftClose(toInt(args[0])))

proc bfFRead(args: seq[Value]): Value =
  {.cast(gcsafe).}:
    requireN("FREAD", args, 2)
    let f = ftGet(toInt(args[0]))
    if f == nil: return intVal(0)
    let n = toInt(args[1])
    var buf = newString(n)
    let read = f.readBuffer(addr buf[0], n)
    buf.setLen(read)
    strVal(buf)

proc bfFWrite(args: seq[Value]): Value =
  {.cast(gcsafe).}:
    requireN("FWRITE", args, 2)
    let f = ftGet(toInt(args[0]))
    if f == nil: return intVal(0)
    let str = toStr(args[1])
    let n   = if args.len >= 3: min(toInt(args[2]), str.len) else: str.len
    if n == 0: return intVal(0)
    f.write(str[0..<n])
    intVal(n)

proc bfFSeek(args: seq[Value]): Value =
  {.cast(gcsafe).}:
    requireN("FSEEK", args, 2)
    let f = ftGet(toInt(args[0]))
    if f == nil: return intVal(-1)
    let offset = toInt(args[1])
    let origin = if args.len >= 3: toInt(args[2]) else: 0
    let pos = case origin
      of 1: f.getFilePos() + offset
      of 2: f.getFileSize() + offset
      else: int64(offset)
    f.setFilePos(pos)
    intVal(int(f.getFilePos()))

proc bfFReadStr(args: seq[Value]): Value =
  {.cast(gcsafe).}:
    requireN("FREADSTR", args, 2)
    let f = ftGet(toInt(args[0]))
    if f == nil: return strVal("")
    let n = toInt(args[1])
    var buf = newString(n)
    let read = f.readBuffer(addr buf[0], n)
    buf.setLen(read)
    strVal(buf)

proc bfFile(args: seq[Value]): Value =
  requireN("FILE", args, 1)
  boolVal(fileExists(toStr(args[0])))

proc bfErase(args: seq[Value]): Value =
  requireN("FERASE", args, 1)
  try: removeFile(toStr(args[0])); boolVal(true)
  except: boolVal(false)

proc bfRename(args: seq[Value]): Value =
  requireN("FRENAME", args, 2)
  try: moveFile(toStr(args[0]), toStr(args[1])); intVal(0)
  except: intVal(-1)

proc bfGetEnv(args: seq[Value]): Value =
  requireN("GETENV", args, 1)
  strVal(getEnv(toStr(args[0])))

proc bfCurDir(args: seq[Value]): Value =
  strVal(getCurrentDir())

proc bfADir(args: seq[Value]): Value =
  ## ADIR([mask]) → count; fills arrays if provided
  let mask = if args.len > 0: toStr(args[0]) else: "*"
  var count = 0
  for f in walkFiles(mask): inc count
  intVal(count)

proc bfDirectory(args: seq[Value]): Value =
  ## DIRECTORY([mask]) → array of file names
  let mask = if args.len > 0: toStr(args[0]) else: "*"
  var files: seq[Value]
  for f in walkFiles(mask): files.add strVal(f)
  arrayVal(files)

# ---------------------------------------------------------------------------
# New CA-Clipper standard functions
# ---------------------------------------------------------------------------

proc bfTime(args: seq[Value]): Value =
  ## TIME() → "HH:MM:SS"
  strVal(now().format("HH:mm:ss"))

proc bfIsPrinter(args: seq[Value]): Value =
  ## ISPRINTER() → .F. (no printer on Linux TUI)
  boolVal(false)

proc bfMemoRead(args: seq[Value]): Value =
  ## MEMOREAD(file) → string contents of file, "" on error
  requireN("MEMOREAD", args, 1)
  try: strVal(readFile(toStr(args[0])))
  except: strVal("")

proc bfMemoWrit(args: seq[Value]): Value =
  ## MEMOWRIT(file, str) → .T. on success
  requireN("MEMOWRIT", args, 2)
  try: writeFile(toStr(args[0]), toStr(args[1])); boolVal(true)
  except: boolVal(false)

proc bfSoundex(args: seq[Value]): Value =
  ## SOUNDEX(str) → 4-char Soundex code
  requireN("SOUNDEX", args, 1)
  let s = toStr(args[0]).toUpperAscii()
  if s.len == 0: return strVal("")
  const table = "01230120022455012623010202"
  var code = $s[0]
  var prev = if s[0].ord - 'A'.ord >= 0 and s[0].ord - 'A'.ord < 26:
               table[s[0].ord - 'A'.ord] else: '0'
  for ch in s[1..^1]:
    if ch < 'A' or ch > 'Z': continue
    let c = table[ch.ord - 'A'.ord]
    if c != '0' and c != prev:
      code &= c
      if code.len == 4: break
    prev = c
  while code.len < 4: code &= '0'
  strVal(code)

proc bfDescend(args: seq[Value]): Value =
  ## DESCEND(val) → inverted value for descending index sort
  requireN("DESCEND", args, 1)
  let v = args[0]
  case v.kind
  of vkInt:   intVal(-v.ival)
  of vkFloat: floatVal(-v.fval)
  of vkStr:
    ## Invert each character
    var r = newString(v.sval.len)
    for i, c in v.sval: r[i] = char(255 - ord(c))
    strVal(r)
  of vkBool:  boolVal(not v.bval)
  else: v

# ---------------------------------------------------------------------------
# Memo functions
# ---------------------------------------------------------------------------

proc bfMemoLine(args: seq[Value]): Value =
  if args.len < 3: return strVal("")
  let s = args[0].toStr()
  let lineLen = args[1].toInt()
  let lineNum = args[2].toInt()  ## 1-based
  if lineLen <= 0: return strVal("")
  var lines: seq[string]
  var cur = ""
  for word in strutils.splitWhitespace(s):
    if cur.len == 0:
      cur = word
    elif cur.len + 1 + word.len <= lineLen:
      cur &= " " & word
    else:
      lines.add cur
      cur = word
  if cur.len > 0: lines.add cur
  if lineNum < 1 or lineNum > lines.len: return strVal("")
  strVal(lines[lineNum - 1])

proc bfMlCount(args: seq[Value]): Value =
  if args.len < 2: return intVal(0)
  let s = args[0].toStr()
  let lineLen = args[1].toInt()
  if lineLen <= 0: return intVal(0)
  var count = 0
  var cur = ""
  for word in strutils.splitWhitespace(s):
    if cur.len == 0:
      cur = word; if count == 0: inc count
    elif cur.len + 1 + word.len <= lineLen:
      cur &= " " & word
    else:
      inc count; cur = word
  if cur.len == 0 and s.len > 0: inc count
  intVal(count)

proc bfHardCr(args: seq[Value]): Value =
  if args.len == 0: return strVal("")
  strVal(args[0].toStr())  ## Linux: no soft/hard CR distinction

# ---------------------------------------------------------------------------
# Dispatch table
# ---------------------------------------------------------------------------

type BuiltinFn* = proc(args: seq[Value]): Value {.gcsafe.}

proc buildBuiltinTable(): Table[string, BuiltinFn] =
  result = initTable[string, BuiltinFn]()
  # String
  result["SUBSTR"]    = bfSubstr
  result["LEFT"]      = bfLeft
  result["RIGHT"]     = bfRight
  result["TRIM"]      = bfTrim
  result["LTRIM"]     = bfLTrim
  result["RTRIM"]     = bfRTrim
  result["ALLTRIM"]   = bfAllTrim
  result["UPPER"]     = bfUpper
  result["LOWER"]     = bfLower
  result["LEN"]       = bfLen
  result["STR"]       = bfStr
  result["VAL"]       = bfVal
  result["REPLICATE"] = bfReplicate
  result["SPACE"]     = bfSpace
  result["PADL"]      = bfPadL
  result["PADR"]      = bfPadR
  result["PADC"]      = bfPadC
  result["AT"]        = bfAt
  result["RAT"]       = bfRAt
  result["STRTRAN"]   = bfStrTran
  result["CHR"]       = bfChr
  result["ASC"]       = bfAsc
  result["TRANSFORM"] = bfTransform
  # Date
  result["DATE"]  = bfDate
  result["CTOD"]  = bfCToD
  result["DTOC"]  = bfDToC
  result["DTOS"]  = bfDToS
  result["YEAR"]  = bfYear
  result["MONTH"] = bfMonth
  result["DAY"]   = bfDay
  result["DOW"]   = bfDow
  # Numeric
  result["INT"]   = bfInt
  result["ABS"]   = bfAbs
  result["MAX"]   = bfMax
  result["MIN"]   = bfMin
  result["ROUND"] = bfRound
  result["MOD"]   = bfMod
  result["SQRT"]  = bfSqrt
  result["EXP"]   = bfExp
  result["LOG"]   = bfLog
  # Array
  result["ARRAY"] = bfArray
  result["AADD"]  = bfAAdd
  result["ASIZE"] = bfASize
  result["ASCAN"] = bfAScan
  result["ADEL"]  = bfADel
  result["AFILL"] = bfAFill
  # Logic / type
  result["IIF"]     = bfIIf
  result["IF"]      = bfIIf
  result["VALTYPE"] = bfValType
  result["TYPE"]    = bfType
  result["EMPTY"]   = bfEmpty
  result["ISALPHA"] = bfIsAlpha
  result["ISDIGIT"] = bfIsDigit
  result["ISLOWER"] = bfIsLower
  result["ISUPPER"] = bfIsUpper
  # String extras
  result["STUFF"]    = bfStuff
  result["LIKE"]     = bfLike
  result["CDOW"]     = bfCDow
  result["CMONTH"]   = bfCMonth
  result["STOD"]     = bfStoD
  result["SECONDS"]  = bfSeconds
  # Math extras
  result["RANDOM"]   = bfRandom
  result["SIGN"]     = bfSign
  result["PI"]       = bfPi
  result["SIN"]      = bfSin
  result["COS"]      = bfCos
  result["TAN"]      = bfTan
  result["ATAN"]     = bfAtan
  result["LOG10"]    = bfLog10
  result["CEILING"]  = bfCeil
  result["FLOOR"]    = bfFloor
  result["POWER"]    = bfPow
  # Array extras
  result["ACOPY"]    = bfACopy
  result["ACLONE"]   = bfAClone
  result["ATAIL"]    = bfATail
  result["AINS"]     = bfAIns
  # File I/O
  result["FOPEN"]    = bfFOpen
  result["FCLOSE"]   = bfFClose
  result["FREAD"]    = bfFRead
  result["FWRITE"]   = bfFWrite
  result["FSEEK"]    = bfFSeek
  result["FREADSTR"] = bfFReadStr
  result["FILE"]     = bfFile
  result["FERASE"]   = bfErase
  result["FRENAME"]  = bfRename
  result["GETENV"]   = bfGetEnv
  result["CURDIR"]   = bfCurDir
  result["ADIR"]      = bfADir
  result["DIRECTORY"] = bfDirectory
  # New standard functions
  result["TIME"]      = bfTime
  result["ISPRINTER"] = bfIsPrinter
  result["ISCOLOUR"]  = proc(a: seq[Value]): Value = boolVal(true)  ## UK spelling
  result["MEMOREAD"]  = bfMemoRead
  result["MEMOWRIT"]  = bfMemoWrit
  result["SOUNDEX"]   = bfSoundex
  result["DESCEND"]   = bfDescend
  # Memo line functions
  result["MEMOLINE"]  = bfMemoLine
  result["MLCOUNT"]   = bfMlCount
  result["HARDCR"]    = bfHardCr

let BuiltinTable* = buildBuiltinTable()
