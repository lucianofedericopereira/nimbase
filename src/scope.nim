## scope.nim — NimBase variable scoping
## Implements CA-Clipper's LOCAL / PRIVATE / PUBLIC / STATIC semantics.
##
## Clipper rules:
##  LOCAL   — frame-local, invisible to callee routines
##  PRIVATE — frame-local BUT visible to all callees (overrides PUBLIC of same name)
##  PUBLIC  — global, survives across calls, visible everywhere
##  STATIC  — per-routine persistent (initialised once, kept between calls)
##  MEMVAR  — same as PRIVATE (historical alias)

import std/[tables, strutils]
import ast

# ---------------------------------------------------------------------------
# Call frame — holds one procedure/function invocation's locals + privates
# ---------------------------------------------------------------------------

type
  Frame* = ref object
    locals*:   Table[string, Value]   ## LOCAL vars (hidden from callees)
    privates*: Table[string, Value]   ## PRIVATE vars (visible to callees)
    statics*:  Table[string, Value]   ## STATIC vars  (persist between calls)
    name*:     string                 ## routine name (for stack traces)
    parent*:   Frame                  ## enclosing frame (nil at top level)

  Environment* = ref object
    globals*:  Table[string, Value]   ## PUBLIC vars
    staticStore*: Table[string, Table[string, Value]]  ## per-routine statics
    frames*:   seq[Frame]             ## call stack (frames[^1] = current)

# ---------------------------------------------------------------------------
# Environment construction
# ---------------------------------------------------------------------------

proc newEnv*(): Environment =
  result = Environment()
  result.globals = initTable[string, Value]()
  result.staticStore = initTable[string, Table[string, Value]]()
  result.frames = @[]
  # Push a top-level frame for bare code
  result.frames.add Frame(name: "<main>")

proc currentFrame*(e: Environment): Frame =
  e.frames[^1]

proc pushFrame*(e: Environment, name: string) =
  let f = Frame(name: name, parent: if e.frames.len > 0: e.frames[^1] else: nil)
  # Ensure statics table exists for this routine
  if name notin e.staticStore:
    e.staticStore[name] = initTable[string, Value]()
  e.frames.add f

proc popFrame*(e: Environment) =
  if e.frames.len > 0:
    discard e.frames.pop()

# ---------------------------------------------------------------------------
# Variable lookup
# ---------------------------------------------------------------------------

proc get*(e: Environment, name: string): Value =
  ## Lookup order:
  ##   1. current frame LOCALS
  ##   2. current frame PRIVATES
  ##   3. walk up frames checking PRIVATES (PRIVATE is visible to callees)
  ##   4. PUBLIC globals
  ##   5. NIL (Clipper returns NIL for undefined vars)
  let cf = e.currentFrame()

  if name in cf.locals:
    return cf.locals[name]

  if name in cf.privates:
    return cf.privates[name]

  # Walk up call stack for privates
  var f = cf.parent
  while f != nil:
    if name in f.privates:
      return f.privates[name]
    f = f.parent

  if name in e.globals:
    return e.globals[name]

  nilVal()

proc getStatic*(e: Environment, routineName, varName: string): Value =
  if routineName in e.staticStore:
    let t = e.staticStore[routineName]
    if varName in t: return t[varName]
  nilVal()

# ---------------------------------------------------------------------------
# Variable declaration
# ---------------------------------------------------------------------------

proc declareLocal*(e: Environment, name: string, val: Value = nil) =
  let v = if val == nil: nilVal() else: val
  e.currentFrame().locals[name] = v

proc declarePrivate*(e: Environment, name: string, val: Value = nil) =
  let v = if val == nil: nilVal() else: val
  e.currentFrame().privates[name] = v

proc declarePublic*(e: Environment, name: string, val: Value = nil) =
  if name notin e.globals:
    let v = if val == nil: nilVal() else: val
    e.globals[name] = v

proc declareStatic*(e: Environment, routineName, varName: string, val: Value = nil) =
  if varName notin e.staticStore[routineName]:
    let v = if val == nil: nilVal() else: val
    e.staticStore[routineName][varName] = v

# ---------------------------------------------------------------------------
# Variable assignment
# ---------------------------------------------------------------------------

proc set*(e: Environment, name: string, val: Value) =
  ## Assign to the nearest scope that already has the variable.
  ## If not found anywhere, create as PRIVATE in current frame (Clipper default).
  let cf = e.currentFrame()

  if name in cf.locals:
    cf.locals[name] = val
    return

  if name in cf.privates:
    cf.privates[name] = val
    return

  var f = cf.parent
  while f != nil:
    if name in f.privates:
      f.privates[name] = val
      return
    f = f.parent

  if name in e.globals:
    e.globals[name] = val
    return

  # Not declared — create as PRIVATE in current frame (Clipper auto-creates)
  cf.privates[name] = val

proc setStatic*(e: Environment, routineName, varName: string, val: Value) =
  e.staticStore[routineName][varName] = val

# ---------------------------------------------------------------------------
# Array element assignment  e.g.  arr[2] := "hello"
# ---------------------------------------------------------------------------

proc setArrayElem*(arr: Value, idx: int, val: Value) =
  ## 1-based indexing (Clipper arrays are 1-based)
  if arr.kind != vkArray:
    raise newException(ValueError, "not an array")
  let i = idx - 1
  if i < 0 or i >= arr.aval.len:
    raise newException(ValueError, "array index out of bounds: " & $idx)
  arr.aval[i] = val

# ---------------------------------------------------------------------------
# Stack trace helper
# ---------------------------------------------------------------------------

proc clearMemory*(e: Environment) =
  ## CLEAR MEMORY — release all PRIVATE/LOCAL vars in all frames; keep PUBLIC
  for f in e.frames:
    f.privates.clear()
    f.locals.clear()
  ## Also clear globals (PUBLIC)
  e.globals.clear()

proc releaseVars*(e: Environment, names: seq[string]) =
  ## RELEASE var1, var2 — remove specific variables from current scope
  let cf = e.currentFrame()
  for name in names:
    let u = name.toUpperAscii()
    cf.locals.del(u)
    cf.privates.del(u)
    e.globals.del(u)

proc releaseAll*(e: Environment, likePattern: string, exceptPattern: string) =
  ## RELEASE ALL [LIKE pat] [EXCEPT pat] — release matching variables
  proc matchPat(s, pat: string): bool =
    if pat.len == 0: return true
    var si = 0; var pi = 0
    while pi < pat.len:
      if pat[pi] == '*':
        while pi < pat.len and pat[pi] == '*': inc pi
        if pi == pat.len: return true
        while si < s.len:
          if matchPat(s[si..^1], pat[pi..^1]): return true
          inc si
        return false
      elif pat[pi] == '?' or (si < s.len and s[si].toUpperAscii() == pat[pi].toUpperAscii()):
        inc si; inc pi
      else: return false
    si == s.len
  let cf = e.currentFrame()
  var toDelete: seq[string]
  for name in cf.privates.keys:
    let matches = likePattern.len == 0 or matchPat(name, likePattern)
    let excluded = exceptPattern.len > 0 and matchPat(name, exceptPattern)
    if matches and not excluded: toDelete.add name
  for name in toDelete: cf.privates.del(name)
  toDelete = @[]
  for name in cf.locals.keys:
    let matches = likePattern.len == 0 or matchPat(name, likePattern)
    let excluded = exceptPattern.len > 0 and matchPat(name, exceptPattern)
    if matches and not excluded: toDelete.add name
  for name in toDelete: cf.locals.del(name)

proc stackTrace*(e: Environment): string =
  var lines: seq[string]
  for i in countdown(e.frames.len - 1, 0):
    lines.add "  in " & e.frames[i].name
  lines.join("\n")
