## nimbase.nim — NimBase CLI entry point
## Usage:  nimbase [options] [file.prg]
## Without a file, enters the interactive dot-command REPL.

import std/[os, strutils, parseopt, tables]
import parser, interpreter, ast, scope, workarea
import tui/screen
import tui/getsay
import tui/browse
import tui/menu
import tui/repl
import tui/struct
import illwill

# ---------------------------------------------------------------------------
# Wire TUI hooks to the interpreter
# ---------------------------------------------------------------------------

proc buildTuiHooks(): TuiHooks =
  result.say = proc(row, col: int, text, color: string) =
    say(row, col, text, color)
    gCurRow = row
    gCurCol = col + text.len   ## advance cursor past the text
    flushScreen()

  result.get = proc(fields: seq[GetField], env: Environment): bool =
    for f in fields:
      addGet(f.row, f.col, f.varName, f.picture, f.color, $(env.get(f.varName)),
             f.validFn, f.whenFn)
    read(
      getValue = proc(name: string): string = $(env.get(name)),
      setValue = proc(name: string, v: string) = env.set(name, strVal(v))
    )

  result.clear = proc() =
    clearScreen()

  result.box = proc(r1, c1, r2, c2: int, dbl: bool) =
    drawBox(r1, c1, r2, c2, dbl)
    flushScreen()

  result.wait = proc(msg: string): string =
    waitKey(msg)

  result.qout = proc(text: string, newline: bool) =
    printAt(gRows - 3, 0, text)
    flushScreen()

  result.menu = proc(prompts: seq[string], msgs: seq[string]): int =
    menuTo(prompts, msgs)

  result.browse = proc(wa: WorkArea, db: DbEnv, topRow, leftCol, rows, cols: int) =
    discard runBrowse(wa, topRow, leftCol, rows, cols)

  result.achoice = proc(top, left, bottom, right: int, items: seq[string]): int =
    achoice(top, left, bottom, right, items)

  result.scroll = proc(r1,c1,r2,c2,lines: int) =
    scrollRegion(r1, c1, r2, c2, lines)
    flushScreen()

  result.struct = proc(db: DbEnv, tableName: string, modify: bool) =
    let saved = saveScreen()
    runStructEditor(db, tableName, modify)
    restoreScreen(saved)

  var savedScreens = initTable[int, SavedScreen]()
  var nextHandle = 1

  result.savescreen = proc(): int =
    let h = nextHandle
    inc nextHandle
    savedScreens[h] = saveScreen()
    h

  result.restorescreen = proc(handle: int) =
    if handle in savedScreens:
      restoreScreen(savedScreens[handle])
      savedScreens.del(handle)

  result.maxrow = proc(): int = gRows - 1
  result.maxcol = proc(): int = gCols - 1
  result.row    = proc(): int = gCurRow
  result.col    = proc(): int = gCurCol

  result.inkey = proc(wait: bool): int =
    if not wait: return gLastKey  ## return last seen key without blocking
    let k = readKey()
    ord(k)

  result.lastkey = proc(): int = gLastKey

  result.nextkey = proc(): int =
    ## Peek next key without consuming (best-effort: return 0 if nothing ready)
    let k = nimGetKey()
    if k != Key.None:
      ## put it back is impossible; just return it (consumed)
      gLastKey = ord(k)
      return ord(k)
    0

  result.alert = proc(msg: string, buttons: seq[string]): int =
    let saved = saveScreen()
    let r = alertBox(msg, buttons)
    restoreScreen(saved)
    r

  result.setcursor = proc(n: int) =
    if n == 0: hideCursor() else: showCursor()

  result.setpos = proc(r, c: int) =
    setPos(r, c)

  result.deinit = proc() =
    deinitScreen()

  result.reinit = proc() =
    initScreen()
    clearScreen()
    flushScreen()

# ---------------------------------------------------------------------------
# Override GET/SAY/READ in interpreter to go through TUI
# ---------------------------------------------------------------------------

proc patchInterpreter(interp: Interpreter) =
  ## Monkey-patch the exec dispatch for sGet and sRead
  ## by wrapping them via the environment's call-back mechanism.
  ## We achieve this by overriding how exec handles those nodes
  ## inside the interpreter — simpler approach: capture in tui.get hook.
  discard

# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

proc showUsage() =
  echo "NimBase — xBase-inspired language with SQLite storage"
  echo "Usage: nimbase [options] [file.prg]"
  echo ""
  echo "  Without file.prg, enters interactive dot-command REPL."
  echo ""
  echo "Options:"
  echo "  -d, --dir <path>   Set default data directory"
  echo "  -h, --help         Show this help"
  echo "  -v, --version      Show version"

proc main() =
  var prgFile = ""
  var dataDir = "."
  var prgArgs: seq[string]   ## args after prgFile, passed as PARAM()/PCOUNT()

  var p = initOptParser(commandLineParams().join(" "))
  while true:
    p.next()
    case p.kind
    of cmdEnd: break
    of cmdShortOption, cmdLongOption:
      case p.key
      of "h", "help":    showUsage(); quit(0)
      of "v", "version": echo "NimBase 0.1.0"; quit(0)
      of "d", "dir":     dataDir = p.val
    of cmdArgument:
      if prgFile.len == 0:
        prgFile = p.key
      else:
        prgArgs.add p.key

  # Init TUI
  initScreen()

  # Build interpreter
  let hooks = buildTuiHooks()
  let interp = newInterpreter(hooks)
  interp.db.setDefault = dataDir
  interp.cmdArgs = prgArgs

  if prgFile.len == 0:
    # Interactive REPL mode
    try:
      runRepl(interp)
    except:
      deinitScreen()
      echo "REPL error: ", getCurrentExceptionMsg()
      quit(3)
    finally:
      deinitScreen()
    return

  if not fileExists(prgFile):
    deinitScreen()
    echo "Error: file not found: ", prgFile
    quit(1)

  let src = readFile(prgFile)

  # Parse
  let prog = try:
    parse(src)
  except ParseError as e:
    deinitScreen()
    echo "Parse error: ", e.msg
    quit(2)

  # Run
  try:
    interp.run(prog)
  except:
    deinitScreen()
    echo "Runtime error: ", getCurrentExceptionMsg()
    quit(3)
  finally:
    deinitScreen()

when isMainModule:
  main()
