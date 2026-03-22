![NimBase logo](assets/joaquin.png)


# NimBase

A terminal database programming environment.
Write procedures, open tables, fill forms.
xBase syntax. SQLite storage. GNU+Linux.

---

## Why NimBase

The xBase family — dBase, Clipper, FoxPro — gave hobbyists and small businesses
a remarkably productive way to build data-driven applications. A `.prg` file,
a few `USE` / `APPEND` / `REPLACE` commands, some `@ SAY GET` forms, and you
had a working program.

That world mostly disappeared. NimBase brings it back on a modern Linux terminal,
with SQLite as storage so your data is a single portable file per table.

---

## Features

- **xBase syntax** — procedures, functions, codeblocks, macro expansion (`&var`)
- **Full-screen TUI** — `@ SAY/GET/READ` forms, boxes, PROMPT menus, TBROWSE browser
- **SQLite storage** — one `.sqlite` file per table, no .dbf dependency
- **Memo fields** — type M opens `$VISUAL`/`$EDITOR` for long text
- **Structure editor** — interactive `CREATE` / `MODIFY STRUCTURE`
- **100+ built-ins** — strings, dates, arrays, math, file I/O, DB navigation
- **Interactive REPL** — dot-command prompt for ad-hoc queries and exploration
- **Export** — `COPY TO ... DELIMITED` (CSV) and `COPY TO ... SDF` (fixed-width)
- **Date arithmetic** — `DATE() + 30`, `d1 - d2` returns days as integer
- **GET VALID/WHEN** — field validation and conditional display in forms
- **DO filename** — call external `.prg` files at runtime

---

## Build

```sh
# Install dependencies
nimble install illwill db_connector

# Compile
nim c -o:nimbase src/nimbase.nim

# Or with make
make
```

Requires Nim ≥ 2.0.

---

## Usage

```
nimbase [options] [file.prg [arg1 arg2 ...]]

  -d, --dir <path>   Set default data directory (where .sqlite files live)
  -h, --help         Show help
  -v, --version      Show version

Without file.prg, starts the interactive dot-command REPL.
```

---

![NimBase guide](assets/guide.png)

## A taste of the language

```xbase
* List all customers from the terminal
PROCEDURE Main
  USE customers
  GO TOP
  DO WHILE .NOT. EOF()
    ? ALLTRIM(lastname) + ", " + ALLTRIM(firstname)
    SKIP
  ENDDO
  CLOSE DATABASES
RETURN
```

```xbase
* Full-screen form with picture mask and validation
PROCEDURE AddCustomer
  APPEND BLANK
  LOCAL cName := SPACE(30), nAge := 0

  @ 5, 10 SAY "Name : " GET cName PICTURE "!XXXXXXXXXXXXXXXXXXXXXXXXXXXXX" ;
                                  VALID !EMPTY(ALLTRIM(cName))
  @ 6, 10 SAY "Age  : " GET nAge  PICTURE "999"
  READ

  IF UPDATED()
    REPLACE name WITH ALLTRIM(cName), age WITH nAge
  ELSE
    DELETE ; PACK
  ENDIF
RETURN
```

```xbase
* Macro expansion, codeblocks, DEFAULT parameters
FUNCTION CountOver(cField, nMin)
  DEFAULT nMin TO 0
  LOCAL nCount := 0
  DBEVAL({|| IIF(&cField > nMin, nCount := nCount + 1, NIL)})
  RETURN nCount
```

---

## Built-in functions

| Category  | Selected functions |
|-----------|--------------------|
| String    | SUBSTR LEFT RIGHT TRIM ALLTRIM UPPER LOWER PADL PADR AT STRTRAN TRANSFORM SOUNDEX |
| Numeric   | INT ABS MAX MIN ROUND MOD SQRT LOG SIN COS PI RANDOM CEILING FLOOR |
| Date      | DATE CTOD DTOC DTOS YEAR MONTH DAY DOW TIME  *(+ arithmetic)* |
| Array     | ARRAY AADD ASIZE ASCAN ASORT AEVAL ACOPY ACLONE ATAIL |
| Database  | EOF BOF RECNO FOUND DELETED FCOUNT FIELDNAME DBSTRUCT DBEVAL DBSKIP |
| TUI       | SAY GET READ TBROWSE ALERT MEMOEDIT ACHOICE SAVESCREEN INKEY SETPOS |
| File      | FOPEN FREAD FWRITE MEMOREAD MEMOWRIT FILE FERASE DIRECTORY GETENV |
| Memo      | MEMOLINE MLCOUNT HARDCR |

Full reference: [docs/manual.txt](docs/manual.txt)

---

## Database

One SQLite file per table, stored in the data directory (`-d` flag or `SET DEFAULT TO`).

```
data/
  customers.sqlite
  orders.sqlite
  products.sqlite
```

Field types: `C` character · `N` numeric · `D` date · `L` logical · `M` memo

```xbase
* Create a table interactively
CREATE customers

* Or programmatically
LOCAL s := {{"LASTNAME","C",20,0}, {"FIRSTNAME","C",20,0}, {"EMAIL","C",40,0}}
DBCREATE("customers", s)
```

---

## TBROWSE

```xbase
USE customers
GO TOP
TBROWSE AT 2, 0 SIZE 20, 79 OF customers
```

```
Keys:  ↑↓     move row          PgUp/PgDn  page
       ←→     scroll columns    F2         edit record (memo: opens $EDITOR)
       Enter  select            Esc        exit
```

---

## Project layout

```
src/
  nimbase.nim       entry point, TUI wiring
  interpreter.nim   AST executor
  parser.nim        recursive-descent parser
  lexer.nim         tokenizer
  ast.nim           node types and value types
  scope.nim         LOCAL / PRIVATE / PUBLIC environments
  builtins.nim      built-in function library (~100 functions)
  workarea.nim      SQLite work area and record navigation
  tui/
    screen.nim      terminal abstraction (illwill)
    getsay.nim      @ SAY / @ GET / READ
    browse.nim      TBROWSE widget
    menu.nim        PROMPT / MENU TO / ACHOICE
    struct.nim      CREATE / MODIFY STRUCTURE editor
    repl.nim        interactive REPL
examples/
  demo.prg          customer manager demo
  customers.sqlite  sample data
docs/
  manual.txt        full reference manual
```

---

## License

GNU Lesser General Public License v2.1 — see [LGPL-2.1](https://www.gnu.org/licenses/old-licenses/lgpl-2.1.html).
