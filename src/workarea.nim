## workarea.nim — NimBase DBF work area simulation
## CA-Clipper supports 10 simultaneous work areas (SELECT 1-10).
## Each maps to a SQLite table.  Cursor = current record position.

import std/[tables, strutils, sequtils, times, os]
import db_connector/db_sqlite
import ast

# ---------------------------------------------------------------------------
# Field descriptor
# ---------------------------------------------------------------------------

type
  FieldType* = enum
    ftChar, ftNumeric, ftDate, ftLogical, ftMemo

  FieldDef* = object
    name*:   string
    ftype*:  FieldType
    length*: int
    dec*:    int    ## decimal places (Numeric only)

# ---------------------------------------------------------------------------
# Work area record
# ---------------------------------------------------------------------------

type
  WorkArea* = ref object
    inUse*:    bool
    alias*:    string          ## ALIAS of open table
    dbPath*:   string          ## path to .db file
    db*:       DbConn          ## SQLite connection
    tableName*:string          ## SQLite table name
    fields*:   seq[FieldDef]
    rowids*:   seq[int64]      ## ordered list of rowids (current index order)
    cursor*:   int             ## 0-based index into rowids; -1 = BOF
    found*:    bool
    atEof*:    bool
    atBof*:    bool
    setDeleted*: bool          ## when true, filter _deleted=0
    indexCol*:   string        ## current active index column (empty = natural order)

# ---------------------------------------------------------------------------
# NimBase database environment (10 work areas + settings)
# ---------------------------------------------------------------------------

type
  DbEnv* = ref object
    areas*:       array[1..10, WorkArea]
    current*:     int           ## current area (1-10)
    setExact*:    bool
    setDeleted*:  bool          ## global SET DELETED
    setDefault*:  string        ## default directory
    setPath*:     string        ## search path

proc newDbEnv*(): DbEnv =
  result = DbEnv(current: 1, setDeleted: false, setDefault: ".", setPath: "")
  for i in 1..10:
    result.areas[i] = WorkArea(inUse: false, cursor: -1)

proc wa*(env: DbEnv): WorkArea =
  env.areas[env.current]

proc waByAlias*(env: DbEnv, alias: string): WorkArea =
  for i in 1..10:
    if env.areas[i].inUse and
       env.areas[i].alias.toUpperAscii() == alias.toUpperAscii():
      return env.areas[i]
  nil

# ---------------------------------------------------------------------------
# SQLite table management
# ---------------------------------------------------------------------------

proc fieldTypeSql*(f: FieldDef): string =
  case f.ftype
  of ftChar:    "TEXT"
  of ftNumeric: (if f.dec > 0: "REAL" else: "INTEGER")
  of ftDate:    "TEXT"    ## stored as YYYYMMDD
  of ftLogical: "INTEGER" ## 0/1
  of ftMemo:    "TEXT"

proc createTable*(db: DbConn, tableName: string, fields: seq[FieldDef]) =
  var cols = @["_rownum INTEGER PRIMARY KEY AUTOINCREMENT",
               "_deleted INTEGER DEFAULT 0"]
  for f in fields:
    let default = case f.ftype
      of ftChar:    "DEFAULT ''"
      of ftNumeric: "DEFAULT 0"
      of ftDate:    "DEFAULT ''"
      of ftLogical: "DEFAULT 0"
      of ftMemo:    "DEFAULT ''"
    cols.add(f.name & " " & f.fieldTypeSql & " " & default)
  db.exec(sql("CREATE TABLE IF NOT EXISTS " & tableName &
              " (" & cols.join(", ") & ")"))

proc readFields*(db: DbConn, tableName: string): seq[FieldDef] =
  ## Reconstruct field list from SQLite column info
  result = @[]
  for row in db.fastRows(sql("PRAGMA table_info(" & tableName & ")")):
    let colName = row[1]
    if colName in ["_rownum", "_deleted"]: continue
    let typeName = row[2].toUpperAscii()
    let ftype = if "TEXT" in typeName:    ftChar
                elif "REAL" in typeName:  ftNumeric
                elif "INT" in typeName:   ftNumeric
                else:                     ftChar
    result.add FieldDef(name: colName.toUpperAscii(), ftype: ftype)

proc buildRowids*(wa: WorkArea) =
  ## Refresh rowids list from DB (honouring SET DELETED)
  wa.rowids = @[]
  let where = if wa.setDeleted: " WHERE _deleted=0" else: ""
  for row in wa.db.fastRows(sql("SELECT _rownum FROM " &
                                wa.tableName & where & " ORDER BY _rownum")):
    wa.rowids.add parseInt(row[0]).int64
  wa.cursor = if wa.rowids.len > 0: 0 else: -1
  wa.atEof  = wa.rowids.len == 0
  wa.atBof  = false

# ---------------------------------------------------------------------------
# Cursor helpers
# ---------------------------------------------------------------------------

proc currentRowid*(wa: WorkArea): int64 =
  if wa.cursor >= 0 and wa.cursor < wa.rowids.len:
    wa.rowids[wa.cursor]
  else:
    -1

proc updateEofBof*(wa: WorkArea) =
  wa.atEof = wa.cursor >= wa.rowids.len
  wa.atBof = wa.cursor < 0

proc recno*(wa: WorkArea): int =
  if wa.cursor >= 0: wa.cursor + 1 else: 0

proc reccount*(wa: WorkArea): int =
  wa.rowids.len

proc eof*(wa: WorkArea): bool = wa.atEof
proc bof*(wa: WorkArea): bool = wa.atBof

proc goTop*(wa: WorkArea) =
  wa.cursor = if wa.rowids.len > 0: 0 else: -1
  wa.updateEofBof()

proc goBottom*(wa: WorkArea) =
  wa.cursor = wa.rowids.len - 1
  wa.updateEofBof()

proc goRecord*(wa: WorkArea, n: int) =
  ## GO n (1-based record number)
  wa.cursor = n - 1
  wa.updateEofBof()

proc skip*(wa: WorkArea, n: int = 1) =
  if wa.rowids.len == 0:
    wa.atEof = true; wa.atBof = true; return
  wa.cursor += n
  if wa.cursor >= wa.rowids.len:
    wa.cursor = wa.rowids.len  ## past end
  elif wa.cursor < 0:
    wa.cursor = -1             ## before start
  wa.updateEofBof()

# ---------------------------------------------------------------------------
# Field read / write
# ---------------------------------------------------------------------------

proc getField*(wa: WorkArea, name: string): Value =
  let rid = wa.currentRowid()
  if rid < 0: return nilVal()
  let row = wa.db.getRow(
    sql("SELECT " & name & " FROM " & wa.tableName & " WHERE _rownum=?"),
    $rid)
  if row.len == 0: return nilVal()
  let fd = wa.fields.filterIt(it.name.toUpperAscii == name.toUpperAscii)
  if fd.len == 0: return strVal(row[0])
  case fd[0].ftype
  of ftChar:    strVal(row[0])
  of ftNumeric:
    if fd[0].dec > 0: floatVal(parseFloat(row[0]))
    else: intVal(parseInt(row[0]))
  of ftDate:
    Value(kind: vkDate, dval: now())  ## simplified; full parse TODO
  of ftLogical: boolVal(row[0] == "1")
  of ftMemo:    strVal(row[0])

proc setField*(wa: WorkArea, name: string, val: Value) =
  let rid = wa.currentRowid()
  if rid < 0: return
  let sv = case val.kind
    of vkNil:   ""
    of vkBool:  (if val.bval: "1" else: "0")
    of vkInt:   $val.ival
    of vkFloat: $val.fval
    of vkStr:   val.sval
    of vkDate:  val.dval.format("yyyyMMdd")
    of vkArray, vkCodeBlock: ""
  wa.db.exec(sql("UPDATE " & wa.tableName & " SET " & name & "=? WHERE _rownum=?"),
             sv, $rid)

# ---------------------------------------------------------------------------
# USE — open or create a SQLite-backed table
# ---------------------------------------------------------------------------

proc dbfToSqlite*(filePath: string): string =
  ## "customers" | "customers.dbf" | "customers.sqlite" → "customers.sqlite"
  var p = filePath
  let lower = p.toLowerAscii()
  if lower.endsWith(".dbf"):    p = p[0..^5]
  elif lower.endsWith(".sqlite"): return p
  elif lower.endsWith(".db"):   p = p[0..^4]
  p & ".sqlite"

proc openWorkArea*(wa: WorkArea, filePath: string, alias: string,
                   exclusive: bool, setDeleted: bool) =
  ## Map a Clipper USE command to a SQLite database.
  ## filePath = "customers" | "customers.dbf" → "customers.sqlite"
  ## Table name inside the DB = base name of file (uppercase).
  ## File paths are lowercased (Linux FS case-sensitive; Clipper was DOS/case-insensitive)
  let path = dbfToSqlite(filePath.toLowerAscii())
  ## Derive table name from bare stem (no extension, no dir)
  let stem = filePath.splitPath.tail
  let tableName = (if stem.toLowerAscii().endsWith(".dbf") or
                      stem.toLowerAscii().endsWith(".db") or
                      stem.toLowerAscii().endsWith(".sqlite"):
                     stem[0..<stem.rfind('.')]
                   else: stem).toUpperAscii()
  wa.alias     = if alias.len > 0: alias else: tableName
  wa.dbPath    = path
  wa.tableName = tableName
  wa.db        = open(path, "", "", "")
  wa.fields    = readFields(wa.db, wa.tableName)
  wa.setDeleted = setDeleted
  wa.inUse     = true
  wa.found     = false
  wa.buildRowids()

proc closeWorkArea*(wa: WorkArea) =
  if wa.inUse and wa.db != nil:
    wa.db.close()
  wa.inUse  = false
  wa.alias  = ""
  wa.rowids = @[]
  wa.cursor = -1

# ---------------------------------------------------------------------------
# APPEND BLANK
# ---------------------------------------------------------------------------

proc appendBlank*(wa: WorkArea) =
  let rid = wa.db.insertID(sql("INSERT INTO " & wa.tableName & " DEFAULT VALUES"))
  wa.rowids.add rid
  wa.cursor = wa.rowids.len - 1
  wa.updateEofBof()

# ---------------------------------------------------------------------------
# DELETE / RECALL / PACK / ZAP
# ---------------------------------------------------------------------------

proc deleteRecord*(wa: WorkArea) =
  let rid = wa.currentRowid()
  if rid >= 0:
    wa.db.exec(sql("UPDATE " & wa.tableName & " SET _deleted=1 WHERE _rownum=?"), $rid)

proc recallRecord*(wa: WorkArea) =
  let rid = wa.currentRowid()
  if rid >= 0:
    wa.db.exec(sql("UPDATE " & wa.tableName & " SET _deleted=0 WHERE _rownum=?"), $rid)

proc isDeleted*(wa: WorkArea): bool =
  let rid = wa.currentRowid()
  if rid < 0: return false
  let row = wa.db.getRow(
    sql("SELECT _deleted FROM " & wa.tableName & " WHERE _rownum=?"), $rid)
  row.len > 0 and row[0] == "1"

proc pack*(wa: WorkArea) =
  wa.db.exec(sql("DELETE FROM " & wa.tableName & " WHERE _deleted=1"))
  wa.buildRowids()

proc zap*(wa: WorkArea) =
  wa.db.exec(sql("DELETE FROM " & wa.tableName))
  wa.buildRowids()

# ---------------------------------------------------------------------------
# SEEK — search by index (simplified: linear scan on first field)
# ---------------------------------------------------------------------------

proc seek*(wa: WorkArea, val: Value, soft: bool = false): bool =
  let sv = case val.kind
    of vkStr:   val.sval
    of vkInt:   $val.ival
    of vkFloat: $val.fval
    else: ""
  if wa.fields.len == 0: wa.found = false; return false
  ## Use active index column if set, else first field
  let col = if wa.indexCol.len > 0: wa.indexCol else: wa.fields[0].name
  let delFilter = if wa.setDeleted: " AND _deleted=0" else: ""
  let orderBy   = if wa.indexCol.len > 0: col else: "_rownum"
  let row = wa.db.getRow(
    sql("SELECT _rownum FROM " & wa.tableName &
        " WHERE " & col & "=?" & delFilter &
        " ORDER BY " & orderBy & " LIMIT 1"), sv)
  if row.len > 0 and row[0] != "":
    let rid = parseInt(row[0]).int64
    let idx = wa.rowids.find(rid)
    if idx >= 0:
      wa.cursor = idx
      wa.found = true
      wa.updateEofBof()
      return true
  wa.found = false
  if not soft: wa.atEof = true
  false

# ---------------------------------------------------------------------------
# LOCATE — linear scan with condition (evaluated by caller)
# ---------------------------------------------------------------------------

proc locateStart*(wa: WorkArea) =
  ## Position to start for LOCATE (go to first record)
  wa.goTop()

proc locateNext*(wa: WorkArea): bool =
  ## Move to next record for LOCATE scan; returns false at EOF
  if wa.atEof: return false
  wa.skip(1)
  not wa.atEof

# ---------------------------------------------------------------------------
# INDEX ON — create SQLite index and re-sort rowids
# ---------------------------------------------------------------------------

proc indexOn*(wa: WorkArea, colExpr: string, indexFile: string, unique: bool) =
  ## Simplified: colExpr must be a bare field name.
  let idxName = "idx_" & wa.tableName & "_" & colExpr.replace(",","_")
  let u = if unique: "UNIQUE " else: ""
  wa.db.exec(sql("CREATE " & u & "INDEX IF NOT EXISTS " & idxName &
                 " ON " & wa.tableName & "(" & colExpr & ")"))
  wa.indexCol = colExpr
  # Re-sort rowids by the indexed column
  wa.rowids = @[]
  let where = if wa.setDeleted: " WHERE _deleted=0" else: ""
  for row in wa.db.fastRows(sql("SELECT _rownum FROM " & wa.tableName &
                                where & " ORDER BY " & colExpr)):
    wa.rowids.add parseInt(row[0]).int64
  wa.cursor = if wa.rowids.len > 0: 0 else: -1
  wa.updateEofBof()

# ---------------------------------------------------------------------------
# COUNT / SUM helpers
# ---------------------------------------------------------------------------

proc countRecords*(wa: WorkArea, where: string = ""): int =
  let w = if where.len > 0: " WHERE " & where else: ""
  let row = wa.db.getRow(sql("SELECT COUNT(*) FROM " & wa.tableName & w))
  if row.len > 0: parseInt(row[0]) else: 0

proc sumField*(wa: WorkArea, col: string, where: string = ""): float =
  let w = if where.len > 0: " WHERE " & where else: ""
  let row = wa.db.getRow(sql("SELECT COALESCE(SUM(" & col & "),0) FROM " &
                              wa.tableName & w))
  if row.len > 0: parseFloat(row[0]) else: 0.0

# ---------------------------------------------------------------------------
# COPY TO / APPEND FROM (simplified)
# ---------------------------------------------------------------------------

proc copyTo*(wa: WorkArea, destPath: string, fields: seq[string]) =
  let path = dbfToSqlite(destPath)
  let dest = open(path, "", "", "")
  defer: dest.close()
  let cols = if fields.len > 0: fields else: wa.fields.mapIt(it.name)
  dest.exec(sql("CREATE TABLE IF NOT EXISTS " & wa.tableName &
                " AS SELECT " & cols.join(", ") & " FROM " &
                wa.tableName & " WHERE 1=0"))
  for rid in wa.rowids:
    let row = wa.db.getRow(
      sql("SELECT " & cols.join(", ") & " FROM " & wa.tableName &
          " WHERE _rownum=?"), $rid)
    dest.exec(sql("INSERT INTO " & wa.tableName &
                  " (" & cols.join(", ") & ") VALUES (" &
                  cols.mapIt("?").join(", ") & ")"), row)

proc copyStructure*(wa: WorkArea, destPath: string) =
  ## Create a new empty SQLite db with the same schema as wa (no data).
  let path = dbfToSqlite(destPath)
  let dest = open(path, "", "", "")
  defer: dest.close()
  createTable(dest, wa.tableName, wa.fields)

proc appendFrom*(wa: WorkArea, srcPath: string, forExpr: string = "") =
  ## Append all records from srcPath table into wa.
  ## forExpr is evaluated as raw SQL WHERE clause if provided.
  let path = dbfToSqlite(srcPath)
  if not fileExists(path): return
  let src = open(path, "", "", "")
  defer: src.close()
  let srcFields = readFields(src, wa.tableName)
  ## Only copy columns that exist in both tables
  let destNames = wa.fields.mapIt(it.name.toUpperAscii())
  let common = srcFields.filterIt(it.name.toUpperAscii() in destNames)
  if common.len == 0: return
  let cols = common.mapIt(it.name)
  let where = if forExpr.len > 0: " WHERE " & forExpr else: ""
  for row in src.fastRows(sql("SELECT " & cols.join(", ") &
                               " FROM " & wa.tableName & where)):
    wa.db.exec(sql("INSERT INTO " & wa.tableName &
                   " (" & cols.join(", ") & ") VALUES (" &
                   cols.mapIt("?").join(", ") & ")"), row)
  wa.buildRowids()
  wa.goTop()

proc reindex*(wa: WorkArea) =
  ## Rebuild rowids from current table order (respects setDeleted filter).
  wa.buildRowids()
  wa.goTop()
