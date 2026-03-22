## tools/mkdemo.nim — create examples/customers.sqlite
import db_connector/db_sqlite
import std/os

let path = paramStr(1)
let head = path.splitPath.head
if head.len > 0: createDir(head)
let db = open(path, "", "", "")

db.exec(sql"""
  CREATE TABLE IF NOT EXISTS CUSTOMERS (
    _rownum   INTEGER PRIMARY KEY AUTOINCREMENT,
    _deleted  INTEGER DEFAULT 0,
    LASTNAME  TEXT DEFAULT '',
    FIRSTNAME TEXT DEFAULT '',
    CITY      TEXT DEFAULT '',
    PHONE     TEXT DEFAULT ''
  )
""")

let rows = [
  ("Anderson",  "James",    "New York",     "(212) 555-0101"),
  ("Baker",     "Susan",    "Chicago",      "(312) 555-0202"),
  ("Clark",     "Michael",  "Los Angeles",  "(213) 555-0303"),
  ("Davis",     "Linda",    "Houston",      "(713) 555-0404"),
  ("Evans",     "Robert",   "Phoenix",      "(602) 555-0505"),
  ("Fisher",    "Patricia", "Philadelphia", "(215) 555-0606"),
  ("Garcia",    "William",  "San Antonio",  "(210) 555-0707"),
  ("Harris",    "Barbara",  "San Diego",    "(619) 555-0808"),
  ("Irving",    "Richard",  "Dallas",       "(214) 555-0909"),
  ("Johnson",   "Mary",     "San Jose",     "(408) 555-1010"),
]

for (last, first, city, phone) in rows:
  db.exec(sql"""INSERT INTO CUSTOMERS (LASTNAME,FIRSTNAME,CITY,PHONE)
                VALUES (?,?,?,?)""", last, first, city, phone)

db.close()
echo "Created: ", path, "  (", rows.len, " rows)"
