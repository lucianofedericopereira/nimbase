* demo.prg — NimBase demonstration

PROCEDURE Main

  USE customers

  DO MainMenu

  CLOSE DATABASES
  CLEAR
  @ 12, 30 SAY "Goodbye from NimBase"
  WAIT ""

RETURN

** ----------------------------------------------------------
** Main menu
** ----------------------------------------------------------
PROCEDURE MainMenu

  LOCAL nChoice
  DO WHILE .T.
    CLEAR
    @ 0, 0 TO 24, 79 DOUBLE
    @ 0, 30 SAY "=== Customer Manager ==="

    PROMPT "Browse"  MESSAGE "Browse all customers"
    PROMPT "Add"     MESSAGE "Add a new customer"
    PROMPT "Delete"  MESSAGE "Delete current record"
    PROMPT "Quit"    MESSAGE "Exit the program"
    MENU TO nChoice

    DO CASE
      CASE nChoice == 1
        DO BrowseCustomers
      CASE nChoice == 2
        DO AddCustomer
      CASE nChoice == 3
        DO DeleteCustomer
      CASE nChoice == 4 .OR. nChoice == 0
        EXIT
    ENDCASE
  ENDDO

RETURN

** ----------------------------------------------------------
** Browse all customers in a TBROWSE
** ----------------------------------------------------------
PROCEDURE BrowseCustomers
  CLEAR
  @ 0, 0 TO 22, 79 DOUBLE
  @ 0, 28 SAY "=== Customer Browser ==="
  GO TOP
  TBROWSE AT 2, 0 SIZE 20, 79 OF customers
RETURN

** ----------------------------------------------------------
** Add a new customer
** ----------------------------------------------------------
PROCEDURE AddCustomer

  LOCAL cLast, cFirst, cCity, cPhone

  CLEAR
  @ 0, 0 TO 24, 79 DOUBLE
  @ 0, 28 SAY "=== Add New Customer ==="

  cLast  := SPACE(20)
  cFirst := SPACE(20)
  cCity  := SPACE(20)
  cPhone := SPACE(15)

  @ 5, 10 SAY "Last Name : " GET cLast  PICTURE "!XXXXXXXXXXXXXXXXXXX"
  @ 6, 10 SAY "First Name: " GET cFirst PICTURE "!XXXXXXXXXXXXXXXXXXX"
  @ 7, 10 SAY "City      : " GET cCity  PICTURE "XXXXXXXXXXXXXXXXXXXX"
  @ 8, 10 SAY "Phone     : " GET cPhone PICTURE "(999) 999-9999 "

  READ

  IF !EMPTY(ALLTRIM(cLast))
    APPEND BLANK
    REPLACE lastname  WITH ALLTRIM(cLast),  ;
            firstname WITH ALLTRIM(cFirst), ;
            city      WITH ALLTRIM(cCity),  ;
            phone     WITH ALLTRIM(cPhone)
    @ 22, 10 SAY "Record added. Press any key..."
  ELSE
    @ 22, 10 SAY "Cancelled. Press any key..."
  ENDIF

  WAIT ""
RETURN

** ----------------------------------------------------------
** Delete current record (with confirmation)
** ----------------------------------------------------------
PROCEDURE DeleteCustomer

  IF EOF()
    @ 22, 10 SAY "No current record."
    WAIT ""
    RETURN
  ENDIF

  LOCAL cConfirm
  cConfirm := "N"

  CLEAR
  @ 0, 0 TO 24, 79 DOUBLE
  @ 5, 10 SAY "Delete " + ALLTRIM(lastname) + " " + ALLTRIM(firstname) + "? (Y/N): " GET cConfirm PICTURE "!"
  READ

  IF UPPER(cConfirm) == "Y"
    DELETE
    PACK
    @ 22, 10 SAY "Record deleted."
    WAIT ""
  ENDIF
RETURN
