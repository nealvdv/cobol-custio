       IDENTIFICATION DIVISION.
      *================================================================
       PROGRAM-ID.    CUSTDB2.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : CUSTDB2
      * PURPOSE   : LOAD A SEQUENTIAL CUSTOMER FILE INTO DB2 TABLE
      *             CUSTOMER (UPDATE, OR INSERT WHEN NOT FOUND) AND
      *             LIST ALL CUSTOMERS THAT ARE NOT ACTIVE WITH A
      *             CURSOR
      *
      * INPUT     : CUSTIN   - CUSTOMER FILE, RECFM=FB, LRECL=80
      * DB2 TABLE : CUSTOMER - SEE CUSTDDL.SQL
      * OUTPUT    : SYSOUT   - REJECTED RECORDS, LIST, TOTALS
      *
      * RETURN-CODE  0 = ALL RECORDS LOADED
      *              4 = ONE OR MORE RECORDS REJECTED
      *             16 = I/O OR SQL ERROR, OPEN WORK ROLLED BACK
      *
      * CODING NOTES
      * - STANDALONE ITEMS ARE LEVEL 77. NO 88-LEVELS ARE USED.
      * - SQLCODE IS CHECKED AFTER EVERY SQL STATEMENT:
      *      0 = OK, +100 = NOT FOUND / END OF CURSOR, < 0 = ERROR
      * - A COMMIT IS TAKEN EVERY WS-COMMIT-FREQ CHANGED ROWS. ON AN
      *   ERROR, ALL WORK SINCE THE LAST COMMIT IS ROLLED BACK.
      * - BINARY HOST VARIABLES ARE COMP-5, SO THEIR FULL VALUE IS
      *   KEPT WHATEVER THE TRUNC COMPILER OPTION IS.
      * - CLOSE_DATE IS NULLABLE AND USES AN INDICATOR VARIABLE:
      *   -1 = NULL, 0 = VALUE PRESENT.
      *
      * CHANGE LOG
      * DATE       AUTHOR  DESCRIPTION
      * ---------- ------- -------------------------------------------
      * 26/11/2026 NEAL    INITIAL VERSION
      *================================================================
       ENVIRONMENT DIVISION.
      *================================================================
       CONFIGURATION SECTION.
      *----------------------------------------------------------------
       SOURCE-COMPUTER. IBM-Z.
       OBJECT-COMPUTER. IBM-Z.
       INPUT-OUTPUT SECTION.
      *----------------------------------------------------------------
       FILE-CONTROL.
           SELECT CUST-IN     ASSIGN TO CUSTIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS-IN.

       DATA DIVISION.
      *================================================================
       FILE SECTION.
      *----------------------------------------------------------------
       FD  CUST-IN
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  CUST-IN-REC                 PIC X(80).

       WORKING-STORAGE SECTION.
      *----------------------------------------------------------------
      * FILE STATUS ('00' = OK, '10' = END OF FILE, OTHER = ERROR)
      *----------------------------------------------------------------
       77  WS-FS-IN                    PIC XX         VALUE SPACES.

      *----------------------------------------------------------------
      * SWITCHES ('Y' = YES, 'N' = NO)
      *----------------------------------------------------------------
       77  WS-EOF-SW                   PIC X          VALUE 'N'.
       77  WS-VALID-SW                 PIC X          VALUE 'Y'.
       77  WS-CSR-EOF-SW               PIC X          VALUE 'N'.

      *----------------------------------------------------------------
      * COUNTERS
      *----------------------------------------------------------------
       77  WS-READ-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-UPDATE-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-INSERT-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-REJECT-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-LISTED-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-UNCOMMITTED              PIC 9(7)       COMP-3 VALUE 0.
       77  WS-COMMIT-FREQ              PIC 9(7)       COMP-3 VALUE 500.

      *----------------------------------------------------------------
      * SQL HOST VARIABLES OUTSIDE THE TABLE STRUCTURE
      *----------------------------------------------------------------
       77  WS-ROWS-BEFORE              PIC S9(9)      COMP-5 VALUE 0.
       77  WS-ROWS-AFTER               PIC S9(9)      COMP-5 VALUE 0.
       77  HV-CLOSE-DATE-IND           PIC S9(4)      COMP-5 VALUE 0.

      *----------------------------------------------------------------
      * WORK FIELDS
      *----------------------------------------------------------------
       77  WS-TRAIL-SPACES             PIC 9(4)       COMP   VALUE 0.
       77  WS-TODAY-DB2                PIC X(10)      VALUE SPACES.
       77  WS-SUB                      PIC 9(2)       COMP   VALUE 0.
       77  WS-DISP-COUNT               PIC Z,ZZZ,ZZ9.
       77  WS-DISP-ROWS                PIC -ZZZ,ZZZ,ZZ9.

      *----------------------------------------------------------------
      * ERROR INFORMATION
      *----------------------------------------------------------------
       77  WS-ERR-ACTION               PIC X(30)      VALUE SPACES.
       77  WS-ERR-STATUS               PIC XX         VALUE SPACES.
       77  WS-ERR-REASON               PIC X(40)      VALUE SPACES.
       77  WS-SQLCODE-DISP             PIC -9(9).
       77  WS-MSG-LRECL                PIC S9(9)      COMP-5 VALUE +72.

      *----------------------------------------------------------------
      * MESSAGE AREA FOR DSNTIAR (READABLE TEXT FOR AN SQL ERROR)
      *----------------------------------------------------------------
       01  WS-DSNTIAR-MSG.
           05  WS-MSG-LEN              PIC S9(4)      COMP-5 VALUE +720.
           05  WS-MSG-LINE             PIC X(72)      OCCURS 10 TIMES.

      *----------------------------------------------------------------
      * CURRENT DATE (FUNCTION CURRENT-DATE RETURNS 21 BYTES)
      *----------------------------------------------------------------
       01  WS-CURRENT-DATE.
           05  WS-CD-YYYY              PIC 9(4).
           05  WS-CD-MM                PIC 99.
           05  WS-CD-DD                PIC 99.
           05  FILLER                  PIC X(13).

      *----------------------------------------------------------------
      * CUSTOMER INPUT RECORD (80 BYTES)
      * STATUS: 'A' = ACTIVE, 'I' = INACTIVE, 'B' = BLOCKED
      *----------------------------------------------------------------
       01  WS-CUSTOMER.
           05  CU-CUST-NO              PIC 9(6).
           05  CU-NAME                 PIC X(30).
           05  CU-BALANCE              PIC S9(7)V99
                                       SIGN LEADING SEPARATE.
           05  CU-STATUS               PIC X.
           05  CU-DATE                 PIC 9(8).
           05  FILLER                  PIC X(25).

      *----------------------------------------------------------------
      * LIST LINES FOR THE CURSOR OUTPUT
      *----------------------------------------------------------------
       01  WS-LIST-HEAD.
           05  FILLER                  PIC X(11)  VALUE '  CUST NO'.
           05  FILLER                  PIC X(32)  VALUE 'NAME'.
           05  FILLER                  PIC X(3)   VALUE 'ST'.
           05  FILLER                  PIC X(15)  VALUE '      BALANCE'.
           05  FILLER                  PIC X(10)  VALUE 'CLOSE DATE'.

       01  WS-LIST-LINE.
           05  LL-CUST-NO              PIC Z(8)9.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  LL-NAME                 PIC X(30).
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  LL-STATUS               PIC X.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  LL-BALANCE              PIC -Z,ZZZ,ZZ9.99.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  LL-CLOSE-DATE           PIC X(10).

      *----------------------------------------------------------------
      * SQL COMMUNICATION AREA (SQLCODE, SQLSTATE, ...)
      *----------------------------------------------------------------
           EXEC SQL
               INCLUDE SQLCA
           END-EXEC.

      *----------------------------------------------------------------
      * TABLE DECLARATION AND HOST STRUCTURE (DCLGEN LAYOUT)
      * AT WORK THIS PART IS USUALLY: EXEC SQL INCLUDE <DCLGEN> END-EXEC
      *----------------------------------------------------------------
           EXEC SQL
               DECLARE CUSTOMER TABLE
                 ( CUST_NO      INTEGER        NOT NULL,
                   NAME         VARCHAR(30)    NOT NULL,
                   BALANCE      DECIMAL(9, 2)  NOT NULL,
                   STATUS       CHAR(1)        NOT NULL,
                   OPEN_DATE    DATE           NOT NULL,
                   CLOSE_DATE   DATE,
                   LAST_UPD     TIMESTAMP      NOT NULL
                 )
           END-EXEC.

       01  DCLCUSTOMER.
           10  HV-CUST-NO              PIC S9(9)      COMP-5.
           10  HV-NAME.
               49  HV-NAME-LEN         PIC S9(4)      COMP-5.
               49  HV-NAME-TEXT        PIC X(30).
           10  HV-BALANCE              PIC S9(7)V99   COMP-3.
           10  HV-STATUS               PIC X(1).
           10  HV-OPEN-DATE            PIC X(10).
           10  HV-CLOSE-DATE           PIC X(10).
           10  HV-LAST-UPD             PIC X(26).

      *----------------------------------------------------------------
      * CURSOR: ALL CUSTOMERS THAT ARE NOT ACTIVE
      *----------------------------------------------------------------
           EXEC SQL
               DECLARE CSR_NOT_ACTIVE CURSOR FOR
                   SELECT CUST_NO, NAME, STATUS, BALANCE, CLOSE_DATE
                     FROM CUSTOMER
                    WHERE STATUS IN ('I', 'B')
                    ORDER BY CUST_NO
           END-EXEC.

       PROCEDURE DIVISION.
      *================================================================
       0000-MAIN.
      *----------------------------------------------------------------
      * MAIN CONTROL
      *----------------------------------------------------------------
           PERFORM 1000-INITIALIZE
           PERFORM 2000-PROCESS
               UNTIL WS-EOF-SW = 'Y'
           PERFORM 3000-COMMIT
           PERFORM 4000-LIST-NOT-ACTIVE
           PERFORM 5000-TERMINATE
           GOBACK.

       1000-INITIALIZE.
      *----------------------------------------------------------------
      * OPEN INPUT, SET TODAY'S DATE, COUNT ROWS, READ FIRST RECORD
      *----------------------------------------------------------------
           OPEN INPUT CUST-IN
           IF WS-FS-IN NOT = '00'
               MOVE 'OPEN CUSTIN'   TO WS-ERR-ACTION
               MOVE WS-FS-IN        TO WS-ERR-STATUS
               PERFORM 9000-IO-ERROR
           END-IF

           MOVE FUNCTION CURRENT-DATE TO WS-CURRENT-DATE
           STRING WS-CD-YYYY '-'
                  WS-CD-MM   '-'
                  WS-CD-DD
                  DELIMITED BY SIZE
                  INTO WS-TODAY-DB2
           END-STRING

           EXEC SQL
               SELECT COUNT(*)
                 INTO :WS-ROWS-BEFORE
                 FROM CUSTOMER
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'SELECT COUNT BEFORE' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF

           PERFORM 8000-READ-INPUT.

       2000-PROCESS.
      *----------------------------------------------------------------
      * PROCESS ONE RECORD, THEN READ THE NEXT ONE
      *----------------------------------------------------------------
           PERFORM 2100-VALIDATE
           IF WS-VALID-SW = 'Y'
               PERFORM 2200-SAVE-CUSTOMER
           ELSE
               PERFORM 2300-REPORT-ERROR
           END-IF
           PERFORM 8000-READ-INPUT.

       2100-VALIDATE.
      *----------------------------------------------------------------
      * FIRST ERROR WINS. EACH TEST IS SEPARATE SO NON-NUMERIC DATA
      * NEVER REACHES A NUMERIC COMPARISON (AVOIDS S0C7)
      *----------------------------------------------------------------
           MOVE SPACES TO WS-ERR-REASON
           EVALUATE TRUE
               WHEN CU-CUST-NO NOT NUMERIC
                   MOVE 'CUSTOMER NUMBER NOT NUMERIC' TO WS-ERR-REASON
               WHEN CU-CUST-NO = ZERO
                   MOVE 'CUSTOMER NUMBER IS ZERO'     TO WS-ERR-REASON
               WHEN CU-NAME = SPACES
                   MOVE 'NAME MISSING'                TO WS-ERR-REASON
               WHEN CU-BALANCE NOT NUMERIC
                   MOVE 'BALANCE NOT NUMERIC'         TO WS-ERR-REASON
               WHEN CU-STATUS NOT = 'A'
                AND CU-STATUS NOT = 'I'
                AND CU-STATUS NOT = 'B'
                   MOVE 'STATUS NOT A, I OR B'        TO WS-ERR-REASON
               WHEN CU-DATE NOT NUMERIC
                   MOVE 'DATE NOT NUMERIC'            TO WS-ERR-REASON
               WHEN FUNCTION TEST-DATE-YYYYMMDD(CU-DATE) NOT = 0
                   MOVE 'DATE DOES NOT EXIST'         TO WS-ERR-REASON
               WHEN OTHER
                   CONTINUE
           END-EVALUATE

           IF WS-ERR-REASON = SPACES
               MOVE 'Y' TO WS-VALID-SW
           ELSE
               MOVE 'N' TO WS-VALID-SW
           END-IF.

       2200-SAVE-CUSTOMER.
      *----------------------------------------------------------------
      * UPDATE THE CUSTOMER; INSERT WHEN THE ROW DOES NOT EXIST YET
      *----------------------------------------------------------------
           PERFORM 2210-FILL-HOST-VARS

           EXEC SQL
               UPDATE CUSTOMER
                  SET NAME       = :HV-NAME,
                      BALANCE    = :HV-BALANCE,
                      STATUS     = :HV-STATUS,
                      OPEN_DATE  = :HV-OPEN-DATE,
                      CLOSE_DATE = :HV-CLOSE-DATE
                                   INDICATOR :HV-CLOSE-DATE-IND,
                      LAST_UPD   = CURRENT TIMESTAMP
                WHERE CUST_NO    = :HV-CUST-NO
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   ADD 1 TO WS-UPDATE-COUNT
               WHEN +100
                   PERFORM 2220-INSERT-CUSTOMER
               WHEN OTHER
                   MOVE 'UPDATE CUSTOMER' TO WS-ERR-ACTION
                   PERFORM 9100-SQL-ERROR
           END-EVALUATE

           ADD 1 TO WS-UNCOMMITTED
           IF WS-UNCOMMITTED >= WS-COMMIT-FREQ
               PERFORM 3000-COMMIT
           END-IF.

       2210-FILL-HOST-VARS.
      *----------------------------------------------------------------
      * MOVE THE INPUT RECORD TO THE HOST VARIABLES
      *----------------------------------------------------------------
           MOVE CU-CUST-NO            TO HV-CUST-NO

      *    VARCHAR: TEXT PLUS ITS LENGTH WITHOUT TRAILING SPACES
           MOVE CU-NAME               TO HV-NAME-TEXT
           MOVE ZERO                  TO WS-TRAIL-SPACES
           INSPECT FUNCTION REVERSE(CU-NAME)
               TALLYING WS-TRAIL-SPACES FOR LEADING SPACES
           COMPUTE HV-NAME-LEN = 30 - WS-TRAIL-SPACES

           MOVE CU-BALANCE            TO HV-BALANCE
           MOVE CU-STATUS             TO HV-STATUS

      *    DB2 DATE FORMAT: YYYY-MM-DD
           STRING CU-DATE(1:4) '-'
                  CU-DATE(5:2) '-'
                  CU-DATE(7:2)
                  DELIMITED BY SIZE
                  INTO HV-OPEN-DATE
           END-STRING

      *    INACTIVE: CLOSE DATE = TODAY, OTHERWISE NULL
           IF CU-STATUS = 'I'
               MOVE WS-TODAY-DB2      TO HV-CLOSE-DATE
               MOVE 0                 TO HV-CLOSE-DATE-IND
           ELSE
               MOVE SPACES            TO HV-CLOSE-DATE
               MOVE -1                TO HV-CLOSE-DATE-IND
           END-IF.

       2220-INSERT-CUSTOMER.
      *----------------------------------------------------------------
      * INSERT A NEW CUSTOMER ROW
      *----------------------------------------------------------------
           EXEC SQL
               INSERT INTO CUSTOMER
                    ( CUST_NO, NAME, BALANCE, STATUS,
                      OPEN_DATE, CLOSE_DATE, LAST_UPD )
               VALUES
                    ( :HV-CUST-NO, :HV-NAME, :HV-BALANCE, :HV-STATUS,
                      :HV-OPEN-DATE,
                      :HV-CLOSE-DATE INDICATOR :HV-CLOSE-DATE-IND,
                      CURRENT TIMESTAMP )
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   ADD 1 TO WS-INSERT-COUNT
               WHEN OTHER
                   MOVE 'INSERT CUSTOMER' TO WS-ERR-ACTION
                   PERFORM 9100-SQL-ERROR
           END-EVALUATE.

       2300-REPORT-ERROR.
      *----------------------------------------------------------------
      * SHOW A REJECTED RECORD
      *----------------------------------------------------------------
           ADD 1 TO WS-REJECT-COUNT
           DISPLAY 'REJECTED RECORD ' WS-READ-COUNT
                   ' CUST NO ' WS-CUSTOMER(1:6)
                   ' : ' WS-ERR-REASON.

       3000-COMMIT.
      *----------------------------------------------------------------
      * COMMIT THE OPEN WORK
      *----------------------------------------------------------------
           EXEC SQL
               COMMIT
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'COMMIT' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF
           MOVE 0 TO WS-UNCOMMITTED.

       4000-LIST-NOT-ACTIVE.
      *----------------------------------------------------------------
      * LIST ALL CUSTOMERS THAT ARE NOT ACTIVE (CURSOR)
      *----------------------------------------------------------------
           DISPLAY ' '
           DISPLAY 'CUSTOMERS NOT ACTIVE (STATUS I OR B)'
           DISPLAY WS-LIST-HEAD

           EXEC SQL
               OPEN CSR_NOT_ACTIVE
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'OPEN CURSOR' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF

           MOVE 'N' TO WS-CSR-EOF-SW
           PERFORM 4100-FETCH-ROW
           PERFORM UNTIL WS-CSR-EOF-SW = 'Y'
               PERFORM 4200-SHOW-ROW
               PERFORM 4100-FETCH-ROW
           END-PERFORM

           EXEC SQL
               CLOSE CSR_NOT_ACTIVE
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CLOSE CURSOR' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF.

       4100-FETCH-ROW.
      *----------------------------------------------------------------
      * FETCH THE NEXT ROW; +100 = NO MORE ROWS
      *----------------------------------------------------------------
           EXEC SQL
               FETCH CSR_NOT_ACTIVE
                INTO :HV-CUST-NO, :HV-NAME, :HV-STATUS, :HV-BALANCE,
                     :HV-CLOSE-DATE INDICATOR :HV-CLOSE-DATE-IND
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   CONTINUE
               WHEN +100
                   MOVE 'Y' TO WS-CSR-EOF-SW
               WHEN OTHER
                   MOVE 'FETCH CURSOR' TO WS-ERR-ACTION
                   PERFORM 9100-SQL-ERROR
           END-EVALUATE.

       4200-SHOW-ROW.
      *----------------------------------------------------------------
      * SHOW ONE ROW; A NULL CLOSE DATE IS SHOWN AS 'NOT SET'
      *----------------------------------------------------------------
           ADD 1                      TO WS-LISTED-COUNT
           MOVE HV-CUST-NO            TO LL-CUST-NO
           MOVE SPACES                TO LL-NAME
           IF HV-NAME-LEN > 0
               MOVE HV-NAME-TEXT(1:HV-NAME-LEN) TO LL-NAME
           END-IF
           MOVE HV-STATUS             TO LL-STATUS
           MOVE HV-BALANCE            TO LL-BALANCE
           IF HV-CLOSE-DATE-IND < 0
               MOVE 'NOT SET'         TO LL-CLOSE-DATE
           ELSE
               MOVE HV-CLOSE-DATE     TO LL-CLOSE-DATE
           END-IF
           DISPLAY WS-LIST-LINE.

       5000-TERMINATE.
      *----------------------------------------------------------------
      * CLOSE INPUT, SHOW TOTALS, SET RETURN CODE
      *----------------------------------------------------------------
           CLOSE CUST-IN

           EXEC SQL
               SELECT COUNT(*)
                 INTO :WS-ROWS-AFTER
                 FROM CUSTOMER
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'SELECT COUNT AFTER' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF

           DISPLAY ' '
           MOVE WS-READ-COUNT     TO WS-DISP-COUNT
           DISPLAY 'RECORDS READ        : ' WS-DISP-COUNT
           MOVE WS-UPDATE-COUNT   TO WS-DISP-COUNT
           DISPLAY 'ROWS UPDATED        : ' WS-DISP-COUNT
           MOVE WS-INSERT-COUNT   TO WS-DISP-COUNT
           DISPLAY 'ROWS INSERTED       : ' WS-DISP-COUNT
           MOVE WS-REJECT-COUNT   TO WS-DISP-COUNT
           DISPLAY 'RECORDS REJECTED    : ' WS-DISP-COUNT
           MOVE WS-LISTED-COUNT   TO WS-DISP-COUNT
           DISPLAY 'CUSTOMERS LISTED    : ' WS-DISP-COUNT
           MOVE WS-ROWS-BEFORE    TO WS-DISP-ROWS
           DISPLAY 'ROWS IN TABLE BEFORE: ' WS-DISP-ROWS
           MOVE WS-ROWS-AFTER     TO WS-DISP-ROWS
           DISPLAY 'ROWS IN TABLE AFTER : ' WS-DISP-ROWS

           IF WS-REJECT-COUNT > 0
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF.

       8000-READ-INPUT.
      *----------------------------------------------------------------
      * READ THE NEXT INPUT RECORD AND CHECK THE FILE STATUS
      *----------------------------------------------------------------
           READ CUST-IN INTO WS-CUSTOMER
               AT END
                   MOVE 'Y' TO WS-EOF-SW
           END-READ
           EVALUATE WS-FS-IN
               WHEN '00'
                   ADD 1 TO WS-READ-COUNT
               WHEN '10'
                   CONTINUE
               WHEN OTHER
                   MOVE 'READ CUSTIN'  TO WS-ERR-ACTION
                   MOVE WS-FS-IN       TO WS-ERR-STATUS
                   PERFORM 9000-IO-ERROR
           END-EVALUATE.

       9000-IO-ERROR.
      *----------------------------------------------------------------
      * FATAL FILE ERROR
      *----------------------------------------------------------------
           DISPLAY '*** CUSTDB2 FILE ERROR ***'
           DISPLAY '*** ACTION      : ' WS-ERR-ACTION
           DISPLAY '*** FILE STATUS : ' WS-ERR-STATUS
           DISPLAY '*** RECORD NO   : ' WS-READ-COUNT
           PERFORM 9900-ROLLBACK-AND-STOP.

       9100-SQL-ERROR.
      *----------------------------------------------------------------
      * FATAL SQL ERROR: SHOW SQLCODE, SQLSTATE AND DSNTIAR TEXT
      *----------------------------------------------------------------
           MOVE SQLCODE TO WS-SQLCODE-DISP
           DISPLAY '*** CUSTDB2 SQL ERROR ***'
           DISPLAY '*** ACTION      : ' WS-ERR-ACTION
           DISPLAY '*** SQLCODE     : ' WS-SQLCODE-DISP
           DISPLAY '*** SQLSTATE    : ' SQLSTATE
           DISPLAY '*** RECORD NO   : ' WS-READ-COUNT

           CALL 'DSNTIAR' USING SQLCA
                                WS-DSNTIAR-MSG
                                WS-MSG-LRECL
           PERFORM VARYING WS-SUB FROM 1 BY 1
                   UNTIL WS-SUB > 10
               IF WS-MSG-LINE(WS-SUB) NOT = SPACES
                   DISPLAY WS-MSG-LINE(WS-SUB)
               END-IF
           END-PERFORM

           PERFORM 9900-ROLLBACK-AND-STOP.

       9900-ROLLBACK-AND-STOP.
      *----------------------------------------------------------------
      * UNDO ALL WORK SINCE THE LAST COMMIT AND STOP WITH RC 16.
      * CLOSE ON A FILE THAT IS NOT OPEN GIVES STATUS '42', NO ABEND.
      *----------------------------------------------------------------
           EXEC SQL
               ROLLBACK
           END-EXEC
           CLOSE CUST-IN
           MOVE 16 TO RETURN-CODE
           GOBACK.
