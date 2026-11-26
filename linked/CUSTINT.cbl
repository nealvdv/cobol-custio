       IDENTIFICATION DIVISION.
      *========================*
       PROGRAM-ID.    CUSTINT.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : CUSTINT  (BATCH, DB2, CALLS A SUBPROGRAM)
      * PURPOSE   : ADD THE MONTHLY INTEREST TO THE BALANCE OF EVERY
      *             ACTIVE CUSTOMER IN THE DB2 TABLE CUSTOMER
      *
      * CALLS     : CALCINT  - CALCULATES THE INTEREST (DYNAMIC CALL)
      *
      * COPYBOOKS : DCLCUST  - DCLGEN OF TABLE CUSTOMER (SQL INCLUDE)
      *             INTPARM  - INTERFACE WITH CALCINT (PREFIX WS)
      *             SQLERRW  - FIELDS FOR THE SQL ERROR ROUTINE
      *             SQLERRP  - SQL ERROR ROUTINE (PROCEDURE CODE)
      *
      * PARM      : 'TEST' = CALCULATE AND REPORT, BUT UPDATE NOTHING
      *             ANYTHING ELSE OR NO PARM = UPDATE THE BALANCES
      *             (UNDER DSN: RUN PROGRAM(CUSTINT) PARMS('TEST'))
      *
      * RETURN-CODE  0 = ALL ACTIVE CUSTOMERS PROCESSED
      *              4 = ONE OR MORE CUSTOMERS SKIPPED BY CALCINT
      *             16 = SQL ERROR, OPEN WORK ROLLED BACK
      *
      * DESIGN
      * - CURSOR WITH HOLD ... FOR UPDATE OF: THE CURSOR STAYS OPEN
      *   AFTER EACH COMMIT, SO WE CAN COMMIT EVERY WS-COMMIT-FREQ
      *   ROWS AND STILL UPDATE WHERE CURRENT OF THE CURSOR.
      * - DYNAMIC CALL: CALL WS-CALCINT-PGM (A DATA NAME) LOADS
      *   CALCINT AT RUN TIME FROM STEPLIB/JOBLIB. A NEW CALCINT
      *   NEEDS NO RELINK OF CUSTINT. WITH CALL 'CALCINT' (A LITERAL)
      *   AND COMPILER OPTION NODYNAM IT WOULD BE A STATIC CALL:
      *   CALCINT IS THEN LINKED INTO THE CUSTINT LOAD MODULE.
      *
      * CHANGE LOG
      * DATE       AUTHOR  DESCRIPTION
      * ---------- ------- -------------------------------------------
      * 26/11/2026 NEAL    INITIAL VERSION
      *================================================================
       ENVIRONMENT DIVISION.
      *=====================*
       CONFIGURATION SECTION.
      *----------------------*
       SOURCE-COMPUTER. IBM-Z.
       OBJECT-COMPUTER. IBM-Z.

       DATA DIVISION.
      *==============*
       WORKING-STORAGE SECTION.
      *------------------------*
      *----------------------------------------------------------------
      * PROGRAM NAMES
      *----------------------------------------------------------------
       77  WS-PROGRAM-NAME             PIC X(8)       VALUE 'CUSTINT'.
       77  WS-CALCINT-PGM              PIC X(8)       VALUE 'CALCINT'.

      *----------------------------------------------------------------
      * SWITCHES ('Y' = YES, 'N' = NO)
      *----------------------------------------------------------------
       77  WS-CSR-EOF-SW               PIC X          VALUE 'N'.
       77  WS-TEST-MODE                PIC X          VALUE 'N'.

      *----------------------------------------------------------------
      * COUNTERS AND TOTALS
      *----------------------------------------------------------------
       77  WS-FETCH-COUNT              PIC 9(7)       COMP-3 VALUE 0.
       77  WS-UPDATE-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-ZERO-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-SKIP-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-UNCOMMITTED              PIC 9(7)       COMP-3 VALUE 0.
       77  WS-COMMIT-FREQ              PIC 9(7)       COMP-3 VALUE 500.
       77  WS-TOTAL-INTEREST           PIC S9(11)V99  COMP-3 VALUE 0.

      *----------------------------------------------------------------
      * DISPLAY FIELDS
      *----------------------------------------------------------------
       77  WS-DISP-COUNT               PIC Z,ZZZ,ZZ9.
       77  WS-DISP-TOTAL               PIC -ZZ,ZZZ,ZZZ,ZZ9.99.

       01  WS-DETAIL-LINE.
           05  DL-CUST-NO              PIC Z(8)9.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  DL-BALANCE              PIC -Z,ZZZ,ZZ9.99.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  DL-RATE                 PIC 9.9999.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  DL-INTEREST             PIC -ZZZ,ZZ9.99.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  DL-REMARK               PIC X(20).

       01  WS-DETAIL-HEAD.
           05  FILLER                  PIC X(11)  VALUE '  CUST NO'.
           05  FILLER                  PIC X(15)  VALUE '      BALANCE'.
           05  FILLER                  PIC X(8)   VALUE 'RATE'.
           05  FILLER                  PIC X(13)  VALUE '   INTEREST'.
           05  FILLER                  PIC X(20)  VALUE 'REMARK'.

      *----------------------------------------------------------------
      * INTERFACE WITH CALCINT (SAME COPYBOOK AS IN CALCINT ITSELF)
      *----------------------------------------------------------------
           COPY INTPARM REPLACING ==:PFX:== BY ==WS==.

      *----------------------------------------------------------------
      * FIELDS FOR THE STANDARD SQL ERROR ROUTINE
      *----------------------------------------------------------------
           COPY SQLERRW.

      *----------------------------------------------------------------
      * SQLCA AND DCLGEN OF TABLE CUSTOMER
      *----------------------------------------------------------------
           EXEC SQL
               INCLUDE SQLCA
           END-EXEC.

           EXEC SQL
               INCLUDE DCLCUST
           END-EXEC.

      *----------------------------------------------------------------
      * CURSOR: ALL ACTIVE CUSTOMERS, OPEN OVER COMMITS, UPDATABLE
      *----------------------------------------------------------------
           EXEC SQL
               DECLARE CSR_ACTIVE CURSOR WITH HOLD FOR
                   SELECT CUST_NO, BALANCE, STATUS
                     FROM CUSTOMER
                    WHERE STATUS = 'A'
                      FOR UPDATE OF BALANCE, LAST_UPD
           END-EXEC.

       LINKAGE SECTION.
      *----------------*
      *----------------------------------------------------------------
      * JCL PARM: HALFWORD LENGTH FOLLOWED BY THE TEXT
      *----------------------------------------------------------------
       01  LS-PARM.
           05  LS-PARM-LEN             PIC S9(4)      COMP.
           05  LS-PARM-TEXT            PIC X(100).

       PROCEDURE DIVISION USING LS-PARM.
      *=================================*
       0000-MAIN.
      *----------*
      * MAIN CONTROL
           PERFORM 1000-INITIALIZE
           PERFORM 2000-PROCESS
               UNTIL WS-CSR-EOF-SW = 'Y'
           PERFORM 3000-TERMINATE
           GOBACK.

       1000-INITIALIZE.
      *----------------*
      * READ THE PARM, OPEN THE CURSOR, FETCH THE FIRST ROW
           IF LS-PARM-LEN >= 4
               IF LS-PARM-TEXT(1:4) = 'TEST'
                   MOVE 'Y' TO WS-TEST-MODE
               END-IF
           END-IF

           IF WS-TEST-MODE = 'Y'
               DISPLAY 'CUSTINT TEST MODE: NOTHING WILL BE UPDATED'
           ELSE
               DISPLAY 'CUSTINT UPDATE MODE'
           END-IF
           DISPLAY ' '
           DISPLAY WS-DETAIL-HEAD

           EXEC SQL
               OPEN CSR_ACTIVE
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'OPEN CURSOR' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF

           PERFORM 8000-FETCH-ROW.

       2000-PROCESS.
      *-------------*
      * CALL CALCINT FOR THIS CUSTOMER AND ACT ON ITS RETURN CODE
           MOVE HV-BALANCE  TO WS-BALANCE
           MOVE HV-STATUS   TO WS-STATUS

           CALL WS-CALCINT-PGM USING WS-INT-PARM
           END-CALL

           MOVE HV-CUST-NO  TO DL-CUST-NO
           MOVE HV-BALANCE  TO DL-BALANCE
           MOVE WS-RATE-USED TO DL-RATE
           MOVE WS-INTEREST TO DL-INTEREST

           EVALUATE WS-RETURN-CODE
               WHEN '00'
                   IF WS-INTEREST > ZERO
                       PERFORM 2100-ADD-INTEREST
                   ELSE
                       ADD 1 TO WS-ZERO-COUNT
                       MOVE 'NO INTEREST'       TO DL-REMARK
                   END-IF
               WHEN '08'
                   ADD 1 TO WS-SKIP-COUNT
                   MOVE 'SKIPPED: NOT ACTIVE'   TO DL-REMARK
               WHEN OTHER
                   ADD 1 TO WS-SKIP-COUNT
                   MOVE 'SKIPPED: RC ' TO DL-REMARK
                   MOVE WS-RETURN-CODE TO DL-REMARK(13:2)
           END-EVALUATE

           DISPLAY WS-DETAIL-LINE
           PERFORM 8000-FETCH-ROW.

       2100-ADD-INTEREST.
      *------------------*
      * UPDATE THE ROW UNDER THE CURSOR (NOT IN TEST MODE)
           IF WS-TEST-MODE = 'Y'
               MOVE 'TEST: NOT UPDATED' TO DL-REMARK
           ELSE
               EXEC SQL
                   UPDATE CUSTOMER
                      SET BALANCE  = BALANCE + :WS-INTEREST,
                          LAST_UPD = CURRENT TIMESTAMP
                    WHERE CURRENT OF CSR_ACTIVE
               END-EXEC
               IF SQLCODE NOT = 0
                   MOVE 'UPDATE CUSTOMER' TO WS-ERR-ACTION
                   PERFORM 9100-SQL-ERROR
               END-IF
               MOVE 'UPDATED' TO DL-REMARK
               ADD 1 TO WS-UNCOMMITTED
               IF WS-UNCOMMITTED >= WS-COMMIT-FREQ
                   PERFORM 7000-COMMIT
               END-IF
           END-IF

           ADD 1           TO WS-UPDATE-COUNT
           ADD WS-INTEREST TO WS-TOTAL-INTEREST.

       3000-TERMINATE.
      *---------------*
      * CLOSE THE CURSOR, COMMIT (OR ROLL BACK IN TEST MODE), TOTALS
           EXEC SQL
               CLOSE CSR_ACTIVE
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'CLOSE CURSOR' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF

           IF WS-TEST-MODE = 'Y'
               EXEC SQL
                   ROLLBACK
               END-EXEC
           ELSE
               PERFORM 7000-COMMIT
           END-IF

           DISPLAY ' '
           MOVE WS-FETCH-COUNT    TO WS-DISP-COUNT
           DISPLAY 'ACTIVE CUSTOMERS READ : ' WS-DISP-COUNT
           MOVE WS-UPDATE-COUNT   TO WS-DISP-COUNT
           DISPLAY 'INTEREST ADDED        : ' WS-DISP-COUNT
           MOVE WS-ZERO-COUNT     TO WS-DISP-COUNT
           DISPLAY 'NO INTEREST           : ' WS-DISP-COUNT
           MOVE WS-SKIP-COUNT     TO WS-DISP-COUNT
           DISPLAY 'SKIPPED BY CALCINT    : ' WS-DISP-COUNT
           MOVE WS-TOTAL-INTEREST TO WS-DISP-TOTAL
           DISPLAY 'TOTAL INTEREST        : ' WS-DISP-TOTAL

           IF WS-SKIP-COUNT > 0
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF.

       7000-COMMIT.
      *------------*
      * COMMIT; THE WITH HOLD CURSOR STAYS OPEN AND POSITIONED
           EXEC SQL
               COMMIT
           END-EXEC
           IF SQLCODE NOT = 0
               MOVE 'COMMIT' TO WS-ERR-ACTION
               PERFORM 9100-SQL-ERROR
           END-IF
           MOVE 0 TO WS-UNCOMMITTED.

       8000-FETCH-ROW.
      *---------------*
      * NEXT ACTIVE CUSTOMER; +100 = NO MORE ROWS
           EXEC SQL
               FETCH CSR_ACTIVE
                INTO :HV-CUST-NO, :HV-BALANCE, :HV-STATUS
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   ADD 1 TO WS-FETCH-COUNT
                   MOVE SPACES TO DL-REMARK
               WHEN +100
                   MOVE 'Y' TO WS-CSR-EOF-SW
               WHEN OTHER
                   MOVE 'FETCH CURSOR' TO WS-ERR-ACTION
                   PERFORM 9100-SQL-ERROR
           END-EVALUATE.

       9900-ROLLBACK-AND-STOP.
      *-----------------------*
      * CALLED BY 9100-SQL-ERROR: UNDO OPEN WORK, STOP WITH RC 16
           EXEC SQL
               ROLLBACK
           END-EXEC
           MOVE 16 TO RETURN-CODE
           GOBACK.

      *----------------------------------------------------------------
      * STANDARD SQL ERROR ROUTINE (PARAGRAPH 9100-SQL-ERROR)
      *----------------------------------------------------------------
           COPY SQLERRP.
