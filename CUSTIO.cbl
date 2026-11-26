       IDENTIFICATION DIVISION.
       PROGRAM-ID.    CUSTIO.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : CUSTIO
      * PURPOSE   : SEQUENTIAL I/O WITH VALIDATION AND REPORT
      *
      * INPUT     : CUSTIN   - CUSTOMER FILE, RECFM=FB, LRECL=80
      * OUTPUT    : CUSTOUT  - VALID RECORDS, RECFM=FB, LRECL=80
      *             RPTOUT   - ERROR LIST + TOTALS, FBA, LRECL=133
      *
      * RETURN-CODE  0 = ALL RECORDS VALID
      *              4 = ONE OR MORE RECORDS REJECTED
      *             16 = I/O ERROR, PROCESSING STOPPED
      *
      * CODING NOTES
      * - STANDALONE ITEMS (FILE STATUS, SWITCHES, COUNTERS) ARE
      *   LEVEL 77. NO 88-LEVEL CONDITION NAMES ARE USED: ALL TESTS
      *   COMPARE AGAINST LITERAL VALUES.
      * - THE FILE STATUS IS SET BY THE RUNTIME AFTER EVERY I/O
      *   STATEMENT AND IS CHECKED DIRECTLY AFTERWARDS.
      *
      * CHANGE LOG
      * DATE       AUTHOR  DESCRIPTION
      * ---------- ------- -------------------------------------------
      * 26/11/2026 NEAL    INITIAL VERSION
      * 26/11/2026 NEAL    LEVEL 77 ITEMS, NO 88-LEVELS
      *================================================================
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z.
       OBJECT-COMPUTER. IBM-Z.
       SPECIAL-NAMES.
           C01 IS NEW-PAGE.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CUST-IN     ASSIGN TO CUSTIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS-IN.
           SELECT CUST-OUT    ASSIGN TO CUSTOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS-OUT.
           SELECT REPORT-FILE ASSIGN TO RPTOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS-RPT.

       DATA DIVISION.
       FILE SECTION.
       FD  CUST-IN
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  CUST-IN-REC                 PIC X(80).

       FD  CUST-OUT
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  CUST-OUT-REC                PIC X(80).

      * 132 BYTES: THE COMPILER (OPTION ADV) ADDS THE ASA CONTROL BYTE
       FD  REPORT-FILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  REPORT-REC                  PIC X(132).

       WORKING-STORAGE SECTION.
      *----------------------------------------------------------------
      * FILE STATUS ('00' = OK, '10' = END OF FILE, OTHER = ERROR)
      *----------------------------------------------------------------
       77  WS-FS-IN                    PIC XX         VALUE SPACES.
       77  WS-FS-OUT                   PIC XX         VALUE SPACES.
       77  WS-FS-RPT                   PIC XX         VALUE SPACES.

      *----------------------------------------------------------------
      * SWITCHES ('Y' = YES, 'N' = NO)
      *----------------------------------------------------------------
       77  WS-EOF-SW                   PIC X          VALUE 'N'.
       77  WS-VALID-SW                 PIC X          VALUE 'Y'.

      *----------------------------------------------------------------
      * COUNTERS AND TOTALS
      *----------------------------------------------------------------
       77  WS-READ-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-WRITE-COUNT              PIC 9(7)       COMP-3 VALUE 0.
       77  WS-REJECT-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-TOTAL-BALANCE            PIC S9(11)V99  COMP-3 VALUE 0.
       77  WS-LINE-COUNT               PIC 9(3)       COMP-3 VALUE 99.
       77  WS-PAGE-COUNT               PIC 9(4)       COMP-3 VALUE 0.
       77  WS-MAX-LINES                PIC 9(3)       COMP-3 VALUE 55.

      *----------------------------------------------------------------
      * ERROR INFORMATION
      *----------------------------------------------------------------
       77  WS-ERR-ACTION               PIC X(20)      VALUE SPACES.
       77  WS-ERR-STATUS               PIC XX         VALUE SPACES.
       77  WS-ERR-REASON               PIC X(40)      VALUE SPACES.

      *----------------------------------------------------------------
      * CURRENT DATE (FUNCTION CURRENT-DATE RETURNS 21 BYTES)
      *----------------------------------------------------------------
       01  WS-CURRENT-DATE.
           05  WS-CD-YYYY              PIC 9(4).
           05  WS-CD-MM                PIC 99.
           05  WS-CD-DD                PIC 99.
           05  FILLER                  PIC X(13).

      *----------------------------------------------------------------
      * CUSTOMER RECORD LAYOUT (80 BYTES)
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
      * REPORT LINES (132 BYTES EACH)
      *----------------------------------------------------------------
       01  RP-HEAD1.
           05  FILLER                  PIC X(20)  VALUE 'CUSTIO'.
           05  FILLER                  PIC X(40)
               VALUE 'CUSTOMER FILE PROCESSING REPORT'.
           05  FILLER                  PIC X(6)   VALUE 'DATE  '.
           05  RP-DATE                 PIC X(10).
           05  FILLER                  PIC X(10)  VALUE SPACES.
           05  FILLER                  PIC X(7)   VALUE 'PAGE   '.
           05  RP-PAGE                 PIC ZZZ9.
           05  FILLER                  PIC X(35)  VALUE SPACES.

       01  RP-HEAD2.
           05  FILLER                  PIC X(132)
               VALUE 'REJECTED RECORDS'.

       01  RP-HEAD3.
           05  FILLER                  PIC X(10)  VALUE 'RECORD'.
           05  FILLER                  PIC X(10)  VALUE 'CUST NO'.
           05  FILLER                  PIC X(32)  VALUE 'NAME'.
           05  FILLER                  PIC X(80)  VALUE 'REASON'.

       01  RP-DETAIL.
           05  RP-REC-NO               PIC ZZZZZZ9.
           05  FILLER                  PIC X(3)   VALUE SPACES.
           05  RP-CUST-NO              PIC X(6).
           05  FILLER                  PIC X(4)   VALUE SPACES.
           05  RP-NAME                 PIC X(30).
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  RP-REASON               PIC X(40).
           05  FILLER                  PIC X(40)  VALUE SPACES.

       01  RP-TOTAL.
           05  RP-TOT-TEXT             PIC X(30).
           05  RP-TOT-COUNT            PIC Z,ZZZ,ZZ9.
           05  FILLER                  PIC X(93)  VALUE SPACES.

       01  RP-TOT-BALANCE-LINE.
           05  FILLER                  PIC X(30)
               VALUE 'TOTAL BALANCE VALID'.
           05  RP-TOT-BALANCE          PIC -ZZ,ZZZ,ZZZ,ZZ9.99.
           05  FILLER                  PIC X(84)  VALUE SPACES.

       PROCEDURE DIVISION.
      *================================================================
      * MAIN CONTROL
      *================================================================
       0000-MAIN.
           PERFORM 1000-INITIALIZE
           PERFORM 2000-PROCESS
               UNTIL WS-EOF-SW = 'Y'
           PERFORM 3000-TERMINATE
           GOBACK.

      *================================================================
      * OPEN FILES, SET REPORT DATE, READ FIRST RECORD
      *================================================================
       1000-INITIALIZE.
           OPEN INPUT CUST-IN
           IF WS-FS-IN NOT = '00'
               MOVE 'OPEN CUSTIN'   TO WS-ERR-ACTION
               MOVE WS-FS-IN        TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

           OPEN OUTPUT CUST-OUT
           IF WS-FS-OUT NOT = '00'
               MOVE 'OPEN CUSTOUT'  TO WS-ERR-ACTION
               MOVE WS-FS-OUT       TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

           OPEN OUTPUT REPORT-FILE
           IF WS-FS-RPT NOT = '00'
               MOVE 'OPEN RPTOUT'   TO WS-ERR-ACTION
               MOVE WS-FS-RPT       TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

           MOVE FUNCTION CURRENT-DATE TO WS-CURRENT-DATE
           STRING WS-CD-DD   '/'
                  WS-CD-MM   '/'
                  WS-CD-YYYY
                  DELIMITED BY SIZE
                  INTO RP-DATE
           END-STRING

           PERFORM 8000-READ-INPUT.

      *================================================================
      * PROCESS ONE RECORD, THEN READ THE NEXT ONE
      *================================================================
       2000-PROCESS.
           PERFORM 2100-VALIDATE
           IF WS-VALID-SW = 'Y'
               PERFORM 2200-WRITE-VALID
           ELSE
               PERFORM 2300-REPORT-ERROR
           END-IF
           PERFORM 8000-READ-INPUT.

      *----------------------------------------------------------------
      * FIRST ERROR WINS. EACH TEST IS SEPARATE SO NON-NUMERIC DATA
      * NEVER REACHES A NUMERIC COMPARISON (AVOIDS S0C7)
      *----------------------------------------------------------------
       2100-VALIDATE.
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

      *----------------------------------------------------------------
      * WRITE A VALID RECORD AND ADD ITS BALANCE TO THE TOTAL
      *----------------------------------------------------------------
       2200-WRITE-VALID.
           WRITE CUST-OUT-REC FROM WS-CUSTOMER
           IF WS-FS-OUT NOT = '00'
               MOVE 'WRITE CUSTOUT'  TO WS-ERR-ACTION
               MOVE WS-FS-OUT        TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF
           ADD 1          TO WS-WRITE-COUNT
           ADD CU-BALANCE TO WS-TOTAL-BALANCE.

      *----------------------------------------------------------------
      * PRINT A REJECTED RECORD ON THE REPORT
      *----------------------------------------------------------------
       2300-REPORT-ERROR.
           ADD 1                 TO WS-REJECT-COUNT
           MOVE WS-READ-COUNT    TO RP-REC-NO
           MOVE WS-CUSTOMER(1:6) TO RP-CUST-NO
           MOVE CU-NAME          TO RP-NAME
           MOVE WS-ERR-REASON    TO RP-REASON
           PERFORM 7000-WRITE-DETAIL.

      *================================================================
      * PRINT TOTALS, CLOSE FILES, SET RETURN CODE
      *================================================================
       3000-TERMINATE.
           IF WS-PAGE-COUNT = 0
               PERFORM 7100-PRINT-HEADINGS
           END-IF

           MOVE 'RECORDS READ'        TO RP-TOT-TEXT
           MOVE WS-READ-COUNT         TO RP-TOT-COUNT
           WRITE REPORT-REC FROM RP-TOTAL AFTER ADVANCING 3 LINES
           PERFORM 7200-CHECK-REPORT

           MOVE 'RECORDS WRITTEN'     TO RP-TOT-TEXT
           MOVE WS-WRITE-COUNT        TO RP-TOT-COUNT
           WRITE REPORT-REC FROM RP-TOTAL AFTER ADVANCING 1 LINE
           PERFORM 7200-CHECK-REPORT

           MOVE 'RECORDS REJECTED'    TO RP-TOT-TEXT
           MOVE WS-REJECT-COUNT       TO RP-TOT-COUNT
           WRITE REPORT-REC FROM RP-TOTAL AFTER ADVANCING 1 LINE
           PERFORM 7200-CHECK-REPORT

           MOVE WS-TOTAL-BALANCE      TO RP-TOT-BALANCE
           WRITE REPORT-REC FROM RP-TOT-BALANCE-LINE
               AFTER ADVANCING 2 LINES
           PERFORM 7200-CHECK-REPORT

           CLOSE CUST-IN
                 CUST-OUT
                 REPORT-FILE

           DISPLAY 'CUSTIO RECORDS READ     : ' WS-READ-COUNT
           DISPLAY 'CUSTIO RECORDS WRITTEN  : ' WS-WRITE-COUNT
           DISPLAY 'CUSTIO RECORDS REJECTED : ' WS-REJECT-COUNT

           IF WS-REJECT-COUNT > 0
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF.

      *================================================================
      * REPORT ROUTINES
      *================================================================
       7000-WRITE-DETAIL.
           IF WS-LINE-COUNT > WS-MAX-LINES
               PERFORM 7100-PRINT-HEADINGS
           END-IF
           WRITE REPORT-REC FROM RP-DETAIL AFTER ADVANCING 1 LINE
           PERFORM 7200-CHECK-REPORT
           ADD 1 TO WS-LINE-COUNT.

      *----------------------------------------------------------------
      * START A NEW PAGE WITH HEADINGS
      *----------------------------------------------------------------
       7100-PRINT-HEADINGS.
           ADD 1              TO WS-PAGE-COUNT
           MOVE WS-PAGE-COUNT TO RP-PAGE
           WRITE REPORT-REC FROM RP-HEAD1 AFTER ADVANCING NEW-PAGE
           PERFORM 7200-CHECK-REPORT
           WRITE REPORT-REC FROM RP-HEAD2 AFTER ADVANCING 2 LINES
           PERFORM 7200-CHECK-REPORT
           WRITE REPORT-REC FROM RP-HEAD3 AFTER ADVANCING 2 LINES
           PERFORM 7200-CHECK-REPORT
           MOVE 5 TO WS-LINE-COUNT.

      *----------------------------------------------------------------
      * STOP IF A REPORT WRITE FAILED
      *----------------------------------------------------------------
       7200-CHECK-REPORT.
           IF WS-FS-RPT NOT = '00'
               MOVE 'WRITE RPTOUT'  TO WS-ERR-ACTION
               MOVE WS-FS-RPT       TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF.

      *================================================================
      * READ THE NEXT INPUT RECORD AND CHECK THE FILE STATUS
      *================================================================
       8000-READ-INPUT.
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
                   PERFORM 9999-ABEND
           END-EVALUATE.

      *================================================================
      * FATAL I/O ERROR: SHOW DETAILS, CLOSE FILES, RC 16
      * CLOSE ON A FILE THAT IS NOT OPEN GIVES STATUS '42', NO ABEND
      *================================================================
       9999-ABEND.
           DISPLAY '*** CUSTIO TERMINATED ***'
           DISPLAY '*** ACTION      : ' WS-ERR-ACTION
           DISPLAY '*** FILE STATUS : ' WS-ERR-STATUS
           DISPLAY '*** RECORD NO   : ' WS-READ-COUNT
           CLOSE CUST-IN
                 CUST-OUT
                 REPORT-FILE
           MOVE 16 TO RETURN-CODE
           STOP RUN.
