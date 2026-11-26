       IDENTIFICATION DIVISION.
      *========================*
       PROGRAM-ID.    CUSTSORT.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : CUSTSORT (BATCH, INTERNAL SORT, CONTROL BREAK)
      * PURPOSE   : SORT THE VALID CUSTOMERS BY STATUS AND BY BALANCE
      *             (HIGHEST FIRST) AND PRINT A REPORT WITH A SUBTOTAL
      *             PER STATUS AND A GRAND TOTAL
      *
      * INPUT     : CUSTIN   - CUSTOMER FILE, RECFM=FB, LRECL=80
      *                        (SAME LAYOUT AS FOR CUSTIO)
      * OUTPUT    : RPTOUT   - REPORT, RECFM=FBA, LRECL=133
      * WORK      : SORTWK01-03 (DFSORT WORK FILES, SEE JCL)
      *
      * DESIGN
      * - INPUT PROCEDURE : READ CUSTIN, KEEP ONLY VALID RECORDS AND
      *                     RELEASE THEM TO THE SORT (FILTER BEFORE
      *                     SORTING = LESS TO SORT)
      * - OUTPUT PROCEDURE: RETURN THE SORTED RECORDS AND PRINT THEM
      *                     WITH A CONTROL BREAK ON THE STATUS
      * - SORT-RETURN IS CHECKED AFTER THE SORT (0 = OK)
      *
      * RETURN-CODE  0 = OK, 4 = RECORDS SKIPPED, 16 = SORT OR I/O ERROR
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
       SPECIAL-NAMES.
           C01 IS NEW-PAGE.
       INPUT-OUTPUT SECTION.
      *---------------------*
       FILE-CONTROL.
           SELECT CUST-IN     ASSIGN TO CUSTIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS-IN.
           SELECT REPORT-FILE ASSIGN TO RPTOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS-RPT.
           SELECT SORT-WORK   ASSIGN TO SORTWK01.

       DATA DIVISION.
      *==============*
       FILE SECTION.
      *-------------*
       FD  CUST-IN
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  CUST-IN-REC                 PIC X(80).

       FD  REPORT-FILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  REPORT-REC                  PIC X(132).

      * SD = SORT DESCRIPTION: THE RECORD THE SORT WORKS WITH
       SD  SORT-WORK.
       01  SORT-REC.
           05  SR-STATUS               PIC X.
           05  SR-BALANCE              PIC S9(7)V99   COMP-3.
           05  SR-CUST-NO              PIC X(6).
           05  SR-NAME                 PIC X(30).

       WORKING-STORAGE SECTION.
      *------------------------*
      *----------------------------------------------------------------
      * FILE STATUS
      *----------------------------------------------------------------
       77  WS-FS-IN                    PIC XX         VALUE SPACES.
       77  WS-FS-RPT                   PIC XX         VALUE SPACES.

      *----------------------------------------------------------------
      * SWITCHES ('Y' = YES, 'N' = NO)
      *----------------------------------------------------------------
       77  WS-EOF-IN-SW                PIC X          VALUE 'N'.
       77  WS-EOF-SORT-SW              PIC X          VALUE 'N'.
       77  WS-FIRST-SW                 PIC X          VALUE 'Y'.

      *----------------------------------------------------------------
      * CONTROL BREAK: STATUS OF THE GROUP BEING PRINTED
      *----------------------------------------------------------------
       77  WS-PREV-STATUS              PIC X          VALUE SPACE.

      *----------------------------------------------------------------
      * COUNTERS AND TOTALS
      *----------------------------------------------------------------
       77  WS-READ-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-RELEASE-COUNT            PIC 9(7)       COMP-3 VALUE 0.
       77  WS-SKIP-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-GROUP-COUNT              PIC 9(7)       COMP-3 VALUE 0.
       77  WS-GROUP-BALANCE            PIC S9(11)V99  COMP-3 VALUE 0.
       77  WS-GRAND-COUNT              PIC 9(7)       COMP-3 VALUE 0.
       77  WS-GRAND-BALANCE            PIC S9(11)V99  COMP-3 VALUE 0.
       77  WS-PAGE-COUNT               PIC 9(4)       COMP-3 VALUE 0.
       77  WS-LINE-COUNT               PIC 9(3)       COMP-3 VALUE 99.
       77  WS-MAX-LINES                PIC 9(3)       COMP-3 VALUE 55.

      *----------------------------------------------------------------
      * ERROR FIELDS
      *----------------------------------------------------------------
       77  WS-ERR-ACTION               PIC X(20)      VALUE SPACES.
       77  WS-ERR-STATUS               PIC XX         VALUE SPACES.
       77  WS-DISP-COUNT               PIC Z,ZZZ,ZZ9.

      *----------------------------------------------------------------
      * CUSTOMER INPUT RECORD (80 BYTES)
      *----------------------------------------------------------------
       01  WS-CUSTOMER.
           05  CU-CUST-NO              PIC X(6).
           05  CU-NAME                 PIC X(30).
           05  CU-BALANCE              PIC S9(7)V99
                                       SIGN LEADING SEPARATE.
           05  CU-STATUS               PIC X.
           05  CU-DATE                 PIC X(8).
           05  FILLER                  PIC X(25).

      *----------------------------------------------------------------
      * REPORT LINES (132 BYTES EACH)
      *----------------------------------------------------------------
       01  RP-HEAD1.
           05  FILLER                  PIC X(20)  VALUE 'CUSTSORT'.
           05  FILLER                  PIC X(40)
               VALUE 'CUSTOMERS BY STATUS AND BALANCE'.
           05  FILLER                  PIC X(7)   VALUE 'PAGE   '.
           05  RP-PAGE                 PIC ZZZ9.
           05  FILLER                  PIC X(61)  VALUE SPACES.

       01  RP-HEAD2.
           05  FILLER                  PIC X(8)   VALUE 'STATUS'.
           05  FILLER                  PIC X(10)  VALUE 'CUST NO'.
           05  FILLER                  PIC X(32)  VALUE 'NAME'.
           05  FILLER                  PIC X(82)  VALUE '     BALANCE'.

       01  RP-DETAIL.
           05  FILLER                  PIC X(3)   VALUE SPACES.
           05  RP-STATUS               PIC X.
           05  FILLER                  PIC X(4)   VALUE SPACES.
           05  RP-CUST-NO              PIC X(6).
           05  FILLER                  PIC X(4)   VALUE SPACES.
           05  RP-NAME                 PIC X(30).
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  RP-BALANCE              PIC -Z,ZZZ,ZZ9.99.
           05  FILLER                  PIC X(69)  VALUE SPACES.

       01  RP-TOTAL.
           05  FILLER                  PIC X(8)   VALUE SPACES.
           05  RP-TOT-TEXT             PIC X(20).
           05  RP-TOT-COUNT            PIC Z,ZZZ,ZZ9.
           05  FILLER                  PIC X(13)  VALUE SPACES.
           05  RP-TOT-BALANCE          PIC -ZZ,ZZZ,ZZZ,ZZ9.99.
           05  FILLER                  PIC X(64)  VALUE SPACES.

       PROCEDURE DIVISION.
      *===================*
       0000-MAIN.
      *----------*
      * THE SORT DRIVES EVERYTHING: INPUT PROCEDURE, SORT, OUTPUT PROC.
           SORT SORT-WORK
               ON ASCENDING  KEY SR-STATUS
               ON DESCENDING KEY SR-BALANCE
               INPUT  PROCEDURE IS 1000-INPUT-PROCEDURE
               OUTPUT PROCEDURE IS 2000-OUTPUT-PROCEDURE

           IF SORT-RETURN NOT = 0
               MOVE 'SORT'      TO WS-ERR-ACTION
               MOVE SPACES      TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

           PERFORM 9000-TERMINATE
           GOBACK.

       1000-INPUT-PROCEDURE.
      *---------------------*
      * READ CUSTIN, RELEASE EVERY VALID RECORD TO THE SORT
           OPEN INPUT CUST-IN
           IF WS-FS-IN NOT = '00'
               MOVE 'OPEN CUSTIN' TO WS-ERR-ACTION
               MOVE WS-FS-IN      TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

           PERFORM 1100-READ-INPUT
           PERFORM UNTIL WS-EOF-IN-SW = 'Y'
               PERFORM 1200-RELEASE-IF-VALID
               PERFORM 1100-READ-INPUT
           END-PERFORM

           CLOSE CUST-IN.

       1100-READ-INPUT.
      *----------------*
      * NEXT INPUT RECORD
           READ CUST-IN INTO WS-CUSTOMER
               AT END
                   MOVE 'Y' TO WS-EOF-IN-SW
           END-READ
           EVALUATE WS-FS-IN
               WHEN '00'
                   ADD 1 TO WS-READ-COUNT
               WHEN '10'
                   CONTINUE
               WHEN OTHER
                   MOVE 'READ CUSTIN' TO WS-ERR-ACTION
                   MOVE WS-FS-IN      TO WS-ERR-STATUS
                   PERFORM 9999-ABEND
           END-EVALUATE.

       1200-RELEASE-IF-VALID.
      *----------------------*
      * ONLY NUMERIC CUSTOMER NO, NUMERIC BALANCE AND STATUS A, I OR B
           IF CU-CUST-NO NUMERIC
              AND CU-BALANCE NUMERIC
              AND (CU-STATUS = 'A' OR CU-STATUS = 'I'
                                   OR CU-STATUS = 'B')
               MOVE CU-STATUS   TO SR-STATUS
               MOVE CU-BALANCE  TO SR-BALANCE
               MOVE CU-CUST-NO  TO SR-CUST-NO
               MOVE CU-NAME     TO SR-NAME
               RELEASE SORT-REC
               ADD 1 TO WS-RELEASE-COUNT
           ELSE
               ADD 1 TO WS-SKIP-COUNT
           END-IF.

       2000-OUTPUT-PROCEDURE.
      *----------------------*
      * RETURN THE SORTED RECORDS AND PRINT THEM WITH CONTROL BREAKS
           OPEN OUTPUT REPORT-FILE
           IF WS-FS-RPT NOT = '00'
               MOVE 'OPEN RPTOUT' TO WS-ERR-ACTION
               MOVE WS-FS-RPT     TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

           PERFORM 2100-RETURN-SORTED
           PERFORM UNTIL WS-EOF-SORT-SW = 'Y'
               IF WS-FIRST-SW = 'Y'
                   MOVE SR-STATUS TO WS-PREV-STATUS
                   MOVE 'N'       TO WS-FIRST-SW
               END-IF
               IF SR-STATUS NOT = WS-PREV-STATUS
                   PERFORM 2300-STATUS-BREAK
               END-IF
               PERFORM 2200-PRINT-DETAIL
               PERFORM 2100-RETURN-SORTED
           END-PERFORM

      *    LAST GROUP (ONLY IF THERE WAS AT LEAST ONE RECORD)
           IF WS-FIRST-SW = 'N'
               PERFORM 2300-STATUS-BREAK
           END-IF
           PERFORM 2400-GRAND-TOTAL

           CLOSE REPORT-FILE.

       2100-RETURN-SORTED.
      *-------------------*
      * NEXT RECORD FROM THE SORT, IN SORTED ORDER
           RETURN SORT-WORK
               AT END
                   MOVE 'Y' TO WS-EOF-SORT-SW
           END-RETURN.

       2200-PRINT-DETAIL.
      *------------------*
      * ONE CUSTOMER LINE, ADD TO THE GROUP TOTALS
           IF WS-LINE-COUNT > WS-MAX-LINES
               PERFORM 2500-PRINT-HEADINGS
           END-IF
           MOVE SR-STATUS    TO RP-STATUS
           MOVE SR-CUST-NO   TO RP-CUST-NO
           MOVE SR-NAME      TO RP-NAME
           MOVE SR-BALANCE   TO RP-BALANCE
           WRITE REPORT-REC FROM RP-DETAIL AFTER ADVANCING 1 LINE
           PERFORM 2900-CHECK-REPORT
           ADD 1             TO WS-LINE-COUNT
                                WS-GROUP-COUNT
           ADD SR-BALANCE    TO WS-GROUP-BALANCE.

       2300-STATUS-BREAK.
      *------------------*
      * SUBTOTAL OF THE GROUP, ADD TO THE GRAND TOTAL, START A NEW GROUP
           MOVE SPACES           TO RP-TOT-TEXT
           STRING 'TOTAL STATUS ' WS-PREV-STATUS
                  DELIMITED BY SIZE
                  INTO RP-TOT-TEXT
           END-STRING
           MOVE WS-GROUP-COUNT   TO RP-TOT-COUNT
           MOVE WS-GROUP-BALANCE TO RP-TOT-BALANCE
           WRITE REPORT-REC FROM RP-TOTAL AFTER ADVANCING 2 LINES
           PERFORM 2900-CHECK-REPORT
           MOVE SPACES TO REPORT-REC
           WRITE REPORT-REC AFTER ADVANCING 1 LINE
           PERFORM 2900-CHECK-REPORT
           ADD 3 TO WS-LINE-COUNT

           ADD WS-GROUP-COUNT    TO WS-GRAND-COUNT
           ADD WS-GROUP-BALANCE  TO WS-GRAND-BALANCE
           MOVE ZERO             TO WS-GROUP-COUNT
                                    WS-GROUP-BALANCE
           MOVE SR-STATUS        TO WS-PREV-STATUS.

       2400-GRAND-TOTAL.
      *-----------------*
      * GRAND TOTAL AT THE END OF THE REPORT
           IF WS-PAGE-COUNT = 0
               PERFORM 2500-PRINT-HEADINGS
           END-IF
           MOVE 'GRAND TOTAL'    TO RP-TOT-TEXT
           MOVE WS-GRAND-COUNT   TO RP-TOT-COUNT
           MOVE WS-GRAND-BALANCE TO RP-TOT-BALANCE
           WRITE REPORT-REC FROM RP-TOTAL AFTER ADVANCING 2 LINES
           PERFORM 2900-CHECK-REPORT.

       2500-PRINT-HEADINGS.
      *--------------------*
      * NEW PAGE WITH HEADINGS
           ADD 1              TO WS-PAGE-COUNT
           MOVE WS-PAGE-COUNT TO RP-PAGE
           WRITE REPORT-REC FROM RP-HEAD1 AFTER ADVANCING NEW-PAGE
           PERFORM 2900-CHECK-REPORT
           WRITE REPORT-REC FROM RP-HEAD2 AFTER ADVANCING 2 LINES
           PERFORM 2900-CHECK-REPORT
           MOVE SPACES TO REPORT-REC
           WRITE REPORT-REC AFTER ADVANCING 1 LINE
           PERFORM 2900-CHECK-REPORT
           MOVE 4 TO WS-LINE-COUNT.

       2900-CHECK-REPORT.
      *------------------*
      * STOP IF A REPORT WRITE FAILED
           IF WS-FS-RPT NOT = '00'
               MOVE 'WRITE RPTOUT' TO WS-ERR-ACTION
               MOVE WS-FS-RPT      TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF.

       9000-TERMINATE.
      *---------------*
      * COUNTS ON SYSOUT, RETURN CODE
           MOVE WS-READ-COUNT    TO WS-DISP-COUNT
           DISPLAY 'CUSTSORT RECORDS READ    : ' WS-DISP-COUNT
           MOVE WS-RELEASE-COUNT TO WS-DISP-COUNT
           DISPLAY 'CUSTSORT RECORDS SORTED  : ' WS-DISP-COUNT
           MOVE WS-SKIP-COUNT    TO WS-DISP-COUNT
           DISPLAY 'CUSTSORT RECORDS SKIPPED : ' WS-DISP-COUNT

           IF WS-SKIP-COUNT > 0
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF.

       9999-ABEND.
      *-----------*
      * FATAL ERROR: SHOW DETAILS, STOP WITH RC 16
      * (MOVE 16 TO SORT-RETURN ENDS A RUNNING SORT EARLY)
           DISPLAY '*** CUSTSORT TERMINATED ***'
           DISPLAY '*** ACTION      : ' WS-ERR-ACTION
           DISPLAY '*** FILE STATUS : ' WS-ERR-STATUS
           DISPLAY '*** SORT-RETURN : ' SORT-RETURN
           MOVE 16 TO SORT-RETURN
           MOVE 16 TO RETURN-CODE
           STOP RUN.
