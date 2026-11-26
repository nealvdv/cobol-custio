       IDENTIFICATION DIVISION.
      *========================*
       PROGRAM-ID.    CUSTVSAM.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : CUSTVSAM (BATCH, VSAM KSDS, DYNAMIC ACCESS)
      * PURPOSE   : MAINTAIN THE CUSTOMER KSDS WITH A TRANSACTION FILE
      *             AND LIST THE FILE AT THE END WITH A BROWSE
      *
      * INPUT     : TRANSIN  - TRANSACTIONS, RECFM=FB, LRECL=80
      * IN/OUT    : CUSTKSDS - VSAM KSDS, KEY = CUSTOMER NO (POS 1-6)
      *
      * TRANSACTIONS (COLUMN 1)
      *   A = ADD     : WRITE A NEW RECORD     (STATUS 22 = EXISTS)
      *   U = UPDATE  : READ + REWRITE         (STATUS 23 = NOT FOUND)
      *   D = DELETE  : DELETE BY KEY          (STATUS 23 = NOT FOUND)
      *   R = READ    : READ AND SHOW          (STATUS 23 = NOT FOUND)
      *
      * RETURN-CODE  0 = ALL TRANSACTIONS DONE
      *              4 = ONE OR MORE TRANSACTIONS REJECTED
      *             16 = I/O ERROR, PROCESSING STOPPED
      *
      * NOTES     : ACCESS MODE DYNAMIC ALLOWS RANDOM ACCESS BY KEY
      *             (READ, WRITE, REWRITE, DELETE) AND SEQUENTIAL
      *             ACCESS (START + READ NEXT) IN THE SAME PROGRAM.
      *             STATUS 22 AND 23 ARE BUSINESS ERRORS HERE (THE
      *             TRANSACTION IS REJECTED), EVERY OTHER NON-ZERO
      *             STATUS STOPS THE PROGRAM.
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
       INPUT-OUTPUT SECTION.
      *---------------------*
       FILE-CONTROL.
           SELECT TRANS-IN    ASSIGN TO TRANSIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FS-TRANS.
           SELECT CUST-KSDS   ASSIGN TO CUSTKSDS
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS KS-CUST-NO
                  FILE STATUS  IS WS-FS-KSDS.

       DATA DIVISION.
      *==============*
       FILE SECTION.
      *-------------*
       FD  TRANS-IN
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS.
       01  TRANS-IN-REC                PIC X(80).

      * VSAM: NO RECORDING MODE OR BLOCK CONTAINS (VSAM ITSELF DECIDES)
       FD  CUST-KSDS.
       01  KSDS-REC.
           05  KS-CUST-NO              PIC X(6).
           05  KS-NAME                 PIC X(30).
           05  KS-BALANCE              PIC S9(7)V99   COMP-3.
           05  KS-STATUS               PIC X.
           05  KS-LAST-CHANGE          PIC X(8).
           05  FILLER                  PIC X(30).

       WORKING-STORAGE SECTION.
      *------------------------*
      *----------------------------------------------------------------
      * FILE STATUS
      *----------------------------------------------------------------
       77  WS-FS-TRANS                 PIC XX         VALUE SPACES.
       77  WS-FS-KSDS                  PIC XX         VALUE SPACES.

      *----------------------------------------------------------------
      * SWITCHES ('Y' = YES, 'N' = NO)
      *----------------------------------------------------------------
       77  WS-EOF-TRANS-SW             PIC X          VALUE 'N'.
       77  WS-EOF-KSDS-SW              PIC X          VALUE 'N'.

      *----------------------------------------------------------------
      * COUNTERS
      *----------------------------------------------------------------
       77  WS-TRANS-COUNT              PIC 9(7)       COMP-3 VALUE 0.
       77  WS-ADD-COUNT                PIC 9(7)       COMP-3 VALUE 0.
       77  WS-UPDATE-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-DELETE-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-READ-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-REJECT-COUNT             PIC 9(7)       COMP-3 VALUE 0.
       77  WS-LIST-COUNT               PIC 9(7)       COMP-3 VALUE 0.

      *----------------------------------------------------------------
      * WORK AND ERROR FIELDS
      *----------------------------------------------------------------
       77  WS-TODAY                    PIC X(8)       VALUE SPACES.
       77  WS-ERR-ACTION               PIC X(20)      VALUE SPACES.
       77  WS-ERR-STATUS               PIC XX         VALUE SPACES.
       77  WS-REASON                   PIC X(40)      VALUE SPACES.
       77  WS-DISP-COUNT               PIC Z,ZZZ,ZZ9.
       77  WS-DISP-BALANCE             PIC -Z,ZZZ,ZZ9.99.

      *----------------------------------------------------------------
      * TRANSACTION RECORD (80 BYTES)
      *----------------------------------------------------------------
       01  WS-TRANS.
           05  TR-ACTION               PIC X.
           05  TR-CUST-NO              PIC X(6).
           05  TR-NAME                 PIC X(30).
           05  TR-BALANCE              PIC S9(7)V99
                                       SIGN LEADING SEPARATE.
           05  TR-STATUS               PIC X.
           05  FILLER                  PIC X(32).

       PROCEDURE DIVISION.
      *===================*
       0000-MAIN.
      *----------*
      * MAIN CONTROL
           PERFORM 1000-INITIALIZE
           PERFORM 2000-PROCESS
               UNTIL WS-EOF-TRANS-SW = 'Y'
           PERFORM 5000-LIST-ALL
           PERFORM 9000-TERMINATE
           GOBACK.

       1000-INITIALIZE.
      *----------------*
      * OPEN BOTH FILES (KSDS IN I-O), READ THE FIRST TRANSACTION
           OPEN INPUT TRANS-IN
           IF WS-FS-TRANS NOT = '00'
               MOVE 'OPEN TRANSIN'   TO WS-ERR-ACTION
               MOVE WS-FS-TRANS      TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

      *    '97' = OPEN OK AFTER AN IMPLICIT VERIFY (VSAM)
           OPEN I-O CUST-KSDS
           IF WS-FS-KSDS NOT = '00'
              AND WS-FS-KSDS NOT = '97'
               MOVE 'OPEN CUSTKSDS'  TO WS-ERR-ACTION
               MOVE WS-FS-KSDS       TO WS-ERR-STATUS
               PERFORM 9999-ABEND
           END-IF

           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-TODAY
           PERFORM 8000-READ-TRANS.

       2000-PROCESS.
      *-------------*
      * ONE TRANSACTION, THEN READ THE NEXT ONE
           MOVE SPACES TO WS-REASON
           EVALUATE TR-ACTION
               WHEN 'A'
                   PERFORM 2100-ADD
               WHEN 'U'
                   PERFORM 2200-UPDATE
               WHEN 'D'
                   PERFORM 2300-DELETE
               WHEN 'R'
                   PERFORM 2400-READ
               WHEN OTHER
                   MOVE 'UNKNOWN ACTION' TO WS-REASON
           END-EVALUATE

           IF WS-REASON NOT = SPACES
               ADD 1 TO WS-REJECT-COUNT
               DISPLAY 'REJECTED ' TR-ACTION ' ' TR-CUST-NO
                       ' : ' WS-REASON
           END-IF
           PERFORM 8000-READ-TRANS.

       2100-ADD.
      *---------*
      * WRITE A NEW RECORD; STATUS 22 = KEY ALREADY EXISTS
           IF TR-BALANCE NOT NUMERIC
               MOVE 'BALANCE NOT NUMERIC' TO WS-REASON
           ELSE
               MOVE SPACES        TO KSDS-REC
               MOVE TR-CUST-NO    TO KS-CUST-NO
               MOVE TR-NAME       TO KS-NAME
               MOVE TR-BALANCE    TO KS-BALANCE
               MOVE TR-STATUS     TO KS-STATUS
               MOVE WS-TODAY      TO KS-LAST-CHANGE
               WRITE KSDS-REC
               EVALUATE WS-FS-KSDS
                   WHEN '00'
                       ADD 1 TO WS-ADD-COUNT
                       DISPLAY 'ADDED    ' TR-CUST-NO
                   WHEN '22'
                       MOVE 'ADD: CUSTOMER ALREADY EXISTS'
                         TO WS-REASON
                   WHEN OTHER
                       MOVE 'WRITE CUSTKSDS' TO WS-ERR-ACTION
                       MOVE WS-FS-KSDS       TO WS-ERR-STATUS
                       PERFORM 9999-ABEND
               END-EVALUATE
           END-IF.

       2200-UPDATE.
      *------------*
      * READ BY KEY, CHANGE THE FILLED-IN FIELDS, REWRITE
           MOVE TR-CUST-NO TO KS-CUST-NO
           READ CUST-KSDS
               KEY IS KS-CUST-NO
           END-READ
           EVALUATE WS-FS-KSDS
               WHEN '00'
                   CONTINUE
               WHEN '23'
                   MOVE 'UPDATE: CUSTOMER NOT FOUND' TO WS-REASON
               WHEN OTHER
                   MOVE 'READ CUSTKSDS'  TO WS-ERR-ACTION
                   MOVE WS-FS-KSDS       TO WS-ERR-STATUS
                   PERFORM 9999-ABEND
           END-EVALUATE

           IF WS-REASON = SPACES
               IF TR-NAME NOT = SPACES
                   MOVE TR-NAME       TO KS-NAME
               END-IF
               IF TR-BALANCE NUMERIC
                   MOVE TR-BALANCE    TO KS-BALANCE
               END-IF
               IF TR-STATUS NOT = SPACE
                   MOVE TR-STATUS     TO KS-STATUS
               END-IF
               MOVE WS-TODAY          TO KS-LAST-CHANGE
               REWRITE KSDS-REC
               IF WS-FS-KSDS NOT = '00'
                   MOVE 'REWRITE CUSTKSDS' TO WS-ERR-ACTION
                   MOVE WS-FS-KSDS         TO WS-ERR-STATUS
                   PERFORM 9999-ABEND
               END-IF
               ADD 1 TO WS-UPDATE-COUNT
               DISPLAY 'UPDATED  ' TR-CUST-NO
           END-IF.

       2300-DELETE.
      *------------*
      * DELETE BY KEY (DYNAMIC ACCESS NEEDS NO READ FIRST)
           MOVE TR-CUST-NO TO KS-CUST-NO
           DELETE CUST-KSDS RECORD
           END-DELETE
           EVALUATE WS-FS-KSDS
               WHEN '00'
                   ADD 1 TO WS-DELETE-COUNT
                   DISPLAY 'DELETED  ' TR-CUST-NO
               WHEN '23'
                   MOVE 'DELETE: CUSTOMER NOT FOUND' TO WS-REASON
               WHEN OTHER
                   MOVE 'DELETE CUSTKSDS' TO WS-ERR-ACTION
                   MOVE WS-FS-KSDS        TO WS-ERR-STATUS
                   PERFORM 9999-ABEND
           END-EVALUATE.

       2400-READ.
      *----------*
      * RANDOM READ BY KEY AND SHOW THE RECORD
           MOVE TR-CUST-NO TO KS-CUST-NO
           READ CUST-KSDS
               KEY IS KS-CUST-NO
           END-READ
           EVALUATE WS-FS-KSDS
               WHEN '00'
                   ADD 1 TO WS-READ-COUNT
                   PERFORM 7000-SHOW-RECORD
               WHEN '23'
                   MOVE 'READ: CUSTOMER NOT FOUND' TO WS-REASON
               WHEN OTHER
                   MOVE 'READ CUSTKSDS'  TO WS-ERR-ACTION
                   MOVE WS-FS-KSDS       TO WS-ERR-STATUS
                   PERFORM 9999-ABEND
           END-EVALUATE.

       5000-LIST-ALL.
      *--------------*
      * BROWSE: POSITION AT THE LOWEST KEY, THEN READ NEXT UNTIL '10'
           DISPLAY ' '
           DISPLAY 'ALL CUSTOMERS AFTER THE UPDATES'
           MOVE LOW-VALUES TO KS-CUST-NO
           START CUST-KSDS
               KEY IS NOT LESS THAN KS-CUST-NO
           END-START
           EVALUATE WS-FS-KSDS
               WHEN '00'
                   MOVE 'N' TO WS-EOF-KSDS-SW
               WHEN '23'
                   MOVE 'Y' TO WS-EOF-KSDS-SW
                   DISPLAY '(FILE IS EMPTY)'
               WHEN OTHER
                   MOVE 'START CUSTKSDS' TO WS-ERR-ACTION
                   MOVE WS-FS-KSDS       TO WS-ERR-STATUS
                   PERFORM 9999-ABEND
           END-EVALUATE

           PERFORM UNTIL WS-EOF-KSDS-SW = 'Y'
               READ CUST-KSDS NEXT RECORD
               END-READ
               EVALUATE WS-FS-KSDS
                   WHEN '00'
                       ADD 1 TO WS-LIST-COUNT
                       PERFORM 7000-SHOW-RECORD
                   WHEN '10'
                       MOVE 'Y' TO WS-EOF-KSDS-SW
                   WHEN OTHER
                       MOVE 'READ NEXT CUSTKSDS' TO WS-ERR-ACTION
                       MOVE WS-FS-KSDS           TO WS-ERR-STATUS
                       PERFORM 9999-ABEND
               END-EVALUATE
           END-PERFORM.

       7000-SHOW-RECORD.
      *-----------------*
      * ONE RECORD ON SYSOUT
           MOVE KS-BALANCE TO WS-DISP-BALANCE
           DISPLAY '  ' KS-CUST-NO '  ' KS-NAME '  ' WS-DISP-BALANCE
                   '  ' KS-STATUS '  ' KS-LAST-CHANGE.

       8000-READ-TRANS.
      *----------------*
      * NEXT TRANSACTION
           READ TRANS-IN INTO WS-TRANS
               AT END
                   MOVE 'Y' TO WS-EOF-TRANS-SW
           END-READ
           EVALUATE WS-FS-TRANS
               WHEN '00'
                   ADD 1 TO WS-TRANS-COUNT
               WHEN '10'
                   CONTINUE
               WHEN OTHER
                   MOVE 'READ TRANSIN'  TO WS-ERR-ACTION
                   MOVE WS-FS-TRANS     TO WS-ERR-STATUS
                   PERFORM 9999-ABEND
           END-EVALUATE.

       9000-TERMINATE.
      *---------------*
      * CLOSE, TOTALS, RETURN CODE
           CLOSE TRANS-IN
                 CUST-KSDS

           DISPLAY ' '
           MOVE WS-TRANS-COUNT  TO WS-DISP-COUNT
           DISPLAY 'TRANSACTIONS READ : ' WS-DISP-COUNT
           MOVE WS-ADD-COUNT    TO WS-DISP-COUNT
           DISPLAY 'ADDED             : ' WS-DISP-COUNT
           MOVE WS-UPDATE-COUNT TO WS-DISP-COUNT
           DISPLAY 'UPDATED           : ' WS-DISP-COUNT
           MOVE WS-DELETE-COUNT TO WS-DISP-COUNT
           DISPLAY 'DELETED           : ' WS-DISP-COUNT
           MOVE WS-READ-COUNT   TO WS-DISP-COUNT
           DISPLAY 'READ              : ' WS-DISP-COUNT
           MOVE WS-REJECT-COUNT TO WS-DISP-COUNT
           DISPLAY 'REJECTED          : ' WS-DISP-COUNT
           MOVE WS-LIST-COUNT   TO WS-DISP-COUNT
           DISPLAY 'RECORDS IN FILE   : ' WS-DISP-COUNT

           IF WS-REJECT-COUNT > 0
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF.

       9999-ABEND.
      *-----------*
      * FATAL I/O ERROR: SHOW DETAILS, CLOSE FILES, RC 16
           DISPLAY '*** CUSTVSAM TERMINATED ***'
           DISPLAY '*** ACTION      : ' WS-ERR-ACTION
           DISPLAY '*** FILE STATUS : ' WS-ERR-STATUS
           DISPLAY '*** TRANSACTION : ' WS-TRANS-COUNT
           CLOSE TRANS-IN
                 CUST-KSDS
           MOVE 16 TO RETURN-CODE
           STOP RUN.
