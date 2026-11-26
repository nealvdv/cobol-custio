       IDENTIFICATION DIVISION.
      *========================*
       PROGRAM-ID.    IMSCUST.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : IMSCUST  (IMS DL/I BATCH, READ ONLY)
      * PSB       : IMSCPSB  (PROCOPT=G ON DATABASE CUSTDBD)
      * PURPOSE   : WALK THROUGH THE IMS DATABASE CUSTDBD AND SHOW
      *             EVERY CUSTOMER WITH ITS ACCOUNTS AND THE TOTAL
      *             BALANCE PER CUSTOMER
      *
      * HIERARCHY : CUSTOMER  (ROOT, KEY CUSTNO)
      *               ACCOUNT (CHILD, KEY ACCTNO)
      *
      * DL/I CALLS: GN  - GET NEXT: NEXT CUSTOMER ROOT
      *             GNP - GET NEXT WITHIN PARENT: NEXT ACCOUNT OF THE
      *                   CURRENT CUSTOMER
      *             GU  - GET UNIQUE: ONE CUSTOMER BY KEY (QUALIFIED
      *                   SSA), USED AT THE START AS A DEMO
      *
      * STATUS    : '  ' = OK
      *   CODES     'GE' = SEGMENT NOT FOUND (GU) / NO MORE CHILDREN
      *                    UNDER THIS PARENT (GNP)
      *             'GB' = END OF DATABASE (GN)
      *             OTHER = ERROR: SHOW THE PCB AND STOP WITH RC 16
      *
      * RETURN-CODE  0 = OK, 16 = DL/I ERROR
      *
      * NOTES     : THE PCB MASKS IN THE LINKAGE SECTION MUST BE IN THE
      *             SAME ORDER AS THE PCBS IN THE PSB. CMPAT=YES IN THE
      *             PSB GIVES AN I/O PCB FIRST, ALSO IN BATCH.
      *             OLDER PROGRAMS USE ENTRY 'DLITCBL' USING ...; A
      *             PROCEDURE DIVISION USING ... DOES THE SAME.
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
      * DL/I FUNCTION CODES (4 BYTES, PADDED WITH SPACES)
      *----------------------------------------------------------------
       77  WS-FUNC-GU                  PIC X(4)       VALUE 'GU  '.
       77  WS-FUNC-GN                  PIC X(4)       VALUE 'GN  '.
       77  WS-FUNC-GNP                 PIC X(4)       VALUE 'GNP '.

      *----------------------------------------------------------------
      * SWITCHES ('Y' = YES, 'N' = NO)
      *----------------------------------------------------------------
       77  WS-END-OF-DB-SW             PIC X          VALUE 'N'.
       77  WS-END-OF-ACCT-SW           PIC X          VALUE 'N'.

      *----------------------------------------------------------------
      * COUNTERS AND TOTALS
      *----------------------------------------------------------------
       77  WS-CUST-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-ACCT-COUNT               PIC 9(7)       COMP-3 VALUE 0.
       77  WS-CUST-ACCT-COUNT          PIC 9(5)       COMP-3 VALUE 0.
       77  WS-CUST-TOTAL               PIC S9(11)V99  COMP-3 VALUE 0.
       77  WS-GRAND-TOTAL              PIC S9(13)V99  COMP-3 VALUE 0.

      *----------------------------------------------------------------
      * ERROR AND DISPLAY FIELDS
      *----------------------------------------------------------------
       77  WS-ERR-ACTION               PIC X(30)      VALUE SPACES.
       77  WS-DISP-COUNT               PIC Z,ZZZ,ZZ9.
       77  WS-DISP-AMOUNT              PIC -Z,ZZZ,ZZZ,ZZZ,ZZ9.99.

      *----------------------------------------------------------------
      * SEGMENT I/O AREAS (SAME LAYOUT AS IN THE DBD)
      *----------------------------------------------------------------
       01  WS-CUSTOMER-SEG.
           05  CS-CUST-NO              PIC X(6).
           05  CS-NAME                 PIC X(30).
           05  CS-STATUS               PIC X.
           05  FILLER                  PIC X(23).

       01  WS-ACCOUNT-SEG.
           05  AS-ACCT-NO              PIC X(10).
           05  AS-ACCT-TYPE            PIC X.
           05  AS-BALANCE              PIC S9(9)V99   COMP-3.
           05  AS-OPEN-DATE            PIC X(8).
           05  FILLER                  PIC X(15).

      *----------------------------------------------------------------
      * SEGMENT SEARCH ARGUMENTS (SSA)
      * UNQUALIFIED: SEGMENT NAME (8) + ONE SPACE
      * QUALIFIED  : NAME (8) + '(' + FIELD (8) + OPERATOR (2)
      *              + VALUE + ')'
      *----------------------------------------------------------------
       77  WS-SSA-CUSTOMER             PIC X(9)   VALUE 'CUSTOMER '.
       77  WS-SSA-ACCOUNT              PIC X(9)   VALUE 'ACCOUNT  '.

       01  WS-SSA-CUSTOMER-KEY.
           05  FILLER                  PIC X(8)   VALUE 'CUSTOMER'.
           05  FILLER                  PIC X      VALUE '('.
           05  FILLER                  PIC X(8)   VALUE 'CUSTNO  '.
           05  FILLER                  PIC X(2)   VALUE ' ='.
           05  SSA-CUST-NO             PIC X(6)   VALUE '000101'.
           05  FILLER                  PIC X      VALUE ')'.

      *----------------------------------------------------------------
      * OUTPUT LINES
      *----------------------------------------------------------------
       01  WS-CUST-LINE.
           05  FILLER                  PIC X(9)   VALUE 'CUSTOMER '.
           05  CL-CUST-NO              PIC X(6).
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  CL-NAME                 PIC X(30).
           05  FILLER                  PIC X(9)   VALUE '  STATUS '.
           05  CL-STATUS               PIC X.

       01  WS-ACCT-LINE.
           05  FILLER                  PIC X(6)   VALUE SPACES.
           05  AL-ACCT-NO              PIC X(10).
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  AL-ACCT-TYPE            PIC X.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  AL-BALANCE              PIC -ZZZ,ZZZ,ZZ9.99.
           05  FILLER                  PIC X(2)   VALUE SPACES.
           05  AL-OPEN-DATE            PIC X(8).

       LINKAGE SECTION.
      *----------------*
      *----------------------------------------------------------------
      * I/O PCB (FIRST, BECAUSE OF CMPAT=YES) - NOT USED IN BATCH
      *----------------------------------------------------------------
       01  IO-PCB.
           05  IO-LTERM                PIC X(8).
           05  FILLER                  PIC XX.
           05  IO-STATUS-CODE          PIC XX.
           05  FILLER                  PIC X(20).

      *----------------------------------------------------------------
      * DATABASE PCB MASK FOR CUSTDBD
      *----------------------------------------------------------------
       01  CUSTDB-PCB.
           05  PCB-DBD-NAME            PIC X(8).
           05  PCB-SEG-LEVEL           PIC XX.
           05  PCB-STATUS-CODE         PIC XX.
           05  PCB-PROC-OPTIONS        PIC X(4).
           05  FILLER                  PIC S9(5)      COMP.
           05  PCB-SEG-NAME            PIC X(8).
           05  PCB-KEY-FB-LEN          PIC S9(5)      COMP.
           05  PCB-NUM-SENS-SEGS       PIC S9(5)      COMP.
           05  PCB-KEY-FB-AREA         PIC X(16).

       PROCEDURE DIVISION USING IO-PCB CUSTDB-PCB.
      *===========================================*
       0000-MAIN.
      *----------*
      * MAIN CONTROL
           PERFORM 1000-GET-ONE-CUSTOMER
           PERFORM 2000-GET-NEXT-CUSTOMER
           PERFORM 3000-PROCESS-CUSTOMER
               UNTIL WS-END-OF-DB-SW = 'Y'
           PERFORM 9000-TERMINATE
           GOBACK.

       1000-GET-ONE-CUSTOMER.
      *----------------------*
      * DEMO OF GU WITH A QUALIFIED SSA: READ CUSTOMER 000101 DIRECTLY.
      * AFTERWARDS GN STARTS AGAIN FROM THE BEGINNING (SEE 2000).
           CALL 'CBLTDLI' USING WS-FUNC-GU
                                CUSTDB-PCB
                                WS-CUSTOMER-SEG
                                WS-SSA-CUSTOMER-KEY
           EVALUATE PCB-STATUS-CODE
               WHEN SPACES
                   DISPLAY 'GU CUSTOMER ' SSA-CUST-NO ' FOUND: '
                           CS-NAME
               WHEN 'GE'
                   DISPLAY 'GU CUSTOMER ' SSA-CUST-NO ' NOT FOUND'
               WHEN OTHER
                   MOVE 'GU CUSTOMER BY KEY' TO WS-ERR-ACTION
                   PERFORM 9900-DLI-ERROR
           END-EVALUATE
           DISPLAY ' '

      *    A GU WITHOUT SSA ON THE ROOT REPOSITIONS TO THE START
           CALL 'CBLTDLI' USING WS-FUNC-GU
                                CUSTDB-PCB
                                WS-CUSTOMER-SEG
                                WS-SSA-CUSTOMER
           EVALUATE PCB-STATUS-CODE
               WHEN SPACES
                   CONTINUE
               WHEN 'GE'
                   MOVE 'Y' TO WS-END-OF-DB-SW
               WHEN OTHER
                   MOVE 'GU FIRST CUSTOMER' TO WS-ERR-ACTION
                   PERFORM 9900-DLI-ERROR
           END-EVALUATE.

       2000-GET-NEXT-CUSTOMER.
      *-----------------------*
      * THE FIRST ROOT IS ALREADY IN THE I/O AREA AFTER THE GU IN 1000;
      * THIS PARAGRAPH ONLY COUNTS IT. LATER ROOTS COME FROM 3900.
           IF WS-END-OF-DB-SW = 'N'
               ADD 1 TO WS-CUST-COUNT
           END-IF.

       3000-PROCESS-CUSTOMER.
      *----------------------*
      * SHOW THE CUSTOMER, ALL ITS ACCOUNTS, ITS TOTAL; THEN NEXT ROOT
           MOVE CS-CUST-NO   TO CL-CUST-NO
           MOVE CS-NAME      TO CL-NAME
           MOVE CS-STATUS    TO CL-STATUS
           DISPLAY WS-CUST-LINE

           MOVE ZERO         TO WS-CUST-TOTAL
                                WS-CUST-ACCT-COUNT
           MOVE 'N'          TO WS-END-OF-ACCT-SW
           PERFORM 3100-GET-NEXT-ACCOUNT
           PERFORM UNTIL WS-END-OF-ACCT-SW = 'Y'
               PERFORM 3200-SHOW-ACCOUNT
               PERFORM 3100-GET-NEXT-ACCOUNT
           END-PERFORM

           MOVE WS-CUST-TOTAL TO WS-DISP-AMOUNT
           DISPLAY '      ACCOUNTS: ' WS-CUST-ACCT-COUNT
                   '  TOTAL: ' WS-DISP-AMOUNT
           DISPLAY ' '
           ADD WS-CUST-TOTAL TO WS-GRAND-TOTAL

           PERFORM 3900-GET-NEXT-ROOT.

       3100-GET-NEXT-ACCOUNT.
      *----------------------*
      * NEXT ACCOUNT UNDER THE CURRENT CUSTOMER; 'GE' = NO MORE
           CALL 'CBLTDLI' USING WS-FUNC-GNP
                                CUSTDB-PCB
                                WS-ACCOUNT-SEG
                                WS-SSA-ACCOUNT
           EVALUATE PCB-STATUS-CODE
               WHEN SPACES
                   ADD 1 TO WS-ACCT-COUNT
                            WS-CUST-ACCT-COUNT
               WHEN 'GE'
                   MOVE 'Y' TO WS-END-OF-ACCT-SW
               WHEN OTHER
                   MOVE 'GNP ACCOUNT' TO WS-ERR-ACTION
                   PERFORM 9900-DLI-ERROR
           END-EVALUATE.

       3200-SHOW-ACCOUNT.
      *------------------*
      * ONE ACCOUNT LINE, ADD THE BALANCE TO THE CUSTOMER TOTAL
           MOVE AS-ACCT-NO    TO AL-ACCT-NO
           MOVE AS-ACCT-TYPE  TO AL-ACCT-TYPE
           MOVE AS-BALANCE    TO AL-BALANCE
           MOVE AS-OPEN-DATE  TO AL-OPEN-DATE
           DISPLAY WS-ACCT-LINE
           ADD AS-BALANCE     TO WS-CUST-TOTAL.

       3900-GET-NEXT-ROOT.
      *-------------------*
      * NEXT CUSTOMER ROOT; 'GB' = END OF THE DATABASE
           CALL 'CBLTDLI' USING WS-FUNC-GN
                                CUSTDB-PCB
                                WS-CUSTOMER-SEG
                                WS-SSA-CUSTOMER
           EVALUATE PCB-STATUS-CODE
               WHEN SPACES
                   ADD 1 TO WS-CUST-COUNT
               WHEN 'GB'
                   MOVE 'Y' TO WS-END-OF-DB-SW
               WHEN OTHER
                   MOVE 'GN CUSTOMER' TO WS-ERR-ACTION
                   PERFORM 9900-DLI-ERROR
           END-EVALUATE.

       9000-TERMINATE.
      *---------------*
      * SHOW THE TOTALS
           MOVE WS-CUST-COUNT  TO WS-DISP-COUNT
           DISPLAY 'CUSTOMERS     : ' WS-DISP-COUNT
           MOVE WS-ACCT-COUNT  TO WS-DISP-COUNT
           DISPLAY 'ACCOUNTS      : ' WS-DISP-COUNT
           MOVE WS-GRAND-TOTAL TO WS-DISP-AMOUNT
           DISPLAY 'TOTAL BALANCE : ' WS-DISP-AMOUNT
           MOVE 0 TO RETURN-CODE.

       9900-DLI-ERROR.
      *---------------*
      * UNEXPECTED STATUS CODE: SHOW THE PCB AND STOP WITH RC 16
           DISPLAY '*** IMSCUST DL/I ERROR ***'
           DISPLAY '*** ACTION      : ' WS-ERR-ACTION
           DISPLAY '*** STATUS CODE : ' PCB-STATUS-CODE
           DISPLAY '*** DBD         : ' PCB-DBD-NAME
           DISPLAY '*** SEGMENT     : ' PCB-SEG-NAME
           DISPLAY '*** LEVEL       : ' PCB-SEG-LEVEL
           DISPLAY '*** KEY FEEDBACK: ' PCB-KEY-FB-AREA
           MOVE 16 TO RETURN-CODE
           GOBACK.
