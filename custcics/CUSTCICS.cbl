       IDENTIFICATION DIVISION.
      *========================*
       PROGRAM-ID.    CUSTCICS.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : CUSTCICS
      * TRANSID   : CUST
      * MAPSET    : CUSTMS (MAP CUSTMAP)
      * PURPOSE   : ONLINE INQUIRY AND UPDATE OF ONE CUSTOMER IN THE
      *             DB2 TABLE CUSTOMER (SAME TABLE AS CUSTDB2)
      *
      * KEYS      : ENTER = SHOW THE CUSTOMER WITH THE GIVEN NUMBER
      *             PF5   = SAVE THE CHANGED NAME AND/OR STATUS
      *             PF3   = END THE SESSION (CLEAR DOES THE SAME)
      *
      * DESIGN
      * - PSEUDO-CONVERSATIONAL: THE TASK ENDS AFTER EVERY SCREEN WITH
      *   RETURN TRANSID(EIBTRNID). WHAT MUST SURVIVE BETWEEN TWO
      *   SCREENS IS KEPT IN THE COMMAREA.
      * - EVERY EXEC CICS USES RESP(); THE RESULT IS CHECKED WITH
      *   DFHRESP(...). AN UNEXPECTED RESP ENDS THE TASK WITH ABEND
      *   CODE CUS1, A WRONG COMMAREA WITH CUS2.
      * - SQLCODE IS CHECKED AFTER EVERY SQL STATEMENT. ON AN ERROR
      *   THE WORK IS ROLLED BACK WITH SYNCPOINT ROLLBACK AND THE
      *   SQLCODE IS SHOWN ON THE MESSAGE LINE.
      * - OPTIMISTIC LOCKING: THE UPDATE ONLY SUCCEEDS WHEN LAST_UPD
      *   IS STILL THE VALUE THAT WAS READ. OTHERWISE SOMEBODY ELSE
      *   CHANGED THE ROW IN THE MEANTIME AND THE USER IS WARNED.
      * - ALL MAP FIELDS ARE SENT WITH THE MDT ON (FSET), SO THEY COME
      *   BACK ON EVERY RECEIVE, CHANGED OR NOT.
      * - STANDALONE ITEMS ARE LEVEL 77. NO 88-LEVELS ARE USED.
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
      * CICS RESPONSE CODES
      *----------------------------------------------------------------
       77  WS-RESP                     PIC S9(8)      COMP   VALUE 0.
       77  WS-RESP2                    PIC S9(8)      COMP   VALUE 0.

      *----------------------------------------------------------------
      * SWITCHES AND CONTROL FIELDS
      *   WS-VALID-SW     : 'Y' = INPUT OK, 'N' = ERROR FOUND
      *   WS-CURSOR-FIELD : 'C' = CUSTOMER NO, 'N' = NAME, 'S' = STATUS
      *----------------------------------------------------------------
       77  WS-VALID-SW                 PIC X          VALUE 'Y'.
       77  WS-CURSOR-FIELD             PIC X          VALUE 'C'.

      *----------------------------------------------------------------
      * WORK FIELDS
      *----------------------------------------------------------------
       77  WS-MSG                      PIC X(79)      VALUE SPACES.
       77  WS-ABSTIME                  PIC S9(15)     COMP-3 VALUE 0.
       77  WS-TODAY                    PIC X(10)      VALUE SPACES.
       77  WS-CUST-NO-NUM              PIC 9(6)       VALUE 0.
       77  WS-TRAIL-SPACES             PIC 9(4)       COMP   VALUE 0.
       77  WS-DISP-BALANCE             PIC -Z,ZZZ,ZZ9.99.
       77  WS-SQLCODE-DISP             PIC -9(9).
       77  WS-END-MSG                  PIC X(30)
                                       VALUE 'CUSTCICS SESSION ENDED'.

      *----------------------------------------------------------------
      * SQL HOST VARIABLES OUTSIDE THE TABLE STRUCTURE
      *----------------------------------------------------------------
       77  HV-CLOSE-DATE-IND           PIC S9(4)      COMP-5 VALUE 0.

      *----------------------------------------------------------------
      * COMMAREA: KEPT BETWEEN TWO SCREENS (33 BYTES)
      *   CA-STATE : 'I' = A CUSTOMER IS SHOWN, 'N' = NONE
      *----------------------------------------------------------------
       01  WS-COMMAREA.
           05  CA-STATE                PIC X          VALUE 'N'.
           05  CA-CUST-NO              PIC 9(6)       VALUE 0.
           05  CA-LAST-UPD             PIC X(26)      VALUE SPACES.

      *----------------------------------------------------------------
      * SYMBOLIC MAP, ATTENTION KEYS AND ATTRIBUTE BYTES
      *----------------------------------------------------------------
           COPY CUSTMS.
           COPY DFHAID.
           COPY DFHBMSCA.

      *----------------------------------------------------------------
      * SQL COMMUNICATION AREA
      *----------------------------------------------------------------
           EXEC SQL
               INCLUDE SQLCA
           END-EXEC.

      *----------------------------------------------------------------
      * TABLE DECLARATION AND HOST STRUCTURE (DCLGEN LAYOUT)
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

       LINKAGE SECTION.
      *----------------*
       01  DFHCOMMAREA                 PIC X(33).

       PROCEDURE DIVISION.
      *===================*
       0000-MAIN.
      *----------*
      * FIRST TIME: EMPTY SCREEN. AFTERWARDS: ACT ON THE KEY PRESSED.
           EVALUATE TRUE
               WHEN EIBCALEN = 0
                   PERFORM 1000-FIRST-TIME
               WHEN EIBCALEN NOT = LENGTH OF WS-COMMAREA
                   EXEC CICS
                       ABEND ABCODE('CUS2')
                   END-EXEC
               WHEN OTHER
                   MOVE DFHCOMMAREA TO WS-COMMAREA
                   EVALUATE TRUE
                       WHEN EIBAID = DFHPF3
                         OR EIBAID = DFHCLEAR
                           PERFORM 9000-END-SESSION
                       WHEN EIBAID = DFHENTER
                           PERFORM 2000-INQUIRE
                       WHEN EIBAID = DFHPF5
                           PERFORM 3000-UPDATE
                       WHEN OTHER
                           PERFORM 4000-INVALID-KEY
                   END-EVALUATE
           END-EVALUATE

           PERFORM 8900-RETURN-TRANSID.

       1000-FIRST-TIME.
      *----------------*
      * SEND AN EMPTY SCREEN
           MOVE LOW-VALUES TO CUSTMAPO
           MOVE 'N'        TO CA-STATE
           MOVE ZERO       TO CA-CUST-NO
           MOVE SPACES     TO CA-LAST-UPD
           MOVE 'TYPE A CUSTOMER NUMBER AND PRESS ENTER' TO WS-MSG
           MOVE 'C'        TO WS-CURSOR-FIELD
           PERFORM 8000-SEND-MAP.

       2000-INQUIRE.
      *-------------*
      * ENTER: READ THE CUSTOMER AND SHOW IT
           PERFORM 7000-RECEIVE-MAP
           IF WS-VALID-SW = 'Y'
               PERFORM 7100-CHECK-CUST-NO
           END-IF
           IF WS-VALID-SW = 'Y'
               PERFORM 6000-SELECT-CUSTOMER
           END-IF
           PERFORM 8000-SEND-MAP.

       3000-UPDATE.
      *------------*
      * PF5: CHECK THE INPUT, UPDATE THE ROW, SHOW THE NEW VALUES
           PERFORM 7000-RECEIVE-MAP
           IF WS-VALID-SW = 'Y'
               PERFORM 7100-CHECK-CUST-NO
           END-IF
           IF WS-VALID-SW = 'Y'
               PERFORM 3100-CHECK-UPDATE
           END-IF
           IF WS-VALID-SW = 'Y'
               PERFORM 3200-UPDATE-CUSTOMER
           END-IF
           PERFORM 8000-SEND-MAP.

       3100-CHECK-UPDATE.
      *------------------*
      * THE CUSTOMER MUST BE SHOWN FIRST; NAME AND STATUS MUST BE VALID
           INSPECT NAMEI REPLACING ALL LOW-VALUES BY SPACES
           EVALUATE TRUE
               WHEN CA-STATE NOT = 'I'
                 OR WS-CUST-NO-NUM NOT = CA-CUST-NO
                   MOVE 'PRESS ENTER FIRST TO SHOW THIS CUSTOMER'
                     TO WS-MSG
                   MOVE 'C' TO WS-CURSOR-FIELD
                   MOVE 'N' TO WS-VALID-SW
               WHEN NAMEL = 0
                 OR NAMEI = SPACES
                   MOVE 'NAME IS REQUIRED' TO WS-MSG
                   MOVE 'N' TO WS-CURSOR-FIELD
                   MOVE 'N' TO WS-VALID-SW
               WHEN STATI NOT = 'A'
                AND STATI NOT = 'I'
                AND STATI NOT = 'B'
                   MOVE 'STATUS MUST BE A, I OR B' TO WS-MSG
                   MOVE 'S' TO WS-CURSOR-FIELD
                   MOVE 'N' TO WS-VALID-SW
               WHEN OTHER
                   CONTINUE
           END-EVALUATE.

       3200-UPDATE-CUSTOMER.
      *---------------------*
      * UPDATE ONLY WHEN NOBODY CHANGED THE ROW SINCE IT WAS READ.
      * INACTIVE GETS A CLOSE DATE (KEPT IF ALREADY SET), ELSE NULL.
           MOVE WS-CUST-NO-NUM        TO HV-CUST-NO
           MOVE NAMEI                 TO HV-NAME-TEXT
           MOVE ZERO                  TO WS-TRAIL-SPACES
           INSPECT FUNCTION REVERSE(NAMEI)
               TALLYING WS-TRAIL-SPACES FOR LEADING SPACES
           COMPUTE HV-NAME-LEN = 30 - WS-TRAIL-SPACES
           MOVE STATI                 TO HV-STATUS

           EXEC SQL
               UPDATE CUSTOMER
                  SET NAME       = :HV-NAME,
                      STATUS     = :HV-STATUS,
                      CLOSE_DATE = CASE
                                     WHEN :HV-STATUS = 'I'
                                     THEN COALESCE(CLOSE_DATE,
                                                   CURRENT DATE)
                                     ELSE NULL
                                   END,
                      LAST_UPD   = CURRENT TIMESTAMP
                WHERE CUST_NO    = :HV-CUST-NO
                  AND LAST_UPD   = :CA-LAST-UPD
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   EXEC CICS
                       SYNCPOINT
                       RESP(WS-RESP)
                   END-EXEC
                   IF WS-RESP NOT = DFHRESP(NORMAL)
                       PERFORM 9900-CICS-ERROR
                   END-IF
                   PERFORM 6000-SELECT-CUSTOMER
                   IF WS-VALID-SW = 'Y'
                       MOVE 'CUSTOMER UPDATED' TO WS-MSG
                   END-IF
               WHEN +100
                   MOVE 'N' TO CA-STATE
                   MOVE 'CHANGED BY ANOTHER USER - PRESS ENTER'
                     TO WS-MSG
                   MOVE 'C' TO WS-CURSOR-FIELD
               WHEN OTHER
                   PERFORM 9800-SQL-ERROR
           END-EVALUATE.

       4000-INVALID-KEY.
      *-----------------*
      * ANY OTHER KEY: KEEP THE SCREEN, SHOW A MESSAGE
           PERFORM 7000-RECEIVE-MAP
           MOVE 'INVALID KEY - USE ENTER, PF5 OR PF3' TO WS-MSG
           MOVE 'C' TO WS-CURSOR-FIELD
           PERFORM 8000-SEND-MAP.

       6000-SELECT-CUSTOMER.
      *---------------------*
      * READ ONE CUSTOMER AND MOVE IT TO THE MAP
           MOVE WS-CUST-NO-NUM TO HV-CUST-NO

           EXEC SQL
               SELECT NAME,
                      BALANCE,
                      STATUS,
                      CHAR(OPEN_DATE, ISO),
                      CHAR(CLOSE_DATE, ISO),
                      CHAR(LAST_UPD)
                 INTO :HV-NAME,
                      :HV-BALANCE,
                      :HV-STATUS,
                      :HV-OPEN-DATE,
                      :HV-CLOSE-DATE INDICATOR :HV-CLOSE-DATE-IND,
                      :HV-LAST-UPD
                 FROM CUSTOMER
                WHERE CUST_NO = :HV-CUST-NO
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   PERFORM 6100-FILL-MAP
                   MOVE 'I'               TO CA-STATE
                   MOVE WS-CUST-NO-NUM    TO CA-CUST-NO
                   MOVE HV-LAST-UPD       TO CA-LAST-UPD
                   MOVE 'CHANGE NAME OR STATUS AND PRESS PF5 TO SAVE'
                     TO WS-MSG
                   MOVE 'N'               TO WS-CURSOR-FIELD
               WHEN +100
                   PERFORM 6200-CLEAR-DATA-FIELDS
                   MOVE 'N'               TO CA-STATE
                   MOVE 'CUSTOMER NOT FOUND' TO WS-MSG
                   MOVE 'C'               TO WS-CURSOR-FIELD
                   MOVE 'N'               TO WS-VALID-SW
               WHEN OTHER
                   PERFORM 9800-SQL-ERROR
           END-EVALUATE.

       6100-FILL-MAP.
      *--------------*
      * HOST VARIABLES TO OUTPUT FIELDS; NULL CLOSE DATE = 'NOT SET'
           MOVE WS-CUST-NO-NUM        TO CUSTNOO
           MOVE SPACES                TO NAMEO
           IF HV-NAME-LEN > 0
               MOVE HV-NAME-TEXT(1:HV-NAME-LEN) TO NAMEO
           END-IF
           MOVE HV-BALANCE            TO WS-DISP-BALANCE
           MOVE WS-DISP-BALANCE       TO BALO
           MOVE HV-STATUS             TO STATO
           MOVE HV-OPEN-DATE          TO ODATEO
           IF HV-CLOSE-DATE-IND < 0
               MOVE 'NOT SET'         TO CDATEO
           ELSE
               MOVE HV-CLOSE-DATE     TO CDATEO
           END-IF.

       6200-CLEAR-DATA-FIELDS.
      *-----------------------*
      * BLANK EVERYTHING EXCEPT THE CUSTOMER NUMBER
           MOVE SPACES TO NAMEO
                          BALO
                          STATO
                          ODATEO
                          CDATEO.

       7000-RECEIVE-MAP.
      *-----------------*
      * READ THE SCREEN; MAPFAIL = NO DATA CAME BACK
           EXEC CICS
               RECEIVE MAP('CUSTMAP')
                       MAPSET('CUSTMS')
                       INTO(CUSTMAPI)
                       RESP(WS-RESP)
           END-EXEC

           EVALUATE WS-RESP
               WHEN DFHRESP(NORMAL)
                   MOVE 'Y' TO WS-VALID-SW
               WHEN DFHRESP(MAPFAIL)
                   MOVE LOW-VALUES TO CUSTMAPO
                   MOVE 'NOTHING ENTERED - TYPE A CUSTOMER NUMBER'
                     TO WS-MSG
                   MOVE 'C' TO WS-CURSOR-FIELD
                   MOVE 'N' TO WS-VALID-SW
               WHEN OTHER
                   PERFORM 9900-CICS-ERROR
           END-EVALUATE.

       7100-CHECK-CUST-NO.
      *-------------------*
      * THE MAP FIELD IS RIGHT-JUSTIFIED AND ZERO-FILLED (BMS JUSTIFY)
           EVALUATE TRUE
               WHEN CUSTNOL = 0
                   MOVE 'CUSTOMER NUMBER IS REQUIRED' TO WS-MSG
                   MOVE 'N' TO WS-VALID-SW
               WHEN CUSTNOI NOT NUMERIC
                   MOVE 'CUSTOMER NUMBER MUST BE NUMERIC' TO WS-MSG
                   MOVE 'N' TO WS-VALID-SW
               WHEN CUSTNOI = '000000'
                   MOVE 'CUSTOMER NUMBER CANNOT BE ZERO' TO WS-MSG
                   MOVE 'N' TO WS-VALID-SW
               WHEN OTHER
                   MOVE CUSTNOI TO WS-CUST-NO-NUM
           END-EVALUATE

           IF WS-VALID-SW = 'N'
               MOVE 'C' TO WS-CURSOR-FIELD
               MOVE 'N' TO CA-STATE
           END-IF.

       8000-SEND-MAP.
      *--------------*
      * DATE, MESSAGE, ATTRIBUTES (ALL WITH MDT ON), CURSOR, SEND
           EXEC CICS
               ASKTIME ABSTIME(WS-ABSTIME)
                       RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 9900-CICS-ERROR
           END-IF
           EXEC CICS
               FORMATTIME ABSTIME(WS-ABSTIME)
                          DDMMYYYY(WS-TODAY)
                          DATESEP('/')
                          RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 9900-CICS-ERROR
           END-IF

           MOVE WS-TODAY              TO CURDATEO
           MOVE WS-MSG                TO MSGO

           MOVE DFHUNNUM              TO CUSTNOA
           MOVE DFHBMFSE              TO NAMEA
           MOVE DFHBMFSE              TO STATA
           MOVE DFHBMASF              TO BALA
           MOVE DFHBMASF              TO ODATEA
           MOVE DFHBMASF              TO CDATEA

           MOVE ZERO                  TO CUSTNOL
                                         NAMEL
                                         STATL
           EVALUATE WS-CURSOR-FIELD
               WHEN 'N'
                   MOVE -1 TO NAMEL
               WHEN 'S'
                   MOVE -1 TO STATL
               WHEN OTHER
                   MOVE -1 TO CUSTNOL
           END-EVALUATE

           EXEC CICS
               SEND MAP('CUSTMAP')
                    MAPSET('CUSTMS')
                    FROM(CUSTMAPO)
                    ERASE
                    CURSOR
                    RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 9900-CICS-ERROR
           END-IF.

       8900-RETURN-TRANSID.
      *--------------------*
      * END THE TASK; THE NEXT KEY STARTS THIS TRANSACTION AGAIN
           EXEC CICS
               RETURN TRANSID(EIBTRNID)
                      COMMAREA(WS-COMMAREA)
                      LENGTH(LENGTH OF WS-COMMAREA)
           END-EXEC.

       9000-END-SESSION.
      *-----------------*
      * PF3 OR CLEAR: SAY GOODBYE AND END WITHOUT A NEXT TRANSID
           EXEC CICS
               SEND TEXT FROM(WS-END-MSG)
                         LENGTH(LENGTH OF WS-END-MSG)
                         ERASE
                         FREEKB
                         RESP(WS-RESP)
           END-EXEC
           EXEC CICS
               RETURN
           END-EXEC.

       9800-SQL-ERROR.
      *---------------*
      * ROLL BACK AND SHOW THE SQLCODE ON THE MESSAGE LINE
           MOVE SQLCODE TO WS-SQLCODE-DISP
           EXEC CICS
               SYNCPOINT ROLLBACK
               RESP(WS-RESP)
           END-EXEC
           MOVE SPACES TO WS-MSG
           STRING 'DB2 ERROR, SQLCODE ' WS-SQLCODE-DISP
                  ' - WORK ROLLED BACK, CONTACT SUPPORT'
                  DELIMITED BY SIZE
                  INTO WS-MSG
           END-STRING
           MOVE 'N' TO CA-STATE
           MOVE 'C' TO WS-CURSOR-FIELD
           MOVE 'N' TO WS-VALID-SW.

       9900-CICS-ERROR.
      *----------------*
      * UNEXPECTED CICS RESPONSE: END THE TASK WITH ABEND CODE CUS1
      * (CICS ROLLS BACK ALL WORK OF THE TASK)
           EXEC CICS
               ABEND ABCODE('CUS1')
           END-EXEC.
