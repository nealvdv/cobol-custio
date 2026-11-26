      *================================================================
      * DCLGEN    : DCLCUST
      * TABLE     : CUSTOMER
      * PURPOSE   : TABLE DECLARATION AND HOST STRUCTURE. NORMALLY
      *             GENERATED WITH THE DB2 DCLGEN TOOL AND NEVER
      *             CHANGED BY HAND.
      * USAGE     : EXEC SQL INCLUDE DCLCUST END-EXEC.
      *================================================================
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
      *----------------------------------------------------------------
      * COBOL DECLARATION FOR TABLE CUSTOMER
      *----------------------------------------------------------------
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
      * INDICATOR FOR THE NULLABLE COLUMN CLOSE_DATE
      *----------------------------------------------------------------
       77  HV-CLOSE-DATE-IND           PIC S9(4)      COMP-5 VALUE 0.
