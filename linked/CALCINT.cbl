       IDENTIFICATION DIVISION.
      *========================*
       PROGRAM-ID.    CALCINT.
       AUTHOR.        NEAL.
       INSTALLATION.  MAINFRAME TRAINING.
       DATE-WRITTEN.  26/11/2026.
       DATE-COMPILED.
       SECURITY.      INTERNAL USE - NO PRODUCTION DATA.
      *================================================================
      * PROGRAM   : CALCINT  (CALLED SUBPROGRAM, NO FILES, NO SQL)
      * CALLED BY : CUSTINT
      * PURPOSE   : CALCULATE THE MONTHLY INTEREST FOR ONE CUSTOMER
      *
      * INTERFACE : COPYBOOK INTPARM (PREFIX LS), PASSED BY REFERENCE
      *
      * RULES     : ONLY ACTIVE CUSTOMERS (STATUS 'A') GET INTEREST.
      *             BALANCE <= 0              : NO INTEREST
      *             BALANCE UP TO 10,000.00   : 0.50 PCT PER YEAR
      *             BALANCE ABOVE 10,000.00   : 1.00 PCT PER YEAR
      *             MONTHLY INTEREST = BALANCE * YEAR RATE / 12,
      *             ROUNDED TO THE CENT.
      *             IN REAL LIFE THE RATES COME FROM A PARAMETER
      *             TABLE, NOT FROM CONSTANTS IN THE PROGRAM.
      *
      * NOTES     : ENDS WITH GOBACK (NEVER STOP RUN IN A SUBPROGRAM:
      *             THAT WOULD END THE WHOLE RUN UNIT, CALLER TOO).
      *             WORKING-STORAGE KEEPS ITS VALUES BETWEEN TWO
      *             CALLS UNLESS THE CALLER DOES A CANCEL.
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
      * RATES AND LIMITS
      *----------------------------------------------------------------
       77  WS-TIER-LIMIT               PIC S9(7)V99   COMP-3
                                       VALUE 10000.00.
       77  WS-RATE-LOW                 PIC 9V9(4)     COMP-3
                                       VALUE 0.0050.
       77  WS-RATE-HIGH                PIC 9V9(4)     COMP-3
                                       VALUE 0.0100.
       77  WS-MONTHS                   PIC 99         COMP-3
                                       VALUE 12.

       LINKAGE SECTION.
      *----------------*
           COPY INTPARM REPLACING ==:PFX:== BY ==LS==.

       PROCEDURE DIVISION USING LS-INT-PARM.
      *=====================================*
       0000-MAIN.
      *----------*
      * CHECK THE INPUT, CHOOSE THE RATE, CALCULATE, RETURN
           MOVE '00'    TO LS-RETURN-CODE
           MOVE ZERO    TO LS-INTEREST
                           LS-RATE-USED

           EVALUATE TRUE
               WHEN LS-STATUS NOT = 'A'
                   MOVE '08' TO LS-RETURN-CODE
               WHEN LS-BALANCE NOT NUMERIC
                   MOVE '12' TO LS-RETURN-CODE
               WHEN LS-BALANCE NOT > ZERO
                   CONTINUE
               WHEN LS-BALANCE NOT > WS-TIER-LIMIT
                   MOVE WS-RATE-LOW  TO LS-RATE-USED
                   PERFORM 1000-CALCULATE
               WHEN OTHER
                   MOVE WS-RATE-HIGH TO LS-RATE-USED
                   PERFORM 1000-CALCULATE
           END-EVALUATE

           GOBACK.

       1000-CALCULATE.
      *---------------*
      * MONTHLY INTEREST, ROUNDED TO THE CENT
           COMPUTE LS-INTEREST ROUNDED =
                   LS-BALANCE * LS-RATE-USED / WS-MONTHS
           END-COMPUTE.
