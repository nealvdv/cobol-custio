      *================================================================
      * COPYBOOK  : INTPARM
      * PURPOSE   : INTERFACE BETWEEN CUSTINT (CALLER) AND CALCINT
      *             (CALLED SUBPROGRAM). BOTH COPY THIS MEMBER, SO THE
      *             LAYOUT IS ALWAYS THE SAME ON BOTH SIDES.
      *
      * USAGE     : CALLER : COPY INTPARM REPLACING ==:PFX:== BY ==WS==.
      *             CALLED : COPY INTPARM REPLACING ==:PFX:== BY ==LS==.
      *
      * RETURN CODE (:PFX:-RETURN-CODE)
      *   '00' = INTEREST CALCULATED (CAN BE ZERO)
      *   '08' = CUSTOMER NOT ACTIVE, NO INTEREST
      *   '12' = BALANCE NOT NUMERIC, NO INTEREST
      *
      * CHANGE LOG
      * DATE       AUTHOR  DESCRIPTION
      * ---------- ------- -------------------------------------------
      * 26/11/2026 NEAL    INITIAL VERSION
      *================================================================
       01  :PFX:-INT-PARM.
      *    INPUT
           05  :PFX:-BALANCE           PIC S9(7)V99   COMP-3.
           05  :PFX:-STATUS            PIC X.
      *    OUTPUT
           05  :PFX:-INTEREST          PIC S9(7)V99   COMP-3.
           05  :PFX:-RATE-USED         PIC 9V9(4)     COMP-3.
           05  :PFX:-RETURN-CODE       PIC XX.
