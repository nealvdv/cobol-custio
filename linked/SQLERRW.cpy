      *================================================================
      * COPYBOOK  : SQLERRW
      * PURPOSE   : WORKING-STORAGE FOR THE STANDARD SQL ERROR ROUTINE
      *             (PROCEDURE COPYBOOK SQLERRP). COPY BOTH OR NEITHER.
      * USAGE     : COPY SQLERRW.   (IN WORKING-STORAGE)
      *================================================================
       77  WS-ERR-ACTION               PIC X(30)      VALUE SPACES.
       77  WS-SQLCODE-DISP             PIC -9(9).
       77  WS-MSG-LRECL                PIC S9(9)      COMP-5 VALUE +72.
       77  WS-MSG-SUB                  PIC 9(2)       COMP   VALUE 0.
       01  WS-DSNTIAR-MSG.
           05  WS-MSG-LEN              PIC S9(4)      COMP-5 VALUE +720.
           05  WS-MSG-LINE             PIC X(72)      OCCURS 10 TIMES.
