      *================================================================
      * COPYBOOK  : SQLERRP
      * PURPOSE   : STANDARD SQL ERROR ROUTINE (PROCEDURE DIVISION).
      *             SHOWS ACTION, SQLCODE, SQLSTATE AND THE DSNTIAR
      *             TEXT, THEN PERFORMS 9900-ROLLBACK-AND-STOP.
      * NEEDS     : COPY SQLERRW IN WORKING-STORAGE, EXEC SQL INCLUDE
      *             SQLCA, A FIELD WS-PROGRAM-NAME PIC X(8) AND A
      *             PARAGRAPH 9900-ROLLBACK-AND-STOP IN
      *             THE PROGRAM ITSELF (EACH PROGRAM CLOSES ITS OWN
      *             FILES).
      * USAGE     : COPY SQLERRP.   (AT THE END OF THE PROCEDURE DIV.)
      *================================================================
       9100-SQL-ERROR.
      *---------------*
      * FATAL SQL ERROR: SHOW SQLCODE, SQLSTATE AND DSNTIAR TEXT
           MOVE SQLCODE TO WS-SQLCODE-DISP
           DISPLAY '*** SQL ERROR IN ' WS-PROGRAM-NAME ' ***'
           DISPLAY '*** ACTION      : ' WS-ERR-ACTION
           DISPLAY '*** SQLCODE     : ' WS-SQLCODE-DISP
           DISPLAY '*** SQLSTATE    : ' SQLSTATE

           CALL 'DSNTIAR' USING SQLCA
                                WS-DSNTIAR-MSG
                                WS-MSG-LRECL
           PERFORM VARYING WS-MSG-SUB FROM 1 BY 1
                   UNTIL WS-MSG-SUB > 10
               IF WS-MSG-LINE(WS-MSG-SUB) NOT = SPACES
                   DISPLAY WS-MSG-LINE(WS-MSG-SUB)
               END-IF
           END-PERFORM

           PERFORM 9900-ROLLBACK-AND-STOP.
