# CUSTCICS - CICS online program with DB2

Pseudo-conversational CICS transaction `CUST` on the DB2 table CUSTOMER
(the same table as `../custdb2`). The user types a customer number,
presses ENTER to see the customer, changes name and/or status and saves
with PF5. PF3 or CLEAR ends the session.

| File | Content |
|---|---|
| `CUSTCICS.cbl` | the program (level-77 items, no 88-levels) |
| `CUSTMS.bms` | BMS mapset CUSTMS with map CUSTMAP (24 x 80) |
| `CUSTCSD.txt` | CSD definitions: program, mapset, transaction, DB2ENTRY, DB2TRAN |
| `CUSTCICJ.jcl` | assemble the map, compile with CICS + SQL, link with DFHELII, bind |

Shows: EIBCALEN / EIBAID / EIBTRNID, COMMAREA between screens,
RETURN TRANSID, SEND MAP / RECEIVE MAP with RESP and DFHRESP, MAPFAIL,
symbolic cursor positioning (length field -1), attribute bytes from
DFHBMSCA with the MDT on, ASKTIME / FORMATTIME, SYNCPOINT and SYNCPOINT
ROLLBACK, ABEND with an own abend code, and optimistic locking on LAST_UPD
so two users cannot overwrite each other's change.

Screen:

```
 CUSTCICS                CUSTOMER INQUIRY / UPDATE              26/11/2026

 CUSTOMER NUMBER: 000101

 NAME           : JANSSENS PIETER
 BALANCE        :      1,250.50
 STATUS         : A (A=ACTIVE I=INACTIVE B=BLOCKED)
 OPEN DATE      : 2026-01-15
 CLOSE DATE     : NOT SET

 CHANGE NAME OR STATUS AND PRESS PF5 TO SAVE

 ENTER=SHOW  PF5=SAVE  PF3=EXIT  CLEAR=EXIT
```

Names such as CICSTS.CICS, DSN1, CUSTGRP and YOURID in the JCL and CSD are
placeholders. Not yet compiled or run on a mainframe.
