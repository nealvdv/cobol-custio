//CUSTVSMJ JOB (ACCT),'CUSTOMER VSAM',CLASS=A,MSGCLASS=X,
//             MSGLEVEL=(1,1),NOTIFY=&SYSUID
//*--------------------------------------------------------------------
//* DEFINE THE KSDS, COMPILE AND RUN CUSTVSAM
//*
//* PLACEHOLDERS: YOURID.CUST.KSDS (CLUSTER), YOURID.LOADLIB.
//* WARNING: STEP 1 DELETES AND REDEFINES THE CLUSTER (ALL DATA GONE).
//*--------------------------------------------------------------------
//* STEP 1: IDCAMS - DELETE AND DEFINE THE KSDS
//*         KEYS(6 0)       = KEY OF 6 BYTES AT OFFSET 0
//*         RECORDSIZE(80 80) = FIXED 80-BYTE RECORDS
//*--------------------------------------------------------------------
//DEFINE   EXEC PGM=IDCAMS
//SYSPRINT DD SYSOUT=*
//SYSIN    DD *
  DELETE YOURID.CUST.KSDS CLUSTER PURGE
  IF LASTCC = 8 THEN SET MAXCC = 0
  DEFINE CLUSTER (NAME(YOURID.CUST.KSDS)         -
                  INDEXED                        -
                  KEYS(6 0)                      -
                  RECORDSIZE(80 80)              -
                  FREESPACE(10 10)               -
                  SHAREOPTIONS(2 3)              -
                  TRACKS(5 5))                   -
         DATA    (NAME(YOURID.CUST.KSDS.DATA)    -
                  CONTROLINTERVALSIZE(4096))     -
         INDEX   (NAME(YOURID.CUST.KSDS.INDEX))
/*
//*--------------------------------------------------------------------
//* STEP 2: COMPILE AND LINK
//*--------------------------------------------------------------------
//CL       EXEC IGYWCL,PARM.COBOL='LIB',COND=(0,LT)
//COBOL.SYSIN   DD DSN=&SYSUID..COBOL.SRC(CUSTVSAM),DISP=SHR
//LKED.SYSLMOD  DD DSN=&SYSUID..LOADLIB(CUSTVSAM),DISP=SHR
//*--------------------------------------------------------------------
//* STEP 3: RUN WITH INSTREAM TRANSACTIONS
//*         COL 1 ACTION, 2-7 CUST NO, 8-37 NAME, 38-47 BALANCE
//*         (SIGN + 9 DIGITS, 2 DECIMALS), 48 STATUS
//*--------------------------------------------------------------------
//RUN      EXEC PGM=CUSTVSAM,COND=(4,LT)
//STEPLIB  DD DSN=&SYSUID..LOADLIB,DISP=SHR
//CUSTKSDS DD DSN=YOURID.CUST.KSDS,DISP=SHR
//SYSOUT   DD SYSOUT=*
//TRANSIN  DD *
A000101JANSSENS PIETER               +000125050A
A000102PEETERS AN                    +000010000A
A000103MAES TOM                      -000002575B
A000101DUPLICATE                     +000000000A
R000102
U000102                              +000020000I
D000103
D000999
X000104
/*
