# COBOL mainframe examples

Training examples for Enterprise COBOL on z/OS: batch, DB2, CICS, IMS,
VSAM and SORT. All programs use the same coding style: full
IDENTIFICATION DIVISION, English comments, level-77 standalone items, no
88-levels, a status check after every I/O, SQL or CICS command, and short
underlines under every division, section and paragraph.

## CUSTIO - sequential I/O

Enterprise COBOL batch program: reads a customer file, validates each record,
writes valid records to an output file and prints rejected records plus totals
on a report. Every I/O statement is followed by a FILE STATUS check.

| File | Content |
|---|---|
| `CUSTIO.cbl` | the program (level-77 items, no 88-levels) |
| `CUSTIOJ.jcl` | compile, link and run with `IGYWCLG` |
| `CUSTIN.txt` | test input, 80-byte records |
| `custdb2/` | second example: the same input loaded into DB2 (CUSTDB2) |
| `custcics/` | CICS online transaction CUST on the same DB2 table (CUSTCICS) |
| `linked/` | CUSTINT + CALCINT: main program calls a subprogram, shared copybooks (COPY REPLACING, SQL INCLUDE) |
| `ims/` | IMSCUST: IMS DL/I batch with GU/GN/GNP, DBD and PSB |
| `vsam/` | CUSTVSAM: VSAM KSDS add/update/delete/read and browse, IDCAMS define |
| `sort/` | CUSTSORT: internal SORT with input/output procedure and control-break report |

Record layout (80 bytes): customer number 9(6), name X(30), balance S9(7)V99
SIGN LEADING SEPARATE (10), status X ('A', 'I' or 'B'), date 9(8) YYYYMMDD, filler X(25).

Return code: 0 = all valid, 4 = records rejected, 16 = I/O error.

With the test input: 1 record written, 3 rejected (customer number, status,
date 30 February), return code 4.

Not yet compiled on a mainframe.
