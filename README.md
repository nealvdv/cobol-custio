# CUSTIO - COBOL sequential I/O example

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

Record layout (80 bytes): customer number 9(6), name X(30), balance S9(7)V99
SIGN LEADING SEPARATE (10), status X ('A', 'I' or 'B'), date 9(8) YYYYMMDD, filler X(25).

Return code: 0 = all valid, 4 = records rejected, 16 = I/O error.

With the test input: 1 record written, 3 rejected (customer number, status,
date 30 February), return code 4.

Not yet compiled on a mainframe.
