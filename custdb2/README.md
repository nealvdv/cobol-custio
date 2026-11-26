# CUSTDB2 - COBOL with DB2

Enterprise COBOL batch program with embedded SQL. Reads the same customer file
as CUSTIO (`../CUSTIN.txt`), validates each record and saves valid ones in the
DB2 table CUSTOMER: UPDATE first, INSERT when the row does not exist (SQLCODE
+100). Afterwards a cursor lists all customers that are not active (status I or B).

| File | Content |
|---|---|
| `CUSTDB2.cbl` | the program (level-77 items, no 88-levels) |
| `CUSTDDL.sql` | CREATE TABLE / INDEX for CUSTOMER (SPUFI or DSNTEP2) |
| `CUSTDB2J.jcl` | compile with option SQL, link, BIND package + plan, run via DSN RUN |

Shows: SQLCA and SQLCODE checks after every statement, DCLGEN-style host
structure, VARCHAR (49-levels), nullable column with an indicator variable,
SELECT INTO, UPDATE/INSERT, cursor OPEN/FETCH/CLOSE, COMMIT every 500 rows,
ROLLBACK and DSNTIAR on an SQL error.

Return code: 0 = all loaded, 4 = records rejected, 16 = I/O or SQL error.

Names such as DSN1, CUSTCOLL, YOURQUAL and YOURID.LOADLIB in the JCL are
placeholders. Not yet compiled or run on a mainframe.
