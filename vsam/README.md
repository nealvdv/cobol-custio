# CUSTVSAM - VSAM KSDS maintenance

Batch program that maintains a customer KSDS with a transaction file
(add, update, delete, read) and lists the whole file at the end with a
browse.

| File | Content |
|---|---|
| `CUSTVSAM.cbl` | the program (level-77 items, no 88-levels) |
| `CUSTVSMJ.jcl` | IDCAMS DEFINE CLUSTER, compile + link, run with instream transactions |

Shows: `ORGANIZATION INDEXED`, `ACCESS MODE DYNAMIC`, `RECORD KEY`,
random `READ ... KEY IS`, `WRITE`, `REWRITE`, `DELETE`, `START ... KEY IS
NOT LESS THAN` followed by `READ NEXT`, and the VSAM file status codes
00, 10, 22 (duplicate key), 23 (not found) and 97 (open after verify).

With the instream test data: 3 added, 1 duplicate rejected, 1 read,
1 updated, 1 deleted, 1 delete rejected (not found), 1 unknown action
rejected; 2 records left in the file; return code 4.

Names such as YOURID in the JCL are placeholders. Not yet compiled or run
on a mainframe.
