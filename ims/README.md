# IMSCUST - IMS DL/I batch program

Read-only walk through the IMS database CUSTDBD: every customer (root
segment) with its accounts (child segments) and the total balance per
customer.

```
CUSTDBD (HDAM)
  CUSTOMER   root,  60 bytes, key CUSTNO
    ACCOUNT  child, 40 bytes, key ACCTNO
```

| File | Content |
|---|---|
| `IMSCUST.cbl` | the program (level-77 items, no 88-levels) |
| `CUSTDBD.dbd` | database description (DBDGEN) |
| `IMSCPSB.psb` | program specification block (PSBGEN), PROCOPT=G |
| `IMSCUSTJ.jcl` | DBDGEN, PSBGEN, compile + link with DFSLI000, run with DFSRRC00 |

Shows: `CALL 'CBLTDLI'` with GU (qualified SSA), GN and GNP, unqualified
and qualified SSAs, PCB masks in the LINKAGE SECTION (I/O PCB first
because of CMPAT=YES), and the status codes blank / GE / GB, with the
PCB (segment, level, key feedback) shown on an error.

Names such as IMS.SDFSRESL and YOURID in the JCL are placeholders. Not yet
compiled or run on a mainframe.
