# CUSTSORT - internal SORT with a control-break report

Reads the customer file (`../CUSTIN.txt`, same layout as CUSTIO), sorts
the valid customers by status and by balance (highest first) and prints a
report with a subtotal per status and a grand total.

| File | Content |
|---|---|
| `CUSTSORT.cbl` | the program (level-77 items, no 88-levels) |
| `CUSTSRTJ.jcl` | compile, link and run with SORTWK work files |

Shows: `SD` sort description, `SORT ... ON ASCENDING KEY ... ON DESCENDING
KEY`, `INPUT PROCEDURE` with `RELEASE` (filter before sorting),
`OUTPUT PROCEDURE` with `RETURN ... AT END`, `SORT-RETURN`, and the classic
control break: print the subtotal when the status changes, and once more
for the last group.

Report layout:

```
CUSTSORT            CUSTOMERS BY STATUS AND BALANCE         PAGE      1

STATUS  CUST NO   NAME                                 BALANCE

   A    000101    JANSSENS PIETER                     1,250.50

        TOTAL STATUS A              1                    1,250.50

        GRAND TOTAL                 1                    1,250.50
```

Not yet compiled or run on a mainframe.
