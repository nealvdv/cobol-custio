# CUSTINT + CALCINT - linked programs with copybooks

Batch job that adds the monthly interest to the balance of every active
customer in the DB2 table CUSTOMER. The main program reads the rows with
an updatable cursor and calls a subprogram for the calculation.

| File | Content |
|---|---|
| `CUSTINT.cbl` | main program: DB2 cursor WITH HOLD ... FOR UPDATE, dynamic CALL, UPDATE WHERE CURRENT OF, JCL PARM |
| `CALCINT.cbl` | called subprogram: LINKAGE SECTION, PROCEDURE DIVISION USING, GOBACK |
| `INTPARM.cpy` | interface copybook, used by both programs with `COPY ... REPLACING ==:PFX:==` |
| `DCLCUST.cpy` | DCLGEN of table CUSTOMER, used with `EXEC SQL INCLUDE` |
| `SQLERRW.cpy` | working-storage for the standard SQL error routine |
| `SQLERRP.cpy` | the SQL error routine itself: a copybook with procedure code |
| `CUSTINTJ.jcl` | compile + link both, bind, run (PARMS('TEST') = no updates) |

Things to look at:

- **COPY vs EXEC SQL INCLUDE**: `COPY` is resolved by the compiler,
  `EXEC SQL INCLUDE` by the DB2 coprocessor. Both read SYSLIB.
- **COPY REPLACING**: one interface layout, `WS-` names in the caller and
  `LS-` names in the subprogram, so the two can never drift apart.
- **Dynamic call**: `CALL WS-CALCINT-PGM` (a data name) loads CALCINT at
  run time. A new CALCINT needs no relink of CUSTINT. `CALL 'CALCINT'`
  with compiler option NODYNAM would link it statically instead.
- **GOBACK in a subprogram**: STOP RUN would end the caller as well.
- **WITH HOLD**: the cursor stays open across COMMIT, so the job commits
  every 500 rows and still updates WHERE CURRENT OF the cursor.

Names such as DSN1, CUSTCOLL, YOURQUAL and YOURID in the JCL are
placeholders. Not yet compiled or run on a mainframe.
