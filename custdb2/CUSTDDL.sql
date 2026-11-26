-- ------------------------------------------------------------------
-- CUSTDDL.SQL - TABLE AND INDEX FOR PROGRAM CUSTDB2
-- RUN WITH SPUFI OR DSNTEP2. REPLACE YOURDB.YOURTS WITH YOUR OWN
-- DATABASE AND TABLESPACE.
-- ------------------------------------------------------------------
CREATE TABLE CUSTOMER
      (CUST_NO     INTEGER        NOT NULL,
       NAME        VARCHAR(30)    NOT NULL,
       BALANCE     DECIMAL(9, 2)  NOT NULL,
       STATUS      CHAR(1)        NOT NULL,
       OPEN_DATE   DATE           NOT NULL,
       CLOSE_DATE  DATE,
       LAST_UPD    TIMESTAMP      NOT NULL WITH DEFAULT,
       PRIMARY KEY (CUST_NO),
       CONSTRAINT CUST_STATUS_CK
         CHECK (STATUS IN ('A', 'I', 'B')))
  IN YOURDB.YOURTS;

CREATE UNIQUE INDEX CUSTOMER_PK
  ON CUSTOMER (CUST_NO);

COMMIT;
