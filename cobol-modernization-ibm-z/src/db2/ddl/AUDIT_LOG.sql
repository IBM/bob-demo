-- ============================================================
-- FILE    : AUDIT_LOG.sql
-- SCHEMA  : SMISDBA
-- TABLE   : AUDIT_LOG
-- PURPOSE : Comprehensive payment processing audit trail,
--           capturing all program actions and data changes
--           throughout the ACME Global Payments pipeline.
--           Populated entirely at runtime — no seed data.
-- SYSTEM  : ACME Global Payments - IBM DB2 for z/OS
-- ============================================================

CREATE TABLE SMISDBA.AUDIT_LOG
  (
    AUDIT_ID       CHAR(20)      NOT NULL,
    PAYMENT_REF    VARCHAR(35)   NOT NULL,
    PROGRAM_NAME   CHAR(8)       NOT NULL,
    PARAGRAPH_NAME VARCHAR(32)   NOT NULL,
    ACTION_TYPE    CHAR(16)      NOT NULL,   -- 'INSERT','UPDATE','DELETE',
                                             -- 'SELECT','CALL','RETURN'
    ACTION_TS      TIMESTAMP     NOT NULL,
    COUNTRY_CODE   CHAR(2),
    PAYMENT_TYPE   CHAR(10),
    USER_ID        CHAR(8)       NOT NULL,
    TERMINAL_ID    CHAR(8),
    BEFORE_VALUE   VARCHAR(256),
    AFTER_VALUE    VARCHAR(256),
    RESULT_CODE    CHAR(4)       NOT NULL,
    NOTES          VARCHAR(512),

    CONSTRAINT PK_AUDIT_LOG
      PRIMARY KEY (AUDIT_ID),

    CONSTRAINT CK_AUDITLOG_ACTTYPE
      CHECK (ACTION_TYPE IN (
               'INSERT          ',
               'UPDATE          ',
               'DELETE          ',
               'SELECT          ',
               'CALL            ',
               'RETURN          ')),

    CONSTRAINT CK_AUDITLOG_RESULT
      CHECK (RESULT_CODE BETWEEN '0000' AND '9999')
  )
  IN DATABASE SMISDB
  CCSID EBCDIC;

-- ------------------------------------------------------------
-- INDEXES
-- ------------------------------------------------------------

CREATE INDEX SMISDBA.IX_AUDITLOG_REF_TS
  ON SMISDBA.AUDIT_LOG
  (PAYMENT_REF ASC, ACTION_TS DESC)
  USING STOGROUP SMISSTG
  PRIQTY 500
  SECQTY 200
  FREEPAGE  5
  PCTFREE  10;

CREATE INDEX SMISDBA.IX_AUDITLOG_PGM_ACT
  ON SMISDBA.AUDIT_LOG
  (PROGRAM_NAME ASC, ACTION_TYPE ASC)
  USING STOGROUP SMISSTG
  PRIQTY 300
  SECQTY 100
  FREEPAGE  5
  PCTFREE  10;

-- ============================================================
-- NOTE: AUDIT_LOG is populated entirely at runtime by the
--       payment processing programs via EXEC SQL INSERT
--       statements embedded in the following programs:
--
--   WUKMT3IN  - UK SWIFT MT103 Inbound transformation
--   WUKMT3OT  - UK SWIFT MT103 Outbound transformation
--   WDESPCI   - DE SEPA Credit Transfer Inbound
--   WDESPCO   - DE SEPA Credit Transfer Outbound
--   WUSFWI    - US Fedwire Inbound
--   WUSFWO    - US Fedwire Outbound
--   WFRSPDDI  - FR SEPA Direct Debit Inbound
--   WAUISOI   - AU ISO20022 Inbound
--   WAUISOO   - AU ISO20022 Outbound
--   WSGSWI    - SG SWIFT MT103 Inbound
--   WSGSWO    - SG SWIFT MT103 Outbound
--   WHKSWI    - HK SWIFT MT103 Inbound
--   WHKSWO    - HK SWIFT MT103 Outbound
--   WUKBACI   - UK BACS Inbound
--   WUKBACO   - UK BACS Outbound
--   WUKCHIN   - UK CHAPS Inbound
--   WDECOMPI  - DE Compliance Screening Inbound
--   WUSAMLI   - US AML Screening Inbound
--
-- Each program writes an AUDIT_LOG row on:
--   * Entry to every major paragraph (ACTION_TYPE = 'CALL')
--   * Successful DB2 SELECT/INSERT/UPDATE (ACTION_TYPE = 'SELECT' etc.)
--   * Program exit with RESULT_CODE (ACTION_TYPE = 'RETURN')
--   * Validation failures with NOTES detail
--
-- RESULT_CODE:
--   '0000' = Success
--   '0004' = Warning (processing continued)
--   '0008' = Error (payment held)
--   '0012' = Severe error (payment rejected)
--   '0016' = Abend / unrecoverable error
--
-- No INSERT rows in this DDL file.
-- ============================================================
