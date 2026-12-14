-- ============================================================
-- FILE    : CANONICAL_SCHEMA.sql
-- SCHEMA  : SMISDBA
-- TABLE   : CANONICAL_SCHEMA
-- PURPOSE : Defines all fields in the canonical payment object
--           used as the internal pivot format between inbound
--           parsing and outbound formatting stages.
-- SYSTEM  : ACME Global Payments - IBM DB2 for z/OS
-- ============================================================

CREATE TABLE SMISDBA.CANONICAL_SCHEMA
  (
    FIELD_ID         CHAR(8)       NOT NULL,
    FIELD_NAME       VARCHAR(64)   NOT NULL,
    FIELD_GROUP      CHAR(20)      NOT NULL,   -- 'HEADER','DEBTOR',
                                               -- 'CREDITOR','AMOUNT',
                                               -- 'ROUTING','COMPLIANCE',
                                               -- 'AUDIT'
    DATA_TYPE        CHAR(10)      NOT NULL,
    MAX_LENGTH       SMALLINT      NOT NULL,
    MANDATORY_FLAG   CHAR(1)       NOT NULL WITH DEFAULT 'Y',
    VALIDATION_REGEX VARCHAR(256),
    DEFAULT_VALUE    VARCHAR(64),
    CREATED_TS       TIMESTAMP     NOT NULL,

    CONSTRAINT PK_CANONICAL_SCHEMA
      PRIMARY KEY (FIELD_ID),

    CONSTRAINT CK_CANSCH_GROUP
      CHECK (FIELD_GROUP IN (
               'HEADER              ',
               'DEBTOR              ',
               'CREDITOR            ',
               'AMOUNT              ',
               'ROUTING             ',
               'COMPLIANCE          ',
               'AUDIT               ')),

    CONSTRAINT CK_CANSCH_MAND
      CHECK (MANDATORY_FLAG IN ('Y', 'N'))
  )
  IN DATABASE SMISDB
  CCSID EBCDIC;

-- ------------------------------------------------------------
-- INDEXES
-- ------------------------------------------------------------

CREATE INDEX SMISDBA.IX_CANSCH_GROUP
  ON SMISDBA.CANONICAL_SCHEMA
  (FIELD_GROUP ASC)
  USING STOGROUP SMISSTG
  PRIQTY  60
  SECQTY  20
  FREEPAGE 5
  PCTFREE  10;

-- ============================================================
-- SAMPLE DATA  (30 canonical payment fields)
-- ============================================================

-- HEADER fields
INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANHD001', 'MESSAGE_ID',            'HEADER              ', 'VARCHAR   ',  35, 'Y', '[A-Za-z0-9]{1,35}',        NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANHD002', 'CREATION_DATETIME',     'HEADER              ', 'TIMESTAMP ',  26, 'Y', NULL,                       NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANHD003', 'PAYMENT_TYPE_CODE',     'HEADER              ', 'CHAR      ',  10, 'Y', '[A-Z0-9_]{2,10}',          NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANHD004', 'FORMAT_CODE',           'HEADER              ', 'CHAR      ',  12, 'Y', '[A-Z0-9]{3,12}',           NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANHD005', 'COUNTRY_CODE',          'HEADER              ', 'CHAR      ',   2, 'Y', '[A-Z]{2}',                 NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANHD006', 'DIRECTION',             'HEADER              ', 'CHAR      ',   8, 'Y', 'INBOUND|OUTBOUND',         NULL, '2018-01-01-08.00.00.000000');

-- DEBTOR fields
INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANDB001', 'DEBTOR_NAME',           'DEBTOR              ', 'VARCHAR   ', 140, 'Y', NULL,                       NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANDB002', 'DEBTOR_IBAN',           'DEBTOR              ', 'VARCHAR   ',  34, 'N', '[A-Z]{2}[0-9]{2}[A-Z0-9]{1,30}', NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANDB003', 'DEBTOR_ACCOUNT_NO',     'DEBTOR              ', 'VARCHAR   ',  34, 'N', '[0-9A-Z]{6,34}',           NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANDB004', 'DEBTOR_SORT_CODE',      'DEBTOR              ', 'CHAR      ',   6, 'N', '[0-9]{6}',                 NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANDB005', 'DEBTOR_COUNTRY',        'DEBTOR              ', 'CHAR      ',   2, 'Y', '[A-Z]{2}',                 NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANDB006', 'DEBTOR_ADDRESS_LINE1',  'DEBTOR              ', 'VARCHAR   ',  70, 'N', NULL,                       NULL, '2018-01-01-08.00.00.000000');

-- CREDITOR fields
INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCR001', 'CREDITOR_NAME',         'CREDITOR            ', 'VARCHAR   ', 140, 'Y', NULL,                       NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCR002', 'CREDITOR_IBAN',         'CREDITOR            ', 'VARCHAR   ',  34, 'N', '[A-Z]{2}[0-9]{2}[A-Z0-9]{1,30}', NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCR003', 'CREDITOR_ACCOUNT_NO',   'CREDITOR            ', 'VARCHAR   ',  34, 'N', '[0-9A-Z]{6,34}',           NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCR004', 'CREDITOR_BIC',          'CREDITOR            ', 'CHAR      ',  11, 'N', '[A-Z]{4}[A-Z]{2}[A-Z0-9]{2}([A-Z0-9]{3})?', NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCR005', 'CREDITOR_COUNTRY',      'CREDITOR            ', 'CHAR      ',   2, 'Y', '[A-Z]{2}',                 NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCR006', 'CREDITOR_ADDRESS_LINE1','CREDITOR            ', 'VARCHAR   ',  70, 'N', NULL,                       NULL, '2018-01-01-08.00.00.000000');

-- AMOUNT fields
INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANAM001', 'INSTRUCTED_AMOUNT',     'AMOUNT              ', 'DECIMAL   ',  17, 'Y', '[0-9]{1,13}[.][0-9]{2}',   NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANAM002', 'INSTRUCTED_CURRENCY',   'AMOUNT              ', 'CHAR      ',   3, 'Y', '[A-Z]{3}',                 NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANAM003', 'EQUIV_AMOUNT',          'AMOUNT              ', 'DECIMAL   ',  17, 'N', '[0-9]{1,13}[.][0-9]{2}',   NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANAM004', 'EQUIV_CURRENCY',        'AMOUNT              ', 'CHAR      ',   3, 'N', '[A-Z]{3}',                 NULL, '2018-01-01-08.00.00.000000');

-- ROUTING fields
INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANRT001', 'DEBTOR_AGENT_BIC',      'ROUTING             ', 'CHAR      ',  11, 'N', '[A-Z]{4}[A-Z]{2}[A-Z0-9]{2}([A-Z0-9]{3})?', NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANRT002', 'CREDITOR_AGENT_BIC',    'ROUTING             ', 'CHAR      ',  11, 'Y', '[A-Z]{4}[A-Z]{2}[A-Z0-9]{2}([A-Z0-9]{3})?', NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANRT003', 'INTERMEDIARY_BIC',      'ROUTING             ', 'CHAR      ',  11, 'N', '[A-Z]{4}[A-Z]{2}[A-Z0-9]{2}([A-Z0-9]{3})?', NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANRT004', 'CHARGE_BEARER',         'ROUTING             ', 'CHAR      ',   4, 'Y', 'DEBT|CRED|SHAR|SLEV',      'SHAR', '2018-01-01-08.00.00.000000');

-- COMPLIANCE fields
INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCP001', 'SANCTION_SCREEN_REF',   'COMPLIANCE          ', 'VARCHAR   ',  35, 'N', NULL,                       NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANCP002', 'AML_RISK_SCORE',        'COMPLIANCE          ', 'SMALLINT  ',   5, 'N', '[0-9]{1,5}',               '0',  '2018-01-01-08.00.00.000000');

-- AUDIT fields
INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANAU001', 'PROCESSING_TS',         'AUDIT               ', 'TIMESTAMP ',  26, 'Y', NULL,                       NULL, '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.CANONICAL_SCHEMA VALUES
  ('CANAU002', 'ORIGINAL_MSG_HASH',     'AUDIT               ', 'VARCHAR   ',  64, 'N', '[A-Fa-f0-9]{64}',          NULL, '2018-01-01-08.00.00.000000');
