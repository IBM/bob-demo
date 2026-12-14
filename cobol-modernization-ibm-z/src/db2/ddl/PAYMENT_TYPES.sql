-- ============================================================
-- FILE    : PAYMENT_TYPES.sql
-- SCHEMA  : SMISDBA
-- TABLE   : PAYMENT_TYPES
-- PURPOSE : Master list of supported payment types and their
--           associated message formats for the ACME Global
--           Payments mainframe pipeline.
-- SYSTEM  : ACME Global Payments - IBM DB2 for z/OS
-- ============================================================

CREATE TABLE SMISDBA.PAYMENT_TYPES
  (
    TYPE_CODE           CHAR(10)     NOT NULL,
    TYPE_NAME           VARCHAR(50)  NOT NULL,
    FORMAT_CODE         CHAR(12)     NOT NULL,
    FORMAT_VERSION      CHAR(6)      NOT NULL,
    NETWORK             CHAR(10)     NOT NULL,  -- 'SWIFT','SEPA','FEDWIRE',
                                                -- 'BACS','CHAPS','ISO20022'
    MAX_AMOUNT          DECIMAL(15,2),
    CURRENCY_RESTRICTED CHAR(1)      NOT NULL WITH DEFAULT 'N',
    REAL_TIME_FLAG      CHAR(1)      NOT NULL WITH DEFAULT 'N',
    BATCH_ALLOWED       CHAR(1)      NOT NULL WITH DEFAULT 'Y',
    ACTIVE_FLAG         CHAR(1)      NOT NULL WITH DEFAULT 'Y',
    CREATED_TS          TIMESTAMP    NOT NULL,

    CONSTRAINT PK_PAYMENT_TYPES
      PRIMARY KEY (TYPE_CODE),

    CONSTRAINT CK_PYMTTYP_NETWORK
      CHECK (NETWORK IN ('SWIFT     ','SEPA      ','FEDWIRE   ',
                         'BACS      ','CHAPS     ','ISO20022  ')),

    CONSTRAINT CK_PYMTTYP_CURR_REST
      CHECK (CURRENCY_RESTRICTED IN ('Y', 'N')),

    CONSTRAINT CK_PYMTTYP_REALTIME
      CHECK (REAL_TIME_FLAG IN ('Y', 'N')),

    CONSTRAINT CK_PYMTTYP_BATCH
      CHECK (BATCH_ALLOWED IN ('Y', 'N')),

    CONSTRAINT CK_PYMTTYP_ACTIVE
      CHECK (ACTIVE_FLAG IN ('Y', 'N'))
  )
  IN DATABASE SMISDB
  CCSID EBCDIC;

-- ------------------------------------------------------------
-- INDEXES
-- ------------------------------------------------------------

CREATE INDEX SMISDBA.IX_PYMTTYP_NET_FMT
  ON SMISDBA.PAYMENT_TYPES
  (NETWORK ASC, FORMAT_CODE ASC)
  USING STOGROUP SMISSTG
  PRIQTY  80
  SECQTY  30
  FREEPAGE 5
  PCTFREE  10;

-- ============================================================
-- SAMPLE DATA  (15 rows)
-- ============================================================

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('MT103     ', 'SWIFT Single Customer Credit Transfer', 'MT103       ', 'V03.00', 'SWIFT     ',
   50000000.00, 'N', 'Y', 'N', 'Y', '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('MT202     ', 'SWIFT Financial Institution Transfer',  'MT202       ', 'V03.00', 'SWIFT     ',
   99999999.00, 'N', 'Y', 'N', 'Y', '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('MT940     ', 'SWIFT Customer Statement Message',      'MT940       ', 'V03.00', 'SWIFT     ',
   NULL,         'N', 'N', 'Y', 'Y', '2018-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('SEPA_CT   ', 'SEPA Credit Transfer',                  'PAIN001     ', 'V03.03', 'SEPA      ',
   999999999.00,'Y', 'N', 'Y', 'Y', '2020-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('SEPA_DD   ', 'SEPA Direct Debit',                     'PAIN008     ', 'V03.03', 'SEPA      ',
   10000000.00, 'Y', 'N', 'Y', 'Y', '2020-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('SEPA_INST ', 'SEPA Instant Credit Transfer',          'PACS002     ', 'V01.00', 'SEPA      ',
   100000.00,   'Y', 'Y', 'N', 'Y', '2023-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('FEDWIRE   ', 'US Fedwire Funds Transfer',             'FEDWIRE     ', 'V01.20', 'FEDWIRE   ',
   99999999.00, 'Y', 'Y', 'N', 'Y', '2019-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('CHIPS     ', 'CHIPS USD High-Value Transfer',         'CHIPS       ', 'V01.00', 'FEDWIRE   ',
   99999999.00, 'Y', 'Y', 'N', 'Y', '2019-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('BACS      ', 'UK BACS Direct Credit',                 'STD18       ', 'V04.10', 'BACS      ',
   20000000.00, 'Y', 'N', 'Y', 'Y', '2018-04-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('BACS_DD   ', 'UK BACS Direct Debit',                  'STD18       ', 'V04.10', 'BACS      ',
   5000000.00,  'Y', 'N', 'Y', 'Y', '2018-04-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('FPS       ', 'UK Faster Payments Service',            'ISO20022    ', 'V01.00', 'ISO20022  ',
   1000000.00,  'Y', 'Y', 'N', 'Y', '2021-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('CHAPS     ', 'UK CHAPS High-Value Same-Day',          'PACS009     ', 'V02.00', 'CHAPS     ',
   99999999.00, 'Y', 'Y', 'N', 'Y', '2021-06-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('ISO20022  ', 'ISO 20022 Universal Payment',           'PACS008     ', 'V01.00', 'ISO20022  ',
   99999999.00, 'N', 'N', 'Y', 'Y', '2022-11-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('PAYNOW    ', 'Singapore PayNow Real-Time',            'PACS002     ', 'V01.00', 'ISO20022  ',
   200000.00,   'Y', 'Y', 'N', 'Y', '2023-01-01-08.00.00.000000');

INSERT INTO SMISDBA.PAYMENT_TYPES VALUES
  ('FPS_HK    ', 'Hong Kong Faster Payment System',       'ISO20022    ', 'V01.00', 'ISO20022  ',
   5000000.00,  'Y', 'Y', 'N', 'Y', '2023-01-01-08.00.00.000000');
