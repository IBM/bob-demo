-- ============================================================
-- FILE    : REFERENCE_DATA.sql
-- SCHEMA  : SMISDBA
-- TABLE   : REFERENCE_DATA
-- PURPOSE : Shared reference data table covering ISO currency
--           codes, BIC directory entries, and bank codes used
--           throughout the ACME Global Payments pipeline.
-- SYSTEM  : ACME Global Payments - IBM DB2 for z/OS
-- ============================================================

CREATE TABLE SMISDBA.REFERENCE_DATA
  (
    REF_TYPE       CHAR(12)      NOT NULL,  -- 'CURRENCY','BIC',
                                            -- 'BANK_CODE','COUNTRY'
    REF_CODE       CHAR(16)      NOT NULL,
    REF_VALUE      VARCHAR(128)  NOT NULL,
    COUNTRY_CODE   CHAR(2),
    ACTIVE_FLAG    CHAR(1)       NOT NULL WITH DEFAULT 'Y',
    EFFECTIVE_DATE DATE          NOT NULL,
    EXPIRY_DATE    DATE,
    CREATED_TS     TIMESTAMP     NOT NULL,

    CONSTRAINT PK_REFERENCE_DATA
      PRIMARY KEY (REF_TYPE, REF_CODE),

    CONSTRAINT CK_REFDAT_TYPE
      CHECK (REF_TYPE IN ('CURRENCY    ','BIC         ',
                          'BANK_CODE   ','COUNTRY     ')),

    CONSTRAINT CK_REFDAT_ACTIVE
      CHECK (ACTIVE_FLAG IN ('Y', 'N'))
  )
  IN DATABASE SMISDB
  CCSID EBCDIC;

-- ------------------------------------------------------------
-- INDEXES
-- ------------------------------------------------------------

CREATE INDEX SMISDBA.IX_REFDAT_TYPE_CTY
  ON SMISDBA.REFERENCE_DATA
  (REF_TYPE ASC, COUNTRY_CODE ASC)
  USING STOGROUP SMISSTG
  PRIQTY 100
  SECQTY  40
  FREEPAGE 5
  PCTFREE  10;

-- ============================================================
-- SAMPLE DATA  (30 rows)
--   10 currency codes
--   10 BIC directory entries
--   10 bank codes
-- ============================================================

-- ------------------------------------------------------------
-- CURRENCY CODES  (ISO 4217)
-- ------------------------------------------------------------

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'GBP             ', 'Pound Sterling',               'GB', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'USD             ', 'US Dollar',                    'US', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'EUR             ', 'Euro',                         NULL, 'Y', '2002-01-01', NULL, '2002-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'AUD             ', 'Australian Dollar',            'AU', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'SGD             ', 'Singapore Dollar',             'SG', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'HKD             ', 'Hong Kong Dollar',             'HK', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'JPY             ', 'Japanese Yen',                 'JP', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'CHF             ', 'Swiss Franc',                  'CH', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'CAD             ', 'Canadian Dollar',              'CA', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('CURRENCY    ', 'CNY             ', 'Chinese Yuan Renminbi',        'CN', 'Y', '2015-07-01', NULL, '2015-07-01-08.00.00.000000');

-- ------------------------------------------------------------
-- BIC DIRECTORY ENTRIES  (SWIFT BIC codes)
-- ------------------------------------------------------------

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'ACMEGB2LXXX     ', 'ACME BANK PLC LONDON',         'GB', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'ACMEUS33XXX     ', 'ACME BANK USA NA NEW YORK',    'US', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'ACMEDEFFXXX     ', 'ACME BANK DUESSELDORF',        'DE', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'ACMEFRPPXXX     ', 'ACME CONTINENTAL EUROPE PARIS','FR', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'ACMESGSGXXX     ', 'ACME BANK SINGAPORE',          'SG', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'ACMEHKHHXXX     ', 'ACME BANK HONG KONG',          'HK', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'ACMEAU2SXXX     ', 'ACME BANK AUSTRALIA SYDNEY',   'AU', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'DEUTDEDBXXX     ', 'DEUTSCHE BANK FRANKFURT',      'DE', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'BARCGB22XXX     ', 'BARCLAYS BANK PLC LONDON',     'GB', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BIC         ', 'CITIUS33XXX     ', 'CITIBANK NA NEW YORK',         'US', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

-- ------------------------------------------------------------
-- BANK CODES  (sort codes, routing numbers, BSB codes)
-- ------------------------------------------------------------

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'GB-990015       ', 'ACME UK SORT CODE 99-00-15',   'GB', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'GB-990016       ', 'ACME UK SORT CODE 99-00-16',   'GB', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'US-099000001    ', 'ACME BANK USA ROUTING 099000001','US','Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'US-026009593    ', 'CITIBANK NA ABA 026009593',    'US', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'AU-999000       ', 'ACME AUSTRALIA BSB 999-000',   'AU', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'SG-9999         ', 'ACME SINGAPORE BANK CODE 9999','SG', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'HK-999          ', 'ACME HONG KONG CLEARING CODE 999','HK','Y','2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'DE-99990000     ', 'ACME BANK BLZ 99990000',       'DE', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'FR-99999        ', 'ACME FRANCE BANQUE CODE 99999','FR', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');

INSERT INTO SMISDBA.REFERENCE_DATA VALUES
  ('BANK_CODE   ', 'GB-200000       ', 'BARCLAYS SORT CODE 20-00-00',  'GB', 'Y', '2000-01-01', NULL, '2000-01-01-08.00.00.000000');
