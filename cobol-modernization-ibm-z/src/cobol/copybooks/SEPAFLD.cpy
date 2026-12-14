      *----------------------------------------------------------------*
      * SEPAFLD.CPY - SEPA Payment Field Definitions                  *
      * ACME Global Payments - SCT / SDD / SCT-INST Processing        *
      * IBM Enterprise COBOL for z/OS 6.4                             *
      * Used by: PMTVALEU, NET750, PMTCANON, PMTPARSE                 *
      *----------------------------------------------------------------*
       01 WS-SEPA-FIELDS.
      *----------------------------------------------------------------*
      * Message Type Identifier                                        *
      *----------------------------------------------------------------*
           05 WS-SEPA-MSG-TYPE              PIC X(12).
               88 SEPA-SCT                  VALUE 'SCT         '.
               88 SEPA-SDD-CORE             VALUE 'SDD-CORE    '.
               88 SEPA-SDD-B2B              VALUE 'SDD-B2B     '.
               88 SEPA-SCT-INST             VALUE 'SCT-INST    '.
      *----------------------------------------------------------------*
      * Group Header Fields (pain.001 / pain.002 / pain.008)          *
      *----------------------------------------------------------------*
           05 WS-SEPA-MSG-ID                PIC X(35).
           05 WS-SEPA-CREATION-DATE-TIME    PIC X(19).
           05 WS-SEPA-NB-OF-TXNS           PIC 9(15) COMP.
           05 WS-SEPA-CTRL-SUM             PIC 9(13)V99 COMP-3.
           05 WS-SEPA-INITIATING-PARTY     PIC X(70).
           05 WS-SEPA-FWD-AGENT-BIC        PIC X(11).
      *----------------------------------------------------------------*
      * Debtor Group (Payment Information Block)                      *
      *----------------------------------------------------------------*
           05 WS-SEPA-DEBTOR-GROUP.
               10 WS-SEPA-DEBTOR-NAME      PIC X(70).
               10 WS-SEPA-DEBTOR-IBAN      PIC X(34).
               10 WS-SEPA-DEBTOR-BIC       PIC X(11).
               10 WS-SEPA-DEBTOR-COUNTRY   PIC X(2).
               10 WS-SEPA-DEBTOR-ADDR-LINE-1
                                           PIC X(70).
               10 WS-SEPA-DEBTOR-ADDR-LINE-2
                                           PIC X(70).
      *----------------------------------------------------------------*
      * Creditor Group (Transaction Information Block)                *
      *----------------------------------------------------------------*
           05 WS-SEPA-CREDITOR-GROUP.
               10 WS-SEPA-CREDITOR-NAME    PIC X(70).
               10 WS-SEPA-CREDITOR-IBAN    PIC X(34).
               10 WS-SEPA-CREDITOR-BIC     PIC X(11).
               10 WS-SEPA-CREDITOR-COUNTRY PIC X(2).
               10 WS-SEPA-CREDITOR-ADDR-LINE-1
                                           PIC X(70).
               10 WS-SEPA-CREDITOR-ADDR-LINE-2
                                           PIC X(70).
      *----------------------------------------------------------------*
      * Amount Group                                                   *
      *----------------------------------------------------------------*
           05 WS-SEPA-AMOUNT-GROUP.
               10 WS-SEPA-AMOUNT           PIC 9(13)V99 COMP-3.
               10 WS-SEPA-CURRENCY         PIC X(3).
                   88 SEPA-CURRENCY-EUR    VALUE 'EUR'.
               10 WS-SEPA-CHARGE-BEARER    PIC X(4).
                   88 SEPA-SLEV            VALUE 'SLEV'.
                   88 SEPA-SHAR            VALUE 'SHAR'.
                   88 SEPA-DEBT            VALUE 'DEBT'.
                   88 SEPA-CRED            VALUE 'CRED'.
      *----------------------------------------------------------------*
      * Mandate Group (SDD only — Sequence Type and Mandate Ref)      *
      *----------------------------------------------------------------*
           05 WS-SEPA-MANDATE-GROUP.
               10 WS-SEPA-MANDATE-ID       PIC X(35).
               10 WS-SEPA-MANDATE-SIGN-DATE
                                           PIC X(10).
               10 WS-SEPA-MANDATE-SEQ-TYPE PIC X(4).
                   88 SEPA-SEQ-FRST        VALUE 'FRST'.
                   88 SEPA-SEQ-RCUR        VALUE 'RCUR'.
                   88 SEPA-SEQ-FNAL        VALUE 'FNAL'.
                   88 SEPA-SEQ-OOFF        VALUE 'OOFF'.
               10 WS-SEPA-MANDATE-AMENDED  PIC X(1).
                   88 SEPA-MANDATE-AMND-Y  VALUE 'Y'.
                   88 SEPA-MANDATE-AMND-N  VALUE 'N'.
               10 WS-SEPA-ORIGINAL-CDTR-SCHEME-ID
                                           PIC X(35).
               10 WS-SEPA-ORIGINAL-MNDT-ID PIC X(35).
      *----------------------------------------------------------------*
      * Remittance Information                                        *
      *----------------------------------------------------------------*
           05 WS-SEPA-REMITTANCE.
               10 WS-SEPA-REMIT-UNSTRUCT   PIC X(140).
               10 WS-SEPA-REMIT-CREDITOR-REF
                                           PIC X(35).
               10 WS-SEPA-REMIT-REF-TYPE   PIC X(4).
               10 WS-SEPA-REMIT-ISSUER     PIC X(35).
      *----------------------------------------------------------------*
      * Purpose Code                                                   *
      *----------------------------------------------------------------*
           05 WS-SEPA-PURPOSE              PIC X(4).
      *----------------------------------------------------------------*
      * Regulatory Reporting                                           *
      *----------------------------------------------------------------*
           05 WS-SEPA-REGULATORY.
               10 WS-SEPA-REG-REPORT-CODE  PIC X(10).
               10 WS-SEPA-REG-COUNTRY      PIC X(2).
               10 WS-SEPA-REG-INFO         PIC X(140).
      *----------------------------------------------------------------*
      * Payment Information ID and End-to-End ID                      *
      *----------------------------------------------------------------*
           05 WS-SEPA-PMT-INFO-ID          PIC X(35).
           05 WS-SEPA-END-TO-END-ID        PIC X(35).
           05 WS-SEPA-TXN-ID               PIC X(35).
           05 WS-SEPA-UETR                 PIC X(36).
      *----------------------------------------------------------------*
      * Service Level and Local Instrument                            *
      *----------------------------------------------------------------*
           05 WS-SEPA-SVC-LEVEL            PIC X(4).
               88 SEPA-SVC-SEPA            VALUE 'SEPA'.
               88 SEPA-SVC-URGP            VALUE 'URGP'.
           05 WS-SEPA-LOCAL-INSTRUMENT     PIC X(35).
      *----------------------------------------------------------------*
      * WS-SEPA-VALIDATION-FLAGS                                      *
      * Field presence and rule validation indicators                 *
      *----------------------------------------------------------------*
       01 WS-SEPA-VALIDATION-FLAGS.
           05 WS-SEPA-VAL-MSG-TYPE         PIC X(1).
               88 SEPA-MSG-TYPE-PRESENT    VALUE 'Y'.
               88 SEPA-MSG-TYPE-ABSENT     VALUE 'N'.
           05 WS-SEPA-VAL-MSG-ID           PIC X(1).
               88 SEPA-MSG-ID-PRESENT      VALUE 'Y'.
               88 SEPA-MSG-ID-ABSENT       VALUE 'N'.
           05 WS-SEPA-VAL-CTRL-SUM         PIC X(1).
               88 SEPA-CTRL-SUM-VALID      VALUE 'Y'.
               88 SEPA-CTRL-SUM-INVALID    VALUE 'N'.
           05 WS-SEPA-VAL-IBAN-DEBTOR      PIC X(1).
               88 SEPA-IBAN-DEBTOR-OK      VALUE 'Y'.
               88 SEPA-IBAN-DEBTOR-FAIL    VALUE 'N'.
           05 WS-SEPA-VAL-IBAN-CREDITOR    PIC X(1).
               88 SEPA-IBAN-CREDITOR-OK    VALUE 'Y'.
               88 SEPA-IBAN-CREDITOR-FAIL  VALUE 'N'.
           05 WS-SEPA-VAL-CURRENCY         PIC X(1).
               88 SEPA-CCY-VALID           VALUE 'Y'.
               88 SEPA-CCY-INVALID         VALUE 'N'.
           05 WS-SEPA-VAL-MANDATE          PIC X(1).
               88 SEPA-MANDATE-PRESENT     VALUE 'Y'.
               88 SEPA-MANDATE-ABSENT      VALUE 'N'.
           05 WS-SEPA-VAL-OVERALL          PIC X(1).
               88 SEPA-MSG-VALID           VALUE 'Y'.
               88 SEPA-MSG-INVALID         VALUE 'N'.
           05 WS-SEPA-VAL-ERROR-CODE       PIC X(8).
           05 WS-SEPA-VAL-ERROR-TEXT       PIC X(80).
      *----------------------------------------------------------------*
      * WS-SEPA-PARSE-WORK                                            *
      * Working storage for ISO 20022 XML parsing                     *
      *----------------------------------------------------------------*
       01 WS-SEPA-PARSE-WORK.
           05 WS-SEPA-PARSE-POS            PIC S9(4) COMP.
           05 WS-SEPA-PARSE-LEN            PIC S9(4) COMP.
           05 WS-SEPA-XML-BUFFER           PIC X(4096).
           05 WS-SEPA-XML-ELEMENT          PIC X(64).
           05 WS-SEPA-XML-ATTR-NAME        PIC X(64).
           05 WS-SEPA-XML-ATTR-VALUE       PIC X(256).
           05 WS-SEPA-XML-ELEMENT-VALUE    PIC X(256).
           05 WS-SEPA-PARSE-DEPTH          PIC S9(4) COMP.
           05 WS-SEPA-PARSE-RC             PIC S9(4) COMP.
               88 SEPA-PARSE-OK            VALUE 0.
               88 SEPA-PARSE-WARN          VALUE 4.
               88 SEPA-PARSE-ERROR         VALUE 8.
               88 SEPA-PARSE-FATAL         VALUE 12.
