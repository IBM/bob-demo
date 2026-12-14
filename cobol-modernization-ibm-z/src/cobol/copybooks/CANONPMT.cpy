      *----------------------------------------------------------------*
      * COPYBOOK : CANONPMT.CPY                                       *
      * SYSTEM   : ACME GLOBAL PAYMENTS - MAINFRAME CICS/TS           *
      * PURPOSE  : CANONICAL PAYMENT OBJECT - CENTRAL DATA STRUCTURE  *
      *            PASSED BETWEEN ALL PAYMENT PROCESSING PROGRAMS.    *
      *            CONFORMS TO ISO 20022 PAIN.001 CANONICAL FORM.     *
      * AUTHOR   : ACME SMIS PAYMENTS TEAM                            *
      * DATE     : 2024-01-15                                         *
      * VERSION  : 2.1                                                *
      *----------------------------------------------------------------*
      * PROGRAMS USING THIS COPYBOOK:                                  *
      *   PMTINIT  - PAYMENT INITIALISATION                            *
      *   PMTVAL   - PAYMENT VALIDATION                                *
      *   PMTROUTE - PAYMENT ROUTING                                   *
      *   NET750   - NETWORK TRANSFORMATION / DISPATCH                 *
      *   PMTOUT   - PAYMENT OUTPUT HANDLER                            *
      *   PMTAUDIT - AUDIT TRAIL WRITER                                *
      *----------------------------------------------------------------*
       01  WS-CANONICAL-PAYMENT.
      *----------------------------------------------------------------*
      *    SECTION 1: PAYMENT MESSAGE HEADER                          *
      *    CONTAINS IDENTIFICATION, TYPE, TIMING AND STATUS FIELDS    *
      *----------------------------------------------------------------*
           05  PMT-HEADER.
               10  PMT-MSG-ID        PIC X(35).
      *           UNIQUE MESSAGE ID - UETR FORMAT (ISO 20022)
               10  PMT-MSG-TYPE      PIC X(12).
      *           VALUES: SWIFT-MT103 SEPA-CREDIT FEDWIRE BACS CHAPS
               10  PMT-CREATION-DATE PIC X(10).
      *           FORMAT: CCYY-MM-DD
               10  PMT-CREATION-TIME PIC X(08).
      *           FORMAT: HH:MM:SS
               10  PMT-PRIORITY      PIC X(04).
      *           VALUES: URGP NORM BATC
               10  PMT-STATUS        PIC X(04).
      *           SEE ERRCODES.CPY FOR 88-LEVEL CONDITION NAMES
               10  PMT-FRAUD-FLAG    PIC X(01).
      *           Y = FRAUD ALERT RAISED  N = CLEAN
               10  PMT-COMPLIANCE-HOLD
                                     PIC X(01).
      *           Y = HELD FOR COMPLIANCE REVIEW  N = CLEAR
               10  PMT-SEQUENCE-NO   PIC 9(10) COMP.
      *           INTERNAL SEQUENCE COUNTER - NOT EXTERNALLY VISIBLE
               10  PMT-BATCH-ID      PIC X(20).
      *           BATCH IDENTIFIER IF PART OF BULK SUBMISSION
               10  PMT-END-TO-END-ID PIC X(35).
      *           END-TO-END REFERENCE SUPPLIED BY ORIGINATOR
               10  PMT-FILLER-HDR    PIC X(04).
      *----------------------------------------------------------------*
      *    SECTION 2: DEBTOR (ORDERING PARTY / PAYER)                 *
      *----------------------------------------------------------------*
           05  PMT-DEBTOR.
               10  PMT-DBT-NAME      PIC X(140).
      *           FULL LEGAL NAME OF DEBTOR
               10  PMT-DBT-ACCT.
                   15  PMT-DBT-ACCT-IBAN
                                     PIC X(34).
                   15  PMT-DBT-ACCT-OTHER
                                     PIC X(34).
                   15  PMT-DBT-ACCT-TYPE
                                     PIC X(04).
      *               IBAN BBAN OTHR
               10  PMT-DBT-BIC       PIC X(11).
      *           ISO 9362 BIC - 8 OR 11 CHARACTERS
               10  PMT-DBT-COUNTRY   PIC X(02).
      *           ISO 3166-1 ALPHA-2
               10  PMT-DBT-ADDR.
                   15  PMT-DBT-ADDR1  PIC X(70).
                   15  PMT-DBT-ADDR2  PIC X(70).
                   15  PMT-DBT-ADDR3  PIC X(70).
                   15  PMT-DBT-POSTCODE
                                     PIC X(16).
               10  PMT-DBT-AGENT-BIC PIC X(11).
      *           DEBTOR'S FINANCIAL INSTITUTION BIC
               10  PMT-DBT-LEI       PIC X(20).
      *           LEGAL ENTITY IDENTIFIER (ISO 17442)
               10  PMT-DBT-FILLER    PIC X(06).
      *----------------------------------------------------------------*
      *    SECTION 3: CREDITOR (BENEFICIARY / PAYEE)                  *
      *----------------------------------------------------------------*
           05  PMT-CREDITOR.
               10  PMT-CDT-NAME      PIC X(140).
      *           FULL LEGAL NAME OF CREDITOR
               10  PMT-CDT-ACCT.
                   15  PMT-CDT-ACCT-IBAN
                                     PIC X(34).
                   15  PMT-CDT-ACCT-OTHER
                                     PIC X(34).
                   15  PMT-CDT-ACCT-TYPE
                                     PIC X(04).
               10  PMT-CDT-BIC       PIC X(11).
               10  PMT-CDT-COUNTRY   PIC X(02).
               10  PMT-CDT-ADDR.
                   15  PMT-CDT-ADDR1  PIC X(70).
                   15  PMT-CDT-ADDR2  PIC X(70).
                   15  PMT-CDT-ADDR3  PIC X(70).
                   15  PMT-CDT-POSTCODE
                                     PIC X(16).
               10  PMT-CDT-AGENT-BIC PIC X(11).
      *           CREDITOR'S FINANCIAL INSTITUTION BIC
               10  PMT-CDT-LEI       PIC X(20).
               10  PMT-CDT-FILLER    PIC X(06).
      *----------------------------------------------------------------*
      *    SECTION 4: PAYMENT AMOUNT AND CURRENCY                     *
      *    ALL MONETARY AMOUNTS STORED AS PACKED DECIMAL (COMP-3)     *
      *    WITH IMPLICIT 2 DECIMAL PLACES UNLESS NOTED                *
      *----------------------------------------------------------------*
           05  PMT-AMOUNT.
               10  PMT-INSTD-AMT     PIC S9(13)V99 COMP-3.
      *           INSTRUCTED AMOUNT (ORIGINATOR CURRENCY)
               10  PMT-INSTD-CCY     PIC X(03).
      *           ISO 4217 CURRENCY CODE
               10  PMT-STTLM-AMT     PIC S9(13)V99 COMP-3.
      *           SETTLEMENT AMOUNT (CORRESPONDENT CURRENCY)
               10  PMT-STTLM-CCY     PIC X(03).
               10  PMT-CHGS-AMT      PIC S9(09)V99 COMP-3.
      *           TOTAL CHARGES AMOUNT
               10  PMT-CHGS-CCY      PIC X(03).
               10  PMT-CHGS-BEARER   PIC X(04).
      *           SLEV CRED DEBT SHAR
               10  PMT-FX-RATE       PIC S9(07)V9(10) COMP-3.
      *           EXCHANGE RATE APPLIED (10 DECIMAL PLACES)
               10  PMT-FX-RATE-TYPE  PIC X(04).
      *           SPOT FORW AGRD INDI
               10  PMT-FX-CONTRACT   PIC X(35).
      *           FX DEAL REFERENCE IF AGREED RATE
               10  PMT-VALUE-DATE    PIC X(10).
      *           REQUESTED VALUE DATE CCYY-MM-DD
               10  PMT-AMT-FILLER    PIC X(05).
      *----------------------------------------------------------------*
      *    SECTION 5: ROUTING INFORMATION                              *
      *    POPULATED BY PMTROUTE USING MAP_REGISTRY LOOKUP            *
      *----------------------------------------------------------------*
           05  PMT-ROUTING.
               10  PMT-INBOUND-MAP   PIC X(64).
      *           WTX MAP NAME FOR INBOUND TRANSFORMATION
               10  PMT-OUTBOUND-MAP  PIC X(64).
      *           WTX MAP NAME FOR OUTBOUND TRANSFORMATION
               10  PMT-SOURCE-CNTRY  PIC X(02).
      *           ISO 3166-1 SOURCE COUNTRY
               10  PMT-DEST-CNTRY    PIC X(02).
      *           ISO 3166-1 DESTINATION COUNTRY
               10  PMT-PAYMENT-TYPE  PIC X(08).
      *           SWIFT SEPA FEDWIRE BACS CHAPS FASTER
               10  PMT-FORMAT-CODE   PIC X(08).
      *           MT103 PAIN001 CFONB ACH CHAPSFPS
               10  PMT-ROUTING-TS    PIC X(26).
      *           ROUTING DECISION TIMESTAMP ISO 8601
               10  PMT-CORRIDOR-CODE PIC X(06).
      *           COUNTRY-PAIR CORRIDOR E.G. GBDE USSG HKAU
               10  PMT-CLEARING-SYS  PIC X(08).
      *           TARGET2 EURO1 FEDACH BACS FPS CHAPS
               10  PMT-RTG-FILLER    PIC X(04).
      *----------------------------------------------------------------*
      *    SECTION 6: COMPLIANCE SCREENING RESULTS                    *
      *    POPULATED BY SANCTIONS AND AML SCREENING ENGINES           *
      *----------------------------------------------------------------*
           05  PMT-COMPLIANCE.
               10  PMT-SANCT-STATUS  PIC X(04).
      *           PASS FAIL PEND REVW
               10  PMT-SANCT-REF     PIC X(20).
      *           REFERENCE FROM SANCTIONS SCREENING ENGINE
               10  PMT-AML-SCORE     PIC S9(03)V99 COMP-3.
      *           AML RISK SCORE 0.00 - 999.99
               10  PMT-AML-BAND      PIC X(01).
      *           L = LOW  M = MEDIUM  H = HIGH  U = UNSCORED
               10  PMT-DUAL-AUTH-REQ PIC X(01).
      *           Y = DUAL AUTHORISATION REQUIRED  N = NOT REQUIRED
               10  PMT-AUTHORISER-ID PIC X(08).
      *           USER ID OF SECOND AUTHORISER IF DUAL AUTH
               10  PMT-WATCHLIST-HIT PIC X(01).
      *           Y = WATCHLIST MATCH FOUND  N = CLEAN
               10  PMT-PEP-FLAG      PIC X(01).
      *           Y = POLITICALLY EXPOSED PERSON INVOLVED
               10  PMT-CTRY-RISK     PIC X(01).
      *           H = HIGH RISK COUNTRY  L = LOW  M = MEDIUM
               10  PMT-COMP-FILLER   PIC X(03).
      *----------------------------------------------------------------*
      *    SECTION 7: AUDIT TRAIL                                      *
      *    TIMESTAMPS AND PROGRAM CHAIN FOR END-TO-END TRACEABILITY   *
      *----------------------------------------------------------------*
           05  PMT-AUDIT.
               10  PMT-RCVD-TS       PIC X(26).
      *           TIMESTAMP PAYMENT FIRST RECEIVED - ISO 8601
               10  PMT-VALD-TS       PIC X(26).
      *           TIMESTAMP VALIDATION COMPLETED
               10  PMT-RTGD-TS       PIC X(26).
      *           TIMESTAMP ROUTING DECISION MADE
               10  PMT-TFRM-TS       PIC X(26).
      *           TIMESTAMP TRANSFORMATION COMPLETED
               10  PMT-DISP-TS       PIC X(26).
      *           TIMESTAMP PAYMENT DISPATCHED TO NETWORK
               10  PMT-PROG-CHAIN.
      *           CHAIN OF COBOL PROGRAMS THAT PROCESSED THIS PAYMENT
                   15  PMT-PROG-ENTRY
                         OCCURS 10 TIMES
                         INDEXED BY PMT-PROG-IDX.
                       20  PMT-PROG-NAME
                                     PIC X(08).
      *               PROGRAM NAME 8 CHARS E.G. PMTINIT
                       20  PMT-PROG-RC   PIC S9(04) COMP.
      *               RETURN CODE FROM THIS PROGRAM
               10  PMT-ORIG-USERID   PIC X(08).
      *           TSO/CICS USERID WHO INITIATED THE PAYMENT
               10  PMT-TERM-ID       PIC X(04).
      *           CICS TERMINAL ID
               10  PMT-TRAN-ID       PIC X(04).
      *           CICS TRANSACTION ID
               10  PMT-TASK-NO       PIC 9(07) COMP-3.
      *           CICS TASK NUMBER FOR THIS EXECUTION
               10  PMT-AUDIT-FILLER  PIC X(06).
      *----------------------------------------------------------------*
      * END OF CANONPMT.CPY                                            *
      *----------------------------------------------------------------*
