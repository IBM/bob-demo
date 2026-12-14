      *----------------------------------------------------------------*
      * COPYBOOK : DBATBLS.CPY                                       *
      * SYSTEM   : ACME GLOBAL PAYMENTS - MAINFRAME CICS/TS           *
      * PURPOSE  : DB2 TABLE DECLARATIONS (DCLGEN-STYLE) AND HOST     *
      *            VARIABLE GROUPS FOR SMISDBA PAYMENT SCHEMA.        *
      * AUTHOR   : ACME SMIS PAYMENTS TEAM                            *
      * DATE     : 2024-01-15                                         *
      * VERSION  : 1.5                                                *
      *----------------------------------------------------------------*
      * GENERATED FROM: SMISDBA DB2 SCHEMA V4.2                       *
      * SUBSYSTEM : DPAY  PLAN : PMTPLAN  COLLECTION : SMISCOL        *
      *----------------------------------------------------------------*
      *
      *----------------------------------------------------------------*
      *    TABLE DECLARATION: SMISDBA.MAP_REGISTRY                    *
      *    WTX MAP REGISTRATION AND ROUTING CONFIGURATION TABLE       *
      *----------------------------------------------------------------*
           EXEC SQL
               DECLARE SMISDBA.MAP_REGISTRY TABLE
               ( MAP_ID             CHAR(36)      NOT NULL
               , MAP_NAME           VARCHAR(64)   NOT NULL
               , MAP_DESCRIPTION    VARCHAR(256)
               , SOURCE_FORMAT      CHAR(12)      NOT NULL
               , TARGET_FORMAT      CHAR(12)      NOT NULL
               , SOURCE_COUNTRY     CHAR(2)
               , TARGET_COUNTRY     CHAR(2)
               , PAYMENT_TYPE       CHAR(8)
               , INBOUND_FLAG       CHAR(1)       NOT NULL
               , ACTIVE_FLAG        CHAR(1)       NOT NULL
               , PRIORITY_ORDER     SMALLINT      NOT NULL
               , CHAIN_NEXT_MAP     VARCHAR(64)
               , PROGRAM_NAME       CHAR(8)
               , CREATED_BY         CHAR(8)       NOT NULL
               , CREATED_TS         TIMESTAMP     NOT NULL
               , UPDATED_BY         CHAR(8)
               , UPDATED_TS         TIMESTAMP
               , COUNTRY_CODE       CHAR(2)
               )
           END-EXEC.
      *
      *----------------------------------------------------------------*
      *    TABLE DECLARATION: SMISDBA.WAKEDTL                         *
      *    PAYMENT WAKE DETAIL - DEFERRED PROCESSING SCHEDULE TABLE   *
      *----------------------------------------------------------------*
           EXEC SQL
               DECLARE SMISDBA.WAKEDTL TABLE
               ( WAKE_ID            CHAR(36)      NOT NULL
               , PMT_MSG_ID         CHAR(35)      NOT NULL
               , WAKE_TYPE          CHAR(8)       NOT NULL
               , SCHEDULED_TS       TIMESTAMP     NOT NULL
               , EXECUTED_FLAG      CHAR(1)       NOT NULL
               , EXECUTED_TS        TIMESTAMP
               , RETRY_COUNT        SMALLINT      NOT NULL
               , MAX_RETRIES        SMALLINT      NOT NULL
               , PROGRAM_TARGET     CHAR(8)
               , TRAN_ID            CHAR(4)
               , REASON_CODE        CHAR(8)
               , CREATED_TS         TIMESTAMP     NOT NULL
               , CREATED_BY         CHAR(8)       NOT NULL
               )
           END-EXEC.
      *
      *----------------------------------------------------------------*
      *    TABLE DECLARATION: SMISDBA.COUNTRY_RULES                   *
      *    COUNTRY-LEVEL PAYMENT PROCESSING RULES AND CUTOFF TIMES    *
      *----------------------------------------------------------------*
           EXEC SQL
               DECLARE SMISDBA.COUNTRY_RULES TABLE
               ( RULE_ID            CHAR(36)      NOT NULL
               , COUNTRY_CODE       CHAR(2)       NOT NULL
               , PAYMENT_TYPE       CHAR(8)       NOT NULL
               , CUTOFF_TIME        CHAR(5)       NOT NULL
               , CUTOFF_TZ          CHAR(6)       NOT NULL
               , MAX_AMOUNT         DECIMAL(15,2)
               , MIN_AMOUNT         DECIMAL(15,2)
               , DUAL_AUTH_LIMIT    DECIMAL(15,2)
               , SANCTIONS_ENGINE   CHAR(8)
               , AML_ENGINE         CHAR(8)
               , ACTIVE_FLAG        CHAR(1)       NOT NULL
               , EFFECTIVE_DATE     DATE          NOT NULL
               , EXPIRY_DATE        DATE
               , CREATED_TS         TIMESTAMP     NOT NULL
               )
           END-EXEC.
      *
      *----------------------------------------------------------------*
      *    HOST VARIABLE GROUP: DCLMAP-REGISTRY                       *
      *    MATCHES SMISDBA.MAP_REGISTRY COLUMN FOR COLUMN             *
      *----------------------------------------------------------------*
       01  DCLMAP-REGISTRY.
           05  DCMR-MAP-ID           PIC X(36).
           05  DCMR-MAP-NAME         PIC X(64).
           05  DCMR-MAP-NAME-IND     PIC S9(4) COMP.
           05  DCMR-MAP-DESC         PIC X(256).
           05  DCMR-MAP-DESC-IND     PIC S9(4) COMP.
           05  DCMR-SOURCE-FORMAT    PIC X(12).
           05  DCMR-TARGET-FORMAT    PIC X(12).
           05  DCMR-SOURCE-CNTRY     PIC X(02).
           05  DCMR-SOURCE-CNTRY-IND PIC S9(4) COMP.
           05  DCMR-TARGET-CNTRY     PIC X(02).
           05  DCMR-TARGET-CNTRY-IND PIC S9(4) COMP.
           05  DCMR-PAYMENT-TYPE     PIC X(08).
           05  DCMR-PAYMENT-TYPE-IND PIC S9(4) COMP.
           05  DCMR-INBOUND-FLAG     PIC X(01).
           05  DCMR-ACTIVE-FLAG      PIC X(01).
           05  DCMR-PRIORITY-ORDER   PIC S9(4) COMP.
           05  DCMR-CHAIN-NEXT       PIC X(64).
           05  DCMR-CHAIN-NEXT-IND   PIC S9(4) COMP.
           05  DCMR-PROGRAM-NAME     PIC X(08).
           05  DCMR-PROGRAM-NAME-IND PIC S9(4) COMP.
           05  DCMR-CREATED-BY       PIC X(08).
           05  DCMR-CREATED-TS       PIC X(26).
           05  DCMR-UPDATED-BY       PIC X(08).
           05  DCMR-UPDATED-BY-IND   PIC S9(4) COMP.
           05  DCMR-UPDATED-TS       PIC X(26).
           05  DCMR-UPDATED-TS-IND   PIC S9(4) COMP.
           05  DCMR-COUNTRY-CODE     PIC X(02).
           05  DCMR-COUNTRY-CODE-IND PIC S9(4) COMP.
      *
      *----------------------------------------------------------------*
      *    HOST VARIABLE GROUP: DCLWAKEDTL                            *
      *    MATCHES SMISDBA.WAKEDTL COLUMN FOR COLUMN                  *
      *----------------------------------------------------------------*
       01  DCLWAKEDTL.
           05  DCWK-WAKE-ID          PIC X(36).
           05  DCWK-PMT-MSG-ID       PIC X(35).
           05  DCWK-WAKE-TYPE        PIC X(08).
           05  DCWK-SCHEDULED-TS     PIC X(26).
           05  DCWK-EXECUTED-FLAG    PIC X(01).
           05  DCWK-EXECUTED-TS      PIC X(26).
           05  DCWK-EXECUTED-TS-IND  PIC S9(4) COMP.
           05  DCWK-RETRY-COUNT      PIC S9(4) COMP.
           05  DCWK-MAX-RETRIES      PIC S9(4) COMP.
           05  DCWK-PROGRAM-TARGET   PIC X(08).
           05  DCWK-PROGRAM-TGT-IND  PIC S9(4) COMP.
           05  DCWK-TRAN-ID          PIC X(04).
           05  DCWK-TRAN-ID-IND      PIC S9(4) COMP.
           05  DCWK-REASON-CODE      PIC X(08).
           05  DCWK-REASON-CODE-IND  PIC S9(4) COMP.
           05  DCWK-CREATED-TS       PIC X(26).
           05  DCWK-CREATED-BY       PIC X(08).
      *
      *----------------------------------------------------------------*
      *    HOST VARIABLE GROUP: DCLCOUNTRY-RULES                      *
      *    MATCHES SMISDBA.COUNTRY_RULES COLUMN FOR COLUMN            *
      *----------------------------------------------------------------*
       01  DCLCOUNTRY-RULES.
           05  DCCR-RULE-ID          PIC X(36).
           05  DCCR-COUNTRY-CODE     PIC X(02).
           05  DCCR-PAYMENT-TYPE     PIC X(08).
           05  DCCR-CUTOFF-TIME      PIC X(05).
           05  DCCR-CUTOFF-TZ        PIC X(06).
           05  DCCR-MAX-AMOUNT       PIC S9(13)V99 COMP-3.
           05  DCCR-MAX-AMOUNT-IND   PIC S9(4) COMP.
           05  DCCR-MIN-AMOUNT       PIC S9(13)V99 COMP-3.
           05  DCCR-MIN-AMOUNT-IND   PIC S9(4) COMP.
           05  DCCR-DUAL-AUTH-LIMIT  PIC S9(13)V99 COMP-3.
           05  DCCR-DUAL-AUTH-IND    PIC S9(4) COMP.
           05  DCCR-SANCTIONS-ENG    PIC X(08).
           05  DCCR-SANCTIONS-IND    PIC S9(4) COMP.
           05  DCCR-AML-ENGINE       PIC X(08).
           05  DCCR-AML-ENGINE-IND   PIC S9(4) COMP.
           05  DCCR-ACTIVE-FLAG      PIC X(01).
           05  DCCR-EFFECTIVE-DATE   PIC X(10).
           05  DCCR-EXPIRY-DATE      PIC X(10).
           05  DCCR-EXPIRY-DATE-IND  PIC S9(4) COMP.
           05  DCCR-CREATED-TS       PIC X(26).
      *
      *----------------------------------------------------------------*
      *    SQL WORKING STORAGE                                         *
      *----------------------------------------------------------------*
       01  WS-SQLCODE                PIC S9(09) COMP.
       01  WS-SQLERRM                PIC X(70).
      *
      *----------------------------------------------------------------*
      *    INITIALISATION CHECK - ACTIVE MAP COUNT FOR CURRENT COUNTRY *
      *    EXECUTED DURING PROGRAM INITIALISATION TO VERIFY THAT AT   *
      *    LEAST ONE ACTIVE MAP IS CONFIGURED FOR THE PROCESSING       *
      *    COUNTRY BEFORE ACCEPTING PAYMENT TRANSACTIONS.             *
      *----------------------------------------------------------------*
       01  WS-ACTIVE-MAP-COUNT       PIC S9(09) COMP.
      *
           EXEC SQL
               SELECT COUNT(*)
               INTO  :WS-ACTIVE-MAP-COUNT
               FROM   SMISDBA.MAP_REGISTRY
               WHERE  ACTIVE_FLAG  = 'Y'
               AND    COUNTRY_CODE = :WS-COUNTRY-CODE
           END-EXEC.
      *
      *----------------------------------------------------------------*
      *    COUNTRY CODE WORKING VARIABLE (USED IN ABOVE SELECT)       *
      *----------------------------------------------------------------*
       01  WS-COUNTRY-CODE           PIC X(02) VALUE SPACES.
      *
      *----------------------------------------------------------------*
      * END OF DBATBLS.CPY                                             *
      *----------------------------------------------------------------*
