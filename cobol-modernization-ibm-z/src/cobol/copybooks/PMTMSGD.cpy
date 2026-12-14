      *----------------------------------------------------------------*
      * COPYBOOK : PMTMSGD.CPY                                        *
      * SYSTEM   : ACME GLOBAL PAYMENTS - MAINFRAME CICS/TS           *
      * PURPOSE  : PAYMENT MESSAGE HEADER AND DESCRIPTOR LAYOUT.      *
      *            SHARED BETWEEN PMTINIT, NET750, AND PMTOUT.        *
      *            CARRIES ROUTING, TIMING, AND SECURITY CONTEXT      *
      *            FOR EVERY PAYMENT MESSAGE THROUGH THE PIPELINE.    *
      * AUTHOR   : ACME SMIS PAYMENTS TEAM                            *
      * DATE     : 2024-01-15                                         *
      * VERSION  : 1.6                                                *
      *----------------------------------------------------------------*
      * LAYOUT SUMMARY:                                                *
      *   WS-PMT-MSG-DESCRIPTOR                                        *
      *     05 WS-MSG-HEADER      - MESSAGE TYPE, VERSION, ENCODING   *
      *     05 WS-MSG-ROUTING     - SOURCE/DEST, PRIORITY, CHANNEL    *
      *     05 WS-MSG-TIMING      - TIMESTAMPS AND SLA DEADLINE       *
      *     05 WS-MSG-SECURITY    - OPERATOR, SESSION, AUTH LEVEL     *
      *----------------------------------------------------------------*
      *
       01  WS-PMT-MSG-DESCRIPTOR.
      *
      *================================================================*
      *    05 WS-MSG-HEADER                                            *
      *       MESSAGE TYPE IDENTIFICATION AND ENCODING METADATA       *
      *================================================================*
           05  WS-MSG-HEADER.
      *
      *           MESSAGE TYPE CODE - IDENTIFIES PAYMENT SCHEME/FORMAT
      *           VALID VALUES: SWIFT-MT103  SEPA-CREDIT  FEDWIRE
      *                         BACS-STD18   CHAPS-ISO    ISO20022
               10  WS-MSG-TYPE           PIC X(12).
      *
      *           SCHEMA / SPECIFICATION VERSION OF THIS MESSAGE TYPE
      *           EXAMPLES: 2023  003  9.3  22.0
               10  WS-MSG-VERSION        PIC X(04).
      *
      *           BYTE LENGTH OF THE RAW MESSAGE PAYLOAD IN WS-MSG-BODY
      *           USED FOR BUFFER ALLOCATION BEFORE EXEC CICS GET
               10  WS-MSG-LENGTH         PIC 9(08) COMP.
      *
      *           CHARACTER ENCODING OF THE RAW MESSAGE PAYLOAD
      *           VALID VALUES: EBCDIC   UTF-8    ISO-8859 ASCII
               10  WS-MSG-ENCODING       PIC X(08).
      *
      *           MD5 CHECKSUM OF RAW PAYLOAD (HEX STRING 32 CHARS)
      *           VALIDATED ON RECEIPT AND RECALCULATED ON DISPATCH
               10  WS-MSG-CHECKSUM       PIC X(32).
      *
      *           ORIGINAL PAYLOAD SIZE BEFORE ANY TRANSFORMATION
               10  WS-MSG-ORIG-LENGTH    PIC 9(08) COMP.
      *
      *           NUMBER OF TRANSFORMATION STEPS APPLIED TO PAYLOAD
               10  WS-MSG-TRANSFORM-CTR  PIC 9(04) COMP.
      *
      *           COMPRESSION APPLIED: N = NONE  Z = ZLIB  G = GZIP
               10  WS-MSG-COMPRESSION    PIC X(01).
      *
               10  WS-MSG-HDR-FILLER     PIC X(03).
      *
      *================================================================*
      *    05 WS-MSG-ROUTING                                           *
      *       SOURCE AND DESTINATION SYSTEM IDENTIFICATION            *
      *       PLUS PRIORITY, CHANNEL, AND CORRELATION REFERENCE       *
      *================================================================*
           05  WS-MSG-ROUTING.
      *
      *           8-CHAR SOURCE SYSTEM CODE - E.G. PMTINIT  SWFTGWY
               10  WS-SOURCE-SYSTEM      PIC X(08).
      *
      *           8-CHAR DESTINATION SYSTEM CODE - E.G. NET750   PMTOUT
               10  WS-DEST-SYSTEM        PIC X(08).
      *
      *           PAYMENT PRIORITY CODE - DRIVES SLA DEADLINES
      *           AND NETWORK QUEUE SELECTION
               10  WS-PRIORITY-CODE      PIC X(04).
                   88  MSG-PRIORITY-URGENT   VALUE 'URGP'.
      *               SAME-DAY SETTLEMENT - STRICT CUTOFF ENFORCEMENT
                   88  MSG-PRIORITY-NORMAL   VALUE 'NORM'.
      *               STANDARD NEXT-DAY OR VALUE-DATE SETTLEMENT
                   88  MSG-PRIORITY-BATCH    VALUE 'BATC'.
      *               LOW-VALUE BULK - DEFERRED TO NEXT BATCH WINDOW
      *
      *           CHANNEL VIA WHICH THIS MESSAGE ARRIVED
      *           VALID VALUES: CICS     BATCH    MQ       API
               10  WS-CHANNEL-CODE       PIC X(08).
      *
      *           UUID (RFC 4122) CORRELATION ID FOR END-TO-END TRACE
      *           PRESERVED UNCHANGED ACROSS ALL PROGRAM HOPS
               10  WS-CORRELATION-ID     PIC X(36).
      *
      *           REPLY-TO ADDRESS FOR ASYNC RESPONSE ROUTING
               10  WS-REPLY-TO-QUEUE     PIC X(48).
      *
      *           NETWORK IDENTIFIER OF RECEIVING CORRESPONDENT
               10  WS-CORRESP-BIC        PIC X(11).
      *
               10  WS-RTG-FILLER         PIC X(01).
      *
      *================================================================*
      *    05 WS-MSG-TIMING                                            *
      *       MESSAGE LIFECYCLE TIMESTAMPS AND SLA DEADLINE           *
      *       ALL DATE FIELDS: CCYY-MM-DD (10 CHARS)                 *
      *       ALL DATETIME FIELDS: CCYY-MM-DDTHH:MM:SS (19 CHARS)    *
      *================================================================*
           05  WS-MSG-TIMING.
      *
      *           DATE MESSAGE FIRST RECEIVED BY CICS PIPELINE
               10  WS-RECEIVED-DATE      PIC X(10).
      *
      *           TIME MESSAGE FIRST RECEIVED - HH:MM:SS
               10  WS-RECEIVED-TIME      PIC X(08).
      *
      *           SLA DEADLINE - LATEST DISPATCH DATETIME
      *           CALCULATED AS RECEIVED-DATE + SCHEME CUTOFF WINDOW
               10  WS-SLA-DEADLINE       PIC X(19).
      *
      *           DATETIME WHEN FIRST PROCESSING PROGRAM (PMTINIT)
      *           BEGAN WORKING ON THIS MESSAGE INSTANCE
               10  WS-PROCESSING-START   PIC X(19).
      *
      *           DATETIME WHEN FINAL DISPATCH PROGRAM (PMTOUT/NET750)
      *           COMPLETED SENDING THE MESSAGE TO THE NETWORK
               10  WS-PROCESSING-END     PIC X(19).
      *
      *           ELAPSED PROCESSING TIME IN MILLISECONDS (COMP FOR ARITH)
               10  WS-ELAPSED-MS         PIC 9(09) COMP.
      *
      *           REMAINING SLA TIME IN SECONDS AT ROUTING DECISION
               10  WS-SLA-REMAINING-SECS PIC S9(07) COMP.
      *
               10  WS-TIMING-FILLER      PIC X(04).
      *
      *================================================================*
      *    05 WS-MSG-SECURITY                                          *
      *       OPERATOR IDENTITY, TERMINAL, SESSION TOKEN, AUTH LEVEL  *
      *       SECURITY CONTEXT IS VALIDATED BY PMTINIT AND CARRIED    *
      *       FORWARD UNCHANGED THROUGH THE ENTIRE PIPELINE.          *
      *================================================================*
           05  WS-MSG-SECURITY.
      *
      *           RACF / CICS OPERATOR USERID OF INITIATING OPERATOR
      *           MAXIMUM 8 CHARACTERS - SPACE PADDED
               10  WS-OPERATOR-ID        PIC X(08).
      *
      *           CICS TERMINAL ID WHERE TRANSACTION WAS INITIATED
      *           SET TO 'BKGD' FOR BATCH OR MQ-ORIGINATED TRANSACTIONS
               10  WS-TERMINAL-ID        PIC X(08).
      *
      *           SESSION TOKEN - GENERATED BY ACME IAM LAYER
      *           UUID FORMAT - USED TO VALIDATE SESSION CONTINUITY
      *           ACROSS LINKED CICS TRANSACTIONS IN THE PIPELINE
               10  WS-SESSION-TOKEN      PIC X(32).
      *
      *           AUTHORISATION LEVEL REQUIRED FOR THIS MESSAGE TYPE
      *           AND AMOUNT BAND - COMPARED AGAINST OPERATOR PROFILE
               10  WS-AUTH-LEVEL         PIC 9(02).
                   88  AUTH-LEVEL-STANDARD   VALUE  1.
      *               SINGLE OPERATOR AUTHORISATION - ROUTINE PAYMENTS
                   88  AUTH-LEVEL-DUAL       VALUE  2.
      *               DUAL AUTHORISATION - HIGH VALUE OR AML FLAGGED
                   88  AUTH-LEVEL-OVERRIDE   VALUE  9.
      *               SUPERVISOR OVERRIDE - AUDIT LOGGED WITH REASON
      *
      *           ID OF SECOND AUTHORISER IF AUTH-LEVEL-DUAL REQUIRED
      *           SPACES IF AUTH-LEVEL-STANDARD
               10  WS-SECOND-AUTH-ID     PIC X(08).
      *
      *           RACF GROUP OF THE INITIATING OPERATOR
               10  WS-OPERATOR-GROUP     PIC X(08).
      *
      *           SECURITY CLASSIFICATION: PUBLIC RESTRICT CONFID SECRET
               10  WS-SECURITY-CLASS     PIC X(08).
      *
      *           ENCRYPTION KEY REFERENCE FOR PAYLOAD IF ENCRYPTED
               10  WS-ENC-KEY-REF        PIC X(16).
      *
               10  WS-SEC-FILLER         PIC X(04).
      *
      *----------------------------------------------------------------*
      * END OF PMTMSGD.CPY                                             *
      *----------------------------------------------------------------*
