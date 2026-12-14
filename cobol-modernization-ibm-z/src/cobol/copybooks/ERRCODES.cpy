      *----------------------------------------------------------------*
      * COPYBOOK : ERRCODES.CPY                                       *
      * SYSTEM   : ACME GLOBAL PAYMENTS - MAINFRAME CICS/TS           *
      * PURPOSE  : ERROR CODES, RETURN CODES, PAYMENT STATUS VALUES   *
      *            AND CICS ABEND CODE DEFINITIONS VIA 88-LEVELS.    *
      * AUTHOR   : ACME SMIS PAYMENTS TEAM                            *
      * DATE     : 2024-01-15                                         *
      * VERSION  : 2.0                                                *
      *----------------------------------------------------------------*
      * PROGRAMS USING THIS COPYBOOK:                                  *
      *   PMTINIT  PMTVAL  PMTROUTE  NET750  PMTOUT  PMTAUDIT         *
      *----------------------------------------------------------------*
      *
      *----------------------------------------------------------------*
      *    SECTION 1: STANDARD RETURN CODES                           *
      *    CONFORMS TO IBM STANDARD RC CONVENTIONS                    *
      *    0=SUCCESS 4=WARNING 8=ERROR 12=FATAL 16=ABEND             *
      *----------------------------------------------------------------*
       01  WS-RETURN-CODE            PIC S9(04) COMP.
               88  RC-SUCCESS        VALUE    0.
               88  RC-WARNING        VALUE    4.
               88  RC-ERROR          VALUE    8.
               88  RC-FATAL          VALUE   12.
               88  RC-ABEND          VALUE   16.
      *
      *----------------------------------------------------------------*
      *    SECTION 2: PAYMENT LIFECYCLE STATUS VALUES                 *
      *    STATUS TRANSITIONS: RCVD -> VALD -> RTGD -> TFRM -> DISP  *
      *    FAILURE PATH:       ANY STATE -> FAIL                      *
      *    RECOVERY PATH:      FAIL -> RETR -> (RESUME FROM RTGD)     *
      *----------------------------------------------------------------*
       01  WS-PAYMENT-STATUS         PIC X(04) VALUE SPACES.
               88  PMT-STATUS-RECEIVED   VALUE 'RCVD'.
               88  PMT-STATUS-VALIDATED  VALUE 'VALD'.
               88  PMT-STATUS-ROUTED     VALUE 'RTGD'.
               88  PMT-STATUS-TRANSFORMED
                                         VALUE 'TFRM'.
               88  PMT-STATUS-DISPATCHED VALUE 'DISP'.
               88  PMT-STATUS-FAILED     VALUE 'FAIL'.
               88  PMT-STATUS-CANCELLED  VALUE 'CANC'.
               88  PMT-STATUS-RETRY      VALUE 'RETR'.
               88  PMT-STATUS-SUSPENDED  VALUE 'SUSP'.
               88  PMT-STATUS-PENDING-AUTH
                                         VALUE 'PAUT'.
      *
      *----------------------------------------------------------------*
      *    SECTION 3: PAYMENT ERROR CODES (8-CHARACTER)              *
      *    POPULATED INTO PMT-AUDIT WHEN RC-ERROR OR RC-FATAL SET    *
      *----------------------------------------------------------------*
       01  WS-ERROR-CODE             PIC X(08) VALUE SPACES.
      *       ---- VALIDATION ERRORS (E-VAL-xxx) --------------------*
               88  PMT-ERR-INVALID-BIC   VALUE 'EVALBIC1'.
               88  PMT-ERR-INVALID-IBAN  VALUE 'EVALIBAN'.
               88  PMT-ERR-INVALID-CCY   VALUE 'EVALCCY1'.
               88  PMT-ERR-INVALID-DATE  VALUE 'EVALDATE'.
               88  PMT-ERR-INVALID-AMT   VALUE 'EVALAMT1'.
               88  PMT-ERR-MISSING-FIELD VALUE 'EVALMFLD'.
               88  PMT-ERR-FIELD-TOO-LONG
                                         VALUE 'EVALFLEN'.
               88  PMT-ERR-AMOUNT-LIMIT  VALUE 'EVALLIMT'.
               88  PMT-ERR-CUTOFF        VALUE 'EVALCOFF'.
      *           PAYMENT RECEIVED AFTER NETWORK CUTOFF TIME
               88  PMT-ERR-FUTURE-DATE   VALUE 'EVALFUTD'.
               88  PMT-ERR-DUPLICATE-PMT VALUE 'EVALDUPL'.
      *       ---- ROUTING ERRORS (E-RTG-xxx) ----------------------*
               88  PMT-ERR-NO-MAP-FOUND  VALUE 'ERTGNOMP'.
      *           NO WTX MAP FOUND IN MAP_REGISTRY FOR THIS CORRIDOR
               88  PMT-ERR-MAP-CHAIN-LOOP
                                         VALUE 'ERTGLOOP'.
      *           CIRCULAR REFERENCE DETECTED IN MAP CHAIN
               88  PMT-ERR-NO-CORRIDOR   VALUE 'ERTGCORR'.
               88  PMT-ERR-ROUTING-LIMIT VALUE 'ERTGLMT1'.
               88  PMT-ERR-INACTIVE-MAP  VALUE 'ERTGIMAP'.
      *       ---- COMPLIANCE ERRORS (E-CMP-xxx) -------------------*
               88  PMT-ERR-SANCTIONS-HIT VALUE 'ECMPSANC'.
      *           PAYMENT MATCHED OFAC / HMT / EU SANCTIONS LIST
               88  PMT-ERR-AML-HIGH-RISK VALUE 'ECMPAMLH'.
               88  PMT-ERR-DUAL-AUTH-REQ VALUE 'ECMPDUAL'.
               88  PMT-ERR-PEP-REVIEW    VALUE 'ECMPPEP1'.
               88  PMT-ERR-CTRY-EMBARGO  VALUE 'ECMPEMB1'.
      *       ---- INFRASTRUCTURE ERRORS (E-INF-xxx) ---------------*
               88  PMT-ERR-DB2-ERROR     VALUE 'EINFDB21'.
               88  PMT-ERR-CICS-ERROR    VALUE 'EINFCICS'.
               88  PMT-ERR-TIMEOUT       VALUE 'EINFTOUT'.
               88  PMT-ERR-QUEUE-FULL    VALUE 'EINFQFLL'.
               88  PMT-ERR-MQ-ERROR      VALUE 'EINFMQ01'.
               88  PMT-ERR-WTX-ERROR     VALUE 'EINFWTX1'.
      *       ---- INTERNAL / PROGRAM ERRORS (E-PGM-xxx) -----------*
               88  PMT-ERR-INTERNAL      VALUE 'EPGMINT1'.
               88  PMT-ERR-BAD-STATE     VALUE 'EPGMSTAT'.
               88  PMT-ERR-NULL-POINTER  VALUE 'EPGMNULL'.
      *
      *----------------------------------------------------------------*
      *    SECTION 4: RESERVED VARIABLE                               *
      *    RESERVED FOR FUTURE USE - PHASE 3 ENHANCEMENT             *
      *----------------------------------------------------------------*
       01  WS-SPARE-FLAG             PIC X VALUE SPACES.
      *
      *----------------------------------------------------------------*
      *    SECTION 5: ERROR MESSAGE TEXT                              *
      *    POPULATED BY ERROR HANDLER BEFORE RETURNING TO CALLER      *
      *----------------------------------------------------------------*
       01  WS-ERROR-MSG-TEXT         PIC X(80) VALUE SPACES.
       01  WS-ERROR-PROGRAM          PIC X(08) VALUE SPACES.
       01  WS-ERROR-PARAGRAPH        PIC X(30) VALUE SPACES.
      *
      *----------------------------------------------------------------*
      *    SECTION 6: CICS STANDARD RESPONSE AND REASON CODES        *
      *    SEE CICS TS 5.6 APPLICATION PROGRAMMING REFERENCE         *
      *----------------------------------------------------------------*
       01  WS-CICS-RESP              PIC S9(08) COMP VALUE ZEROS.
       01  WS-CICS-RESP2             PIC S9(08) COMP VALUE ZEROS.
      *
      *    DFHRESP SYMBOLIC VALUES FOR COMMON CICS CONDITIONS
       01  WS-CICS-COND-DEFS.
           05  WS-DFHRESP-NORMAL     PIC S9(08) COMP VALUE     0.
           05  WS-DFHRESP-ERROR      PIC S9(08) COMP VALUE    16.
           05  WS-DFHRESP-RDATT      PIC S9(08) COMP VALUE    22.
           05  WS-DFHRESP-WRBRK      PIC S9(08) COMP VALUE    34.
           05  WS-DFHRESP-EOF        PIC S9(08) COMP VALUE    36.
           05  WS-DFHRESP-EODS       PIC S9(08) COMP VALUE    38.
           05  WS-DFHRESP-EOC        PIC S9(08) COMP VALUE    40.
           05  WS-DFHRESP-INBFMH     PIC S9(08) COMP VALUE    42.
           05  WS-DFHRESP-ENDINPT    PIC S9(08) COMP VALUE    44.
           05  WS-DFHRESP-NONVAL     PIC S9(08) COMP VALUE    46.
           05  WS-DFHRESP-NOSTART    PIC S9(08) COMP VALUE    48.
           05  WS-DFHRESP-TERMERR    PIC S9(08) COMP VALUE    81.
           05  WS-DFHRESP-ROLLEDBACK PIC S9(08) COMP VALUE    82.
           05  WS-DFHRESP-END        PIC S9(08) COMP VALUE    83.
           05  WS-DFHRESP-DISABLED   PIC S9(08) COMP VALUE    84.
           05  WS-DFHRESP-ITEM       PIC S9(08) COMP VALUE    85.
           05  WS-DFHRESP-NOTAUTH    PIC S9(08) COMP VALUE    70.
           05  WS-DFHRESP-NOTFND     PIC S9(08) COMP VALUE    13.
           05  WS-DFHRESP-DUPREC     PIC S9(08) COMP VALUE    14.
           05  WS-DFHRESP-DUPKEY     PIC S9(08) COMP VALUE    15.
           05  WS-DFHRESP-IOERR      PIC S9(08) COMP VALUE    17.
           05  WS-DFHRESP-NOSPACE    PIC S9(08) COMP VALUE    18.
           05  WS-DFHRESP-NOTOPEN    PIC S9(08) COMP VALUE    19.
           05  WS-DFHRESP-ENDFILE    PIC S9(08) COMP VALUE    20.
           05  WS-DFHRESP-ILLOGIC    PIC S9(08) COMP VALUE    21.
           05  WS-DFHRESP-LENGERR    PIC S9(08) COMP VALUE    22.
           05  WS-DFHRESP-QZERO      PIC S9(08) COMP VALUE    23.
           05  WS-DFHRESP-SIGNAL     PIC S9(08) COMP VALUE    24.
           05  WS-DFHRESP-QBUSY      PIC S9(08) COMP VALUE    25.
           05  WS-DFHRESP-ITEMERR    PIC S9(08) COMP VALUE    26.
           05  WS-DFHRESP-PGMIDERR   PIC S9(08) COMP VALUE    27.
           05  WS-DFHRESP-TRANSIDERR PIC S9(08) COMP VALUE    28.
           05  WS-DFHRESP-ENDDATA    PIC S9(08) COMP VALUE    29.
           05  WS-DFHRESP-INVREQ     PIC S9(08) COMP VALUE    16.
           05  WS-DFHRESP-SYSIDERR   PIC S9(08) COMP VALUE    53.
           05  WS-DFHRESP-ISCINVREQ  PIC S9(08) COMP VALUE    54.
           05  WS-DFHRESP-ENVDEFERR  PIC S9(08) COMP VALUE    56.
      *
      *----------------------------------------------------------------*
      *    SECTION 7: CICS ABEND CODES (4-CHARACTER)                 *
      *    ISSUED VIA EXEC CICS ABEND ABCODE(WS-ABEND-CODE)          *
      *----------------------------------------------------------------*
       01  WS-ABEND-CODE             PIC X(04) VALUE SPACES.
      *       ---- IBM STANDARD CICS ABEND CODES -------------------*
               88  ABEND-ASRA        VALUE 'ASRA'.
      *           PROGRAM INTERRUPT - E.G. DATA EXCEPTION (0C7)
               88  ABEND-ASRB        VALUE 'ASRB'.
      *           PROGRAM INTERRUPT - OPERATION EXCEPTION (0C1)
               88  ABEND-AICA        VALUE 'AICA'.
      *           RUNAWAY TASK - INTERVAL CONTROL EXPIRY
               88  ABEND-AEI0        VALUE 'AEI0'.
      *           EXEC INTERFACE NOT INITIALISED
               88  ABEND-AEIV        VALUE 'AEIV'.
      *           INVALID CICS EXEC INTERFACE CALL
               88  ABEND-ATNI        VALUE 'ATNI'.
      *           TERMINAL NOT AVAILABLE / LOST TERMINAL
      *       ---- ACME CUSTOM PAYMENT ABEND CODES ----------------*
               88  ABEND-HPMT        VALUE 'HPMT'.
      *           UNRECOVERABLE ERROR IN PAYMENT PROCESSING CORE
               88  ABEND-HROU        VALUE 'HROU'.
      *           UNRECOVERABLE ERROR IN PAYMENT ROUTING ENGINE
               88  ABEND-HVAL        VALUE 'HVAL'.
      *           UNRECOVERABLE ERROR IN PAYMENT VALIDATION
               88  ABEND-HCAN        VALUE 'HCAN'.
      *           UNRECOVERABLE ERROR IN CANONICAL PROCESSING
      *
      *----------------------------------------------------------------*
      * END OF ERRCODES.CPY                                            *
      *----------------------------------------------------------------*
