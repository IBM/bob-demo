      *----------------------------------------------------------------*
      * CICSRESP.CPY - CICS RESP/RESP2 Codes and ABEND Definitions   *
      * ACME Global Payments - Error Handling Working Storage         *
      * IBM Enterprise COBOL for z/OS 6.4                             *
      * Used by: All CICS-attached payment programs                   *
      *----------------------------------------------------------------*
       01 WS-CICS-RESPONSE.
      *----------------------------------------------------------------*
      * CICS RESP and RESP2 return code fields                        *
      * Populated via RESP/RESP2 options on EXEC CICS commands        *
      *----------------------------------------------------------------*
           05 WS-CICS-RESP                  PIC S9(8) COMP.
           05 WS-CICS-RESP2                 PIC S9(8) COMP.
      *----------------------------------------------------------------*
      * EIB copies — set from DFHEIBLK at program entry               *
      *----------------------------------------------------------------*
           05 WS-CICS-EIBRESP               PIC S9(8) COMP.
           05 WS-CICS-EIBRESP2              PIC S9(8) COMP.
      *----------------------------------------------------------------*
      * Standard CICS RESP code 88-levels                             *
      * Values match DFHRESP symbolic constants per CICS TS 5.6      *
      *----------------------------------------------------------------*
               88 CICS-RESP-NORMAL          VALUE 0.
               88 CICS-RESP-ERROR           VALUE 1.
               88 CICS-RESP-RDATT           VALUE 2.
               88 CICS-RESP-WRBRK           VALUE 3.
               88 CICS-RESP-EOF             VALUE 4.
               88 CICS-RESP-EODS            VALUE 5.
               88 CICS-RESP-EOC             VALUE 6.
               88 CICS-RESP-INBFMH          VALUE 7.
               88 CICS-RESP-ENDINPT         VALUE 8.
               88 CICS-RESP-NONVAL          VALUE 9.
               88 CICS-RESP-NOSTART         VALUE 10.
               88 CICS-RESP-TERMIDERR       VALUE 11.
               88 CICS-RESP-FILENOTFOUND    VALUE 12.
               88 CICS-RESP-NOTFND          VALUE 13.
               88 CICS-RESP-DUPREC          VALUE 14.
               88 CICS-RESP-DUPKEY          VALUE 15.
               88 CICS-RESP-INVREQ          VALUE 16.
               88 CICS-RESP-IOERR           VALUE 17.
               88 CICS-RESP-NOSPACE         VALUE 18.
               88 CICS-RESP-NOTOPEN         VALUE 19.
               88 CICS-RESP-ENDFILE         VALUE 20.
               88 CICS-RESP-ILLOGIC         VALUE 21.
               88 CICS-RESP-LENGERR         VALUE 22.
               88 CICS-RESP-QZERO           VALUE 23.
               88 CICS-RESP-SIGNAL          VALUE 24.
               88 CICS-RESP-LOCKOUT         VALUE 25.
               88 CICS-RESP-TABLEERR        VALUE 26.
               88 CICS-RESP-TSIOERR         VALUE 27.
               88 CICS-RESP-MAPFAIL         VALUE 28.
               88 CICS-RESP-ITEMERR         VALUE 29.
               88 CICS-RESP-PGMIDERR        VALUE 30.
               88 CICS-RESP-TRANSIDERR      VALUE 31.
               88 CICS-RESP-ENDDATA         VALUE 32.
               88 CICS-RESP-INVTSREQ        VALUE 33.
               88 CICS-RESP-EXPIRED         VALUE 34.
               88 CICS-RESP-RETPAGE         VALUE 35.
               88 CICS-RESP-RTEFAIL         VALUE 36.
               88 CICS-RESP-RTESOME         VALUE 37.
               88 CICS-RESP-TSBUSY          VALUE 38.
               88 CICS-RESP-SYSIDERR        VALUE 39.
               88 CICS-RESP-ISCINVREQ       VALUE 40.
               88 CICS-RESP-ENQBUSY         VALUE 41.
               88 CICS-RESP-ENVDEFERR       VALUE 42.
               88 CICS-RESP-IGREQCD         VALUE 43.
               88 CICS-RESP-SESSIONERR      VALUE 44.
               88 CICS-RESP-SYSBUSY         VALUE 45.
               88 CICS-RESP-SESSBUSY        VALUE 46.
               88 CICS-RESP-NOTALLOC        VALUE 47.
               88 CICS-RESP-CBIDERR         VALUE 48.
               88 CICS-RESP-INVEXREQ        VALUE 49.
               88 CICS-RESP-INVPARTNSET     VALUE 50.
               88 CICS-RESP-INVPARTN        VALUE 51.
               88 CICS-RESP-PARTNFAIL       VALUE 52.
      *----------------------------------------------------------------*
      * CICS transaction and program identifiers for diagnostic use   *
      *----------------------------------------------------------------*
           05 WS-CICS-TRAN-ID               PIC X(4).
           05 WS-CICS-PROGRAM-ID            PIC X(8).
           05 WS-CICS-TASK-NUMBER           PIC S9(7) COMP-3.
           05 WS-CICS-APPLID                PIC X(8).
           05 WS-CICS-SYSID                 PIC X(4).
      *----------------------------------------------------------------*
      * ABEND Code Definitions                                        *
      *----------------------------------------------------------------*
       01 WS-ABEND-CODE                     PIC X(4).
      *----------------------------------------------------------------*
      * Standard IBM/CICS ABEND codes                                 *
      *----------------------------------------------------------------*
               88 CICS-ABEND-ASRA           VALUE 'ASRA'.
               88 CICS-ABEND-ASRB           VALUE 'ASRB'.
               88 CICS-ABEND-AICA           VALUE 'AICA'.
               88 CICS-ABEND-AEI0           VALUE 'AEI0'.
               88 CICS-ABEND-AEIV           VALUE 'AEIV'.
               88 CICS-ABEND-ATNI           VALUE 'ATNI'.
               88 CICS-ABEND-AKCP           VALUE 'AKCP'.
      *----------------------------------------------------------------*
      * ACME Custom ABEND codes — HPMT series                         *
      *----------------------------------------------------------------*
      * HPMT - Payment processing failure                             *
      *        Raised by PMTFX / PMTCANON on unrecoverable state      *
               88 HPMT-ABEND                VALUE 'HPMT'.
      *----------------------------------------------------------------*
      * HROU - Routing failure                                        *
      *        Triggered when MAP_REGISTRY returns no rows after       *
      *        retry exhausted in NET750 paragraph 3100               *
               88 HROU-ABEND                VALUE 'HROU'.
      *----------------------------------------------------------------*
      * HVAL - Validation abend                                       *
      *        Triggered by PMTVALUK / PMTVALEU / PMTVALUS on         *
      *        unrecoverable message format error                      *
               88 HVAL-ABEND                VALUE 'HVAL'.
      *----------------------------------------------------------------*
      * HCAN - Canonical processing abend                             *
      *        Triggered by PMTCANON on DB2 severe error (SQLCODE      *
      *        <= -911 after rollback and retry exhausted)             *
               88 HCAN-ABEND                VALUE 'HCAN'.
      *----------------------------------------------------------------*
      * HFXR - FX rate abend                                         *
      *        Triggered when FX-RATE-STALE detected and no           *
      *        fallback rate is available from WS-FX-RATE-RESPONSE    *
               88 HFXR-ABEND                VALUE 'HFXR'.
      *----------------------------------------------------------------*
      * HAUD - Audit write failure                                    *
      *        Triggered when PMTAUDIT cannot write to AUDIT_LOG      *
      *        after CICS WRITEQ failure (TSIOERR or NOSPACE)         *
               88 HAUD-ABEND                VALUE 'HAUD'.
      *----------------------------------------------------------------*
      * ABEND context — populated before EXEC CICS ABEND              *
      *----------------------------------------------------------------*
       01 WS-ABEND-CONTEXT.
           05 WS-ABEND-PROGRAM              PIC X(8).
           05 WS-ABEND-PARAGRAPH            PIC X(32).
           05 WS-ABEND-REASON               PIC X(80).
           05 WS-ABEND-TIMESTAMP            PIC X(19).
           05 WS-ABEND-PAYMENT-REF          PIC X(35).
           05 WS-ABEND-RESP-AT-FAIL         PIC S9(8) COMP.
           05 WS-ABEND-RESP2-AT-FAIL        PIC S9(8) COMP.
      *----------------------------------------------------------------*
      * CICS Error Detail — full diagnostic message (256 chars)       *
      *----------------------------------------------------------------*
       01 WS-CICS-ERROR-DETAIL              PIC X(256).
      *----------------------------------------------------------------*
      * CICS Error Response Text — short form for display maps        *
      *----------------------------------------------------------------*
       01 WS-CICS-RESP-WORK.
           05 WS-CICS-RESP-TEXT             PIC X(32).
           05 WS-CICS-RESP-SEVERITY         PIC X(8).
               88 CICS-SEV-INFO             VALUE 'INFO    '.
               88 CICS-SEV-WARNING          VALUE 'WARNING '.
               88 CICS-SEV-ERROR            VALUE 'ERROR   '.
               88 CICS-SEV-SEVERE           VALUE 'SEVERE  '.
           05 WS-CICS-RETRY-COUNT           PIC S9(4) COMP.
           05 WS-CICS-MAX-RETRIES           PIC S9(4) COMP.
               88 CICS-RETRY-EXHAUSTED      VALUE 3.
           05 WS-CICS-LAST-CMD             PIC X(32).
