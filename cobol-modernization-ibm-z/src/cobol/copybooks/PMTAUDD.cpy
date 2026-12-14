      *----------------------------------------------------------------*
      * PMTAUDD.CPY - Payment Audit Record Layout                    *
      * ACME Global Payments - Audit Trail Working Storage            *
      * IBM Enterprise COBOL for z/OS 6.4                             *
      *                                                               *
      * Written by PMTOUT (UPDATE) and PMTAUDIT (INSERT).            *
      * READ by PMTRECON only.                                        *
      * PMTARCH reads and archives records older than 90 days.       *
      *                                                               *
      * Used by: PMTAUDIT, PMTOUT, PMTARCH                           *
      *----------------------------------------------------------------*
       01 WS-AUDIT-RECORD.
      *----------------------------------------------------------------*
      * Audit Record Identifier (system-generated, 20 chars)         *
      *----------------------------------------------------------------*
           05 WS-AUD-ID                     PIC X(20).
      *----------------------------------------------------------------*
      * Payment Reference — matches WS-FLD20-TXN-REF in SWIFTFLD     *
      *----------------------------------------------------------------*
           05 WS-AUD-PAYMENT-REF            PIC X(35).
      *----------------------------------------------------------------*
      * Originating Program and Paragraph                            *
      *----------------------------------------------------------------*
           05 WS-AUD-PROGRAM-NAME           PIC X(8).
           05 WS-AUD-PARAGRAPH              PIC X(32).
      *----------------------------------------------------------------*
      * Audit Action Type                                             *
      *----------------------------------------------------------------*
           05 WS-AUD-ACTION                 PIC X(16).
               88 AUD-INSERT                VALUE 'INSERT          '.
               88 AUD-UPDATE                VALUE 'UPDATE          '.
               88 AUD-DELETE                VALUE 'DELETE          '.
               88 AUD-SELECT                VALUE 'SELECT          '.
               88 AUD-CALL                  VALUE 'CALL            '.
               88 AUD-RETURN                VALUE 'RETURN          '.
      *----------------------------------------------------------------*
      * Audit Timestamp — ISO 8601 extended format with microseconds  *
      * YYYY-MM-DDTHH:MM:SS.mmmmmm                                    *
      *----------------------------------------------------------------*
           05 WS-AUD-TIMESTAMP              PIC X(26).
      *----------------------------------------------------------------*
      * Country and Payment Type Classification                       *
      *----------------------------------------------------------------*
           05 WS-AUD-COUNTRY                PIC X(2).
           05 WS-AUD-PMT-TYPE               PIC X(10).
      *----------------------------------------------------------------*
      * User and Terminal Identification (from EIB)                  *
      *----------------------------------------------------------------*
           05 WS-AUD-USER-ID                PIC X(8).
           05 WS-AUD-TERMINAL               PIC X(8).
      *----------------------------------------------------------------*
      * Before and After Values — serialised field content            *
      * JSON or delimited format — populated by PMTOUT on UPDATE      *
      *----------------------------------------------------------------*
           05 WS-AUD-BEFORE-VAL             PIC X(256).
           05 WS-AUD-AFTER-VAL              PIC X(256).
      *----------------------------------------------------------------*
      * Audit Result Code                                             *
      *----------------------------------------------------------------*
           05 WS-AUD-RESULT-CODE            PIC X(4).
               88 AUD-SUCCESS               VALUE '0000'.
               88 AUD-WARNING               VALUE '0004'.
               88 AUD-ERROR                 VALUE '0008'.
               88 AUD-FATAL                 VALUE '0012'.
      *----------------------------------------------------------------*
      * Supplementary Notes — free-text diagnostic information        *
      *----------------------------------------------------------------*
           05 WS-AUD-NOTES                  PIC X(512).
      *----------------------------------------------------------------*
      * WS-AUDIT-WORK                                                 *
      * Working storage for audit record construction                 *
      *----------------------------------------------------------------*
       01 WS-AUDIT-WORK.
      *----------------------------------------------------------------*
      * Sequential counter — used to generate WS-AUD-ID              *
      * Initialised at program entry from AUDIT_SEQ DB2 sequence      *
      *----------------------------------------------------------------*
           05 WS-AUD-SEQ-COUNTER            PIC 9(10) COMP.
      *----------------------------------------------------------------*
      * Batch Identifier — used by PMTARCH for batch archival         *
      *----------------------------------------------------------------*
           05 WS-AUD-BATCH-ID               PIC X(16).
      *----------------------------------------------------------------*
      * Write completion flag — checked after PMTAUDIT CALL returns   *
      *----------------------------------------------------------------*
           05 WS-AUD-WRITE-FLAG             PIC X(1).
               88 AUD-WRITE-PENDING         VALUE 'P'.
               88 AUD-WRITE-COMPLETE        VALUE 'C'.
               88 AUD-WRITE-FAILED          VALUE 'F'.
      *----------------------------------------------------------------*
      * Audit Buffer — staging area before PMTAUDIT CALL              *
      *----------------------------------------------------------------*
           05 WS-AUD-STAGE-BUFFER           PIC X(512).
           05 WS-AUD-STAGE-LEN              PIC S9(4) COMP.
      *----------------------------------------------------------------*
      * Retry tracking for TSIOERR / NOSPACE conditions              *
      *----------------------------------------------------------------*
           05 WS-AUD-RETRY-COUNT            PIC S9(4) COMP.
           05 WS-AUD-MAX-RETRIES            PIC S9(4) COMP.
               88 AUD-RETRY-EXHAUSTED       VALUE 3.
      *----------------------------------------------------------------*
      * Archive status flags — used by PMTARCH only                   *
      *----------------------------------------------------------------*
           05 WS-AUD-ARCH-STATUS            PIC X(1).
               88 AUD-ARCH-PENDING          VALUE 'P'.
               88 AUD-ARCH-COMPLETE         VALUE 'C'.
               88 AUD-ARCH-SKIPPED          VALUE 'S'.
      *----------------------------------------------------------------*
      * Archive eligibility age threshold (days)                     *
      * Records with timestamp older than 90 days are eligible        *
      *----------------------------------------------------------------*
           05 WS-AUD-ARCH-AGE-DAYS          PIC S9(4) COMP.
               88 AUD-ARCH-AGE-THRESHOLD    VALUE 90.
           05 WS-AUD-ARCH-CUTOFF-DATE       PIC X(10).
      *----------------------------------------------------------------*
      * PMTRECON read work — used for reconciliation queries          *
      *----------------------------------------------------------------*
           05 WS-AUD-RECON-FROM-DATE        PIC X(10).
           05 WS-AUD-RECON-TO-DATE          PIC X(10).
           05 WS-AUD-RECON-ROWS-READ        PIC 9(10) COMP.
           05 WS-AUD-RECON-ROWS-MATCHED     PIC 9(10) COMP.
           05 WS-AUD-RECON-ROWS-FAILED      PIC 9(10) COMP.
