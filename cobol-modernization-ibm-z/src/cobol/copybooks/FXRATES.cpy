      *----------------------------------------------------------------*
      * FXRATES.CPY - FX Rate Request / Response Structures           *
      * ACME Global Payments - Currency Conversion Working Storage    *
      * IBM Enterprise COBOL for z/OS 6.4                             *
      *                                                               *
      * WS-FX-RATE-RESPONSE populated by PMTFX.cbl — called          *
      * dynamically from NET750 paragraph 4200 via WS-MAP-PROGRAM     *
      *                                                               *
      * Used by: NET750, PMTFX, PMTCANON                              *
      *----------------------------------------------------------------*
       01 WS-FX-RATE-REQUEST.
      *----------------------------------------------------------------*
      * Source Currency and Amount                                    *
      *----------------------------------------------------------------*
           05 WS-FX-FROM-CURRENCY           PIC X(3).
           05 WS-FX-TO-CURRENCY             PIC X(3).
      *----------------------------------------------------------------*
      * Rate Date - ISO 8601 format YYYY-MM-DD                        *
      *----------------------------------------------------------------*
           05 WS-FX-RATE-DATE               PIC X(10).
      *----------------------------------------------------------------*
      * Rate Type                                                     *
      *----------------------------------------------------------------*
           05 WS-FX-RATE-TYPE               PIC X(6).
               88 FX-RATE-SPOT              VALUE 'SPOT  '.
               88 FX-RATE-FORWARD           VALUE 'FWRD  '.
               88 FX-RATE-MID               VALUE 'MID   '.
      *----------------------------------------------------------------*
      * Input Amount (source currency)                                *
      *----------------------------------------------------------------*
           05 WS-FX-AMOUNT-IN               PIC 9(13)V99 COMP-3.
      *----------------------------------------------------------------*
      * WS-FX-RATE-RESPONSE                                           *
      * Populated by PMTFX.cbl — called dynamically from NET750       *
      * paragraph 4200 via WS-MAP-PROGRAM                             *
      *----------------------------------------------------------------*
       01 WS-FX-RATE-RESPONSE.
      *----------------------------------------------------------------*
      * Bid / Ask / Mid rates — 8 decimal places for precision        *
      *----------------------------------------------------------------*
           05 WS-FX-BID-RATE                PIC 9(10)V99999999 COMP-3.
           05 WS-FX-ASK-RATE                PIC 9(10)V99999999 COMP-3.
           05 WS-FX-MID-RATE                PIC 9(10)V99999999 COMP-3.
      *----------------------------------------------------------------*
      * Converted Output Amount                                       *
      *----------------------------------------------------------------*
           05 WS-FX-AMOUNT-OUT              PIC 9(13)V99 COMP-3.
      *----------------------------------------------------------------*
      * Rate Source Identifier (e.g. REUTERS, BLOOMBERG, INTERNAL)   *
      *----------------------------------------------------------------*
           05 WS-FX-RATE-SOURCE             PIC X(8).
      *----------------------------------------------------------------*
      * Rate Timestamp — ISO 8601 format YYYY-MM-DDTHH:MM:SS          *
      *----------------------------------------------------------------*
           05 WS-FX-RATE-TIMESTAMP          PIC X(19).
      *----------------------------------------------------------------*
      * Rate Found Flag                                               *
      *----------------------------------------------------------------*
           05 WS-FX-FOUND-FLAG              PIC X(1).
               88 FX-RATE-FOUND             VALUE 'Y'.
               88 FX-RATE-NOT-FOUND         VALUE 'N'.
      *----------------------------------------------------------------*
      * Rate Currency Staleness Flag                                  *
      * Stale = timestamp exceeds configured FX tolerance window      *
      * If FX-RATE-STALE and no fallback, triggers HFXR abend        *
      *----------------------------------------------------------------*
           05 WS-FX-STALE-FLAG              PIC X(1).
               88 FX-RATE-CURRENT           VALUE 'Y'.
               88 FX-RATE-STALE             VALUE 'N'.
      *----------------------------------------------------------------*
      * FX Response Return Code                                       *
      *----------------------------------------------------------------*
           05 WS-FX-RESPONSE-RC             PIC S9(4) COMP.
               88 FX-RESPONSE-OK            VALUE 0.
               88 FX-RESPONSE-WARN          VALUE 4.
               88 FX-RESPONSE-ERROR         VALUE 8.
               88 FX-RESPONSE-FATAL         VALUE 12.
      *----------------------------------------------------------------*
      * FX Rate Source Detail — populated on error conditions         *
      *----------------------------------------------------------------*
           05 WS-FX-ERROR-CODE              PIC X(8).
           05 WS-FX-ERROR-TEXT              PIC X(80).
      *----------------------------------------------------------------*
      * Forward Rate Tenor — used when FX-RATE-FORWARD is set        *
      *----------------------------------------------------------------*
           05 WS-FX-FWD-TENOR              PIC X(6).
               88 FX-TENOR-1M              VALUE '1M    '.
               88 FX-TENOR-2M              VALUE '2M    '.
               88 FX-TENOR-3M              VALUE '3M    '.
               88 FX-TENOR-6M              VALUE '6M    '.
               88 FX-TENOR-12M             VALUE '12M   '.
      *----------------------------------------------------------------*
      * WS-FX-CONVERSION-WORK                                        *
      * Intermediate calculation working storage                      *
      *----------------------------------------------------------------*
       01 WS-FX-CONVERSION-WORK.
      *----------------------------------------------------------------*
      * Extended precision intermediate calculation accumulator       *
      *----------------------------------------------------------------*
           05 WS-FX-CALC-AMOUNT             PIC 9(13)V9(8) COMP-3.
      *----------------------------------------------------------------*
      * Rounding adjustment — signed to allow positive/negative adj  *
      *----------------------------------------------------------------*
           05 WS-FX-ROUNDING-ADJ            PIC S9(5)V99 COMP-3.
      *----------------------------------------------------------------*
      * Rounding method applied to this conversion                    *
      *----------------------------------------------------------------*
           05 WS-FX-ROUNDING-METHOD         PIC X(8).
               88 FX-ROUND-HALF-UP          VALUE 'HALF-UP '.
               88 FX-ROUND-HALF-DOWN        VALUE 'HALF-DN '.
               88 FX-ROUND-TRUNCATE         VALUE 'TRUNC   '.
      *----------------------------------------------------------------*
      * Number of decimal places for target currency                  *
      *----------------------------------------------------------------*
           05 WS-FX-TARGET-DECIMALS         PIC S9(2) COMP.
      *----------------------------------------------------------------*
      * Conversion audit / diagnostic log entry (256 chars)          *
      *----------------------------------------------------------------*
           05 WS-FX-CONVERSION-LOG          PIC X(256).
      *----------------------------------------------------------------*
      * Pre / post conversion snapshot for audit trail                *
      *----------------------------------------------------------------*
           05 WS-FX-PRE-CONV-AMOUNT         PIC 9(13)V99 COMP-3.
           05 WS-FX-POST-CONV-AMOUNT        PIC 9(13)V99 COMP-3.
           05 WS-FX-RATE-APPLIED            PIC 9(10)V99999999 COMP-3.
