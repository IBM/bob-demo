      *----------------------------------------------------------------*
      * COUNTRYC.CPY - Country, Currency, Network and Payment Type   *
      * constants.                                                    *
      * MOST INCLUDED COPYBOOK: NET750, PMTVALUK, PMTVALEU,          *
      * PMTVALUS, PMTVALSG                                            *
      *                                                               *
      * ACME Global Payments - Routing and Classification Constants   *
      * IBM Enterprise COBOL for z/OS 6.4                             *
      *----------------------------------------------------------------*
       01 WS-COUNTRY-CODES.
      *----------------------------------------------------------------*
      * WS-COUNTRY-CODE - ISO 3166-1 alpha-2 working variable         *
      * Set this field then test the 88-levels in routing logic       *
      *----------------------------------------------------------------*
           05 WS-COUNTRY-CODE               PIC X(2).
      *----------------------------------------------------------------*
      * In-scope country 88-levels                                    *
      *----------------------------------------------------------------*
               88 COUNTRY-UK                VALUE 'GB'.
               88 COUNTRY-GERMANY           VALUE 'DE'.
               88 COUNTRY-FRANCE            VALUE 'FR'.
               88 COUNTRY-USA               VALUE 'US'.
               88 COUNTRY-SINGAPORE         VALUE 'SG'.
               88 COUNTRY-HONG-KONG         VALUE 'HK'.
               88 COUNTRY-AUSTRALIA         VALUE 'AU'.
               88 COUNTRY-JAPAN             VALUE 'JP'.
               88 COUNTRY-CANADA            VALUE 'CA'.
               88 COUNTRY-SWITZERLAND       VALUE 'CH'.
               88 COUNTRY-NETHERLANDS       VALUE 'NL'.
               88 COUNTRY-BELGIUM           VALUE 'BE'.
               88 COUNTRY-SPAIN             VALUE 'ES'.
               88 COUNTRY-ITALY             VALUE 'IT'.
               88 COUNTRY-SWEDEN            VALUE 'SE'.
      *----------------------------------------------------------------*
      * SEPA zone membership — used by PMTVALEU routing decisions     *
      *----------------------------------------------------------------*
               88 COUNTRY-SEPA-ZONE         VALUE 'DE' 'FR' 'NL'
                                                   'BE' 'ES' 'IT'
                                                   'SE' 'CH'.
      *----------------------------------------------------------------*
      * WS-CURRENCY-CODES                                             *
      * ISO 4217 currency code working variable and 88-levels         *
      *----------------------------------------------------------------*
       01 WS-CURRENCY-CODES.
           05 WS-CURRENCY-CODE              PIC X(3).
               88 CCY-GBP                   VALUE 'GBP'.
               88 CCY-EUR                   VALUE 'EUR'.
               88 CCY-USD                   VALUE 'USD'.
               88 CCY-SGD                   VALUE 'SGD'.
               88 CCY-HKD                   VALUE 'HKD'.
               88 CCY-AUD                   VALUE 'AUD'.
               88 CCY-JPY                   VALUE 'JPY'.
               88 CCY-CAD                   VALUE 'CAD'.
               88 CCY-CHF                   VALUE 'CHF'.
               88 CCY-SEK                   VALUE 'SEK'.
      *----------------------------------------------------------------*
      * Zero-decimal currencies — no minor unit (JPY)                 *
      *----------------------------------------------------------------*
               88 CCY-ZERO-DECIMAL          VALUE 'JPY'.
      *----------------------------------------------------------------*
      * SEPA-eligible currencies                                      *
      *----------------------------------------------------------------*
               88 CCY-SEPA-ELIGIBLE         VALUE 'EUR'.
      *----------------------------------------------------------------*
      * WS-PAYMENT-NETWORKS                                           *
      * Payment network identifier — PIC X(10) padded with spaces     *
      *----------------------------------------------------------------*
       01 WS-PAYMENT-NETWORKS.
           05 WS-NETWORK-CODE               PIC X(10).
               88 NET-SWIFT                 VALUE 'SWIFT     '.
               88 NET-SEPA                  VALUE 'SEPA      '.
               88 NET-FEDWIRE               VALUE 'FEDWIRE   '.
               88 NET-BACS                  VALUE 'BACS      '.
               88 NET-CHAPS                 VALUE 'CHAPS     '.
               88 NET-ISO20022              VALUE 'ISO20022  '.
               88 NET-TARGET2               VALUE 'TARGET2   '.
      *----------------------------------------------------------------*
      * WS-PAYMENT-TYPE-CODES                                         *
      * Payment type identifier — PIC X(10) padded with spaces        *
      *----------------------------------------------------------------*
       01 WS-PAYMENT-TYPE-CODES.
           05 WS-PMT-TYPE-CODE              PIC X(10).
               88 PMT-SWIFT-MT103           VALUE 'MT103     '.
               88 PMT-SWIFT-MT202           VALUE 'MT202     '.
               88 PMT-SEPA-SCT              VALUE 'SEPA-SCT  '.
               88 PMT-SEPA-SDD              VALUE 'SEPA-SDD  '.
               88 PMT-SEPA-INST             VALUE 'SEPA-INST '.
               88 PMT-FEDWIRE               VALUE 'FEDWIRE   '.
               88 PMT-BACS                  VALUE 'BACS      '.
               88 PMT-CHAPS                 VALUE 'CHAPS     '.
               88 PMT-ISO-PAIN001           VALUE 'PAIN001   '.
      *----------------------------------------------------------------*
      * WS-COUNTRY-ROUTING                                            *
      * Static routing table — 15 entries one per in-scope country    *
      * Loaded at program initialisation from DFHCOMMAREA or          *
      * hardcoded defaults when MAP_REGISTRY is unavailable           *
      *----------------------------------------------------------------*
       01 WS-COUNTRY-ROUTING.
           05 WS-ROUTING-ENTRY OCCURS 15 TIMES
                               INDEXED BY WS-ROUTING-IDX.
      *----------------------------------------------------------------*
      * 10 WS-RT-COUNTRY — ISO 3166-1 alpha-2 key                     *
      *----------------------------------------------------------------*
               10 WS-RT-COUNTRY             PIC X(2).
      *----------------------------------------------------------------*
      * 10 WS-RT-DEFAULT-CCY — ISO 4217 alpha-3 default currency      *
      *----------------------------------------------------------------*
               10 WS-RT-DEFAULT-CCY         PIC X(3).
      *----------------------------------------------------------------*
      * 10 WS-RT-NETWORK — preferred payment network (10 chars pad)   *
      *----------------------------------------------------------------*
               10 WS-RT-NETWORK             PIC X(10).
      *----------------------------------------------------------------*
      * 10 WS-RT-CUTOFF-TIME — HH:MM:SS local cut-off for same day    *
      *----------------------------------------------------------------*
               10 WS-RT-CUTOFF-TIME         PIC X(8).
      *----------------------------------------------------------------*
      * 10 WS-RT-TIMEZONE — POSIX/tz name (6 chars, e.g. Europe/L)   *
      *----------------------------------------------------------------*
               10 WS-RT-TIMEZONE            PIC X(6).
      *----------------------------------------------------------------*
      * Routing table index bounds — used in SEARCH ALL logic         *
      *----------------------------------------------------------------*
       01 WS-ROUTING-TABLE-WORK.
           05 WS-ROUTING-TABLE-SIZE         PIC S9(4) COMP VALUE 15.
           05 WS-ROUTING-IDX-WORK           PIC S9(4) COMP.
           05 WS-ROUTING-FOUND-FLAG         PIC X(1).
               88 ROUTING-ENTRY-FOUND       VALUE 'Y'.
               88 ROUTING-ENTRY-NOT-FOUND   VALUE 'N'.
      *----------------------------------------------------------------*
      * Cutoff time comparison work fields                            *
      *----------------------------------------------------------------*
       01 WS-CUTOFF-WORK.
           05 WS-CUTOFF-CURRENT-TIME        PIC X(8).
           05 WS-CUTOFF-LIMIT-TIME          PIC X(8).
           05 WS-CUTOFF-STATUS              PIC X(1).
               88 CUTOFF-BEFORE             VALUE 'B'.
               88 CUTOFF-AFTER              VALUE 'A'.
               88 CUTOFF-AT                 VALUE 'E'.
      *----------------------------------------------------------------*
      * Validation working flags — used by PMTVALUK/EU/US/SG          *
      *----------------------------------------------------------------*
       01 WS-ROUTING-VALIDATION-FLAGS.
           05 WS-RV-COUNTRY-VALID           PIC X(1).
               88 RV-COUNTRY-OK             VALUE 'Y'.
               88 RV-COUNTRY-FAIL           VALUE 'N'.
           05 WS-RV-CURRENCY-VALID          PIC X(1).
               88 RV-CURRENCY-OK            VALUE 'Y'.
               88 RV-CURRENCY-FAIL          VALUE 'N'.
           05 WS-RV-NETWORK-VALID           PIC X(1).
               88 RV-NETWORK-OK             VALUE 'Y'.
               88 RV-NETWORK-FAIL           VALUE 'N'.
           05 WS-RV-PMT-TYPE-VALID          PIC X(1).
               88 RV-PMT-TYPE-OK            VALUE 'Y'.
               88 RV-PMT-TYPE-FAIL          VALUE 'N'.
           05 WS-RV-OVERALL-VALID           PIC X(1).
               88 RV-OVERALL-OK             VALUE 'Y'.
               88 RV-OVERALL-FAIL           VALUE 'N'.
           05 WS-RV-ERROR-CODE              PIC X(8).
           05 WS-RV-ERROR-TEXT              PIC X(80).
