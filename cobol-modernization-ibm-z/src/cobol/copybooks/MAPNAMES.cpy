      *----------------------------------------------------------------*
      * COPYBOOK : MAPNAMES.CPY                                       *
      * SYSTEM   : ACME GLOBAL PAYMENTS - MAINFRAME CICS/TS           *
      * PURPOSE  : WTX MAP NAME CONSTANTS AND EVENT-DRIVEN ROUTING    *
      *            TABLE FOR DYNAMIC TRANSFORMATION DISPATCH.         *
      * AUTHOR   : ACME SMIS PAYMENTS TEAM                            *
      * DATE     : 2024-01-15                                         *
      * VERSION  : 1.7                                                *
      *----------------------------------------------------------------*
      *                                                                *
      * EVENT-TABLE-DRIVEN ROUTING PATTERN:                           *
      *                                                                *
      * THE WS-EVENT-TABLE IS LOADED AT PROGRAM INITIALISATION FROM   *
      * SMISDBA.MAP_REGISTRY (SEE DBATBLS.CPY). EACH ENTRY DEFINES    *
      * A WTX MAP NAME, ITS EXECUTION PRIORITY, ACTIVE/INACTIVE       *
      * STATUS, AND AN OPTIONAL CHAIN-NEXT POINTER WHICH ALLOWS       *
      * SEQUENTIAL MAP EXECUTION (E.G. ENRICH -> VALIDATE -> OUTPUT). *
      *                                                                *
      * THE DYNAMIC CALL MECHANISM RESOLVES THE MAP PROGRAM AT RUN    *
      * TIME BY MOVING THE PROGRAM NAME INTO WS-MAP-PROGRAM AND THEN  *
      * EXECUTING: CALL WS-MAP-PROGRAM USING WS-CANONICAL-PAYMENT     *
      *                                                                *
      * THIS AVOIDS STATIC LINK-EDIT DEPENDENCIES AND ALLOWS NEW MAP  *
      * PROGRAMS TO BE DEPLOYED WITHOUT RECOMPILING THE ROUTER.       *
      *                                                                *
      *----------------------------------------------------------------*
      *    SECTION 1: INBOUND MAP NAME CONSTANTS                      *
      *    THESE MAPS TRANSFORM NETWORK-FORMAT MESSAGES TO CANONICAL  *
      *----------------------------------------------------------------*
      *
      * SWIFT MT103 INBOUND - UNITED KINGDOM
       77  MAP-SWIFT-MT103-UK-IN     PIC X(64)
               VALUE 'SWIFT_MT103_UK_TO_CANONICAL'.
      *
      * SWIFT MT103 INBOUND - GERMANY
       77  MAP-SWIFT-MT103-DE-IN     PIC X(64)
               VALUE 'SWIFT_MT103_DE_TO_CANONICAL'.
      *
      * SEPA CREDIT TRANSFER INBOUND - GERMANY (PAIN.001.003.03)
       77  MAP-SEPA-CREDIT-DE-IN     PIC X(64)
               VALUE 'SEPA_CRED_DE_TO_CANONICAL'.
      *
      * FEDWIRE FUNDS TRANSFER INBOUND - UNITED STATES
       77  MAP-FEDWIRE-US-IN         PIC X(64)
               VALUE 'FEDWIRE_US_TO_CANONICAL'.
      *
      * BACS PAYMENT INBOUND - UNITED KINGDOM
       77  MAP-BACS-UK-IN            PIC X(64)
               VALUE 'BACS_UK_TO_CANONICAL'.
      *
      *----------------------------------------------------------------*
      *    SECTION 2: OUTBOUND MAP NAME CONSTANTS                     *
      *    THESE MAPS TRANSFORM CANONICAL FORMAT TO NETWORK OUTPUT    *
      *----------------------------------------------------------------*
      *
      * CANONICAL TO SWIFT - SINGAPORE
       77  MAP-CANON-SWIFT-SG-OUT    PIC X(64)
               VALUE 'CANONICAL_TO_SWIFT_SG'.
      *
      * CANONICAL TO SWIFT - HONG KONG
       77  MAP-CANON-SWIFT-HK-OUT    PIC X(64)
               VALUE 'CANONICAL_TO_SWIFT_HK'.
      *
      * CANONICAL TO SEPA CREDIT TRANSFER - FRANCE (PAIN.001.001.09)
       77  MAP-CANON-SEPA-FR-OUT     PIC X(64)
               VALUE 'CANONICAL_TO_SEPA_FR'.
      *
      * CANONICAL TO ISO 20022 PACS.008 - AUSTRALIA
       77  MAP-CANON-ISO20022-AU-OUT PIC X(64)
               VALUE 'CANONICAL_TO_ISO20022_AU'.
      *
      * CANONICAL TO FEDWIRE - UNITED STATES
       77  MAP-CANON-FEDWIRE-US-OUT  PIC X(64)
               VALUE 'CANONICAL_TO_FEDWIRE_US'.
      *
      * CANONICAL TO CHAPS - UNITED KINGDOM
       77  MAP-CANON-CHAPS-UK-OUT    PIC X(64)
               VALUE 'CANONICAL_TO_CHAPS_UK'.
      *
      *----------------------------------------------------------------*
      *    SECTION 3: EVENT-DRIVEN ROUTING TABLE                      *
      *    LOADED FROM SMISDBA.MAP_REGISTRY AT PMTROUTE INITIALISE    *
      *----------------------------------------------------------------*
       01  WS-EVENT-TABLE.
           05  WS-EVENT-ENTRY
                   OCCURS 20 TIMES
                   INDEXED BY WS-EVENT-IDX.
      *
      *           NAME OF THE WTX MAP TO EXECUTE FOR THIS EVENT
               10  WS-EVT-MAP-NAME   PIC X(64).
      *
      *           EXECUTION PRIORITY: 01=HIGHEST 99=LOWEST
               10  WS-EVT-PRIORITY   PIC 99.
      *
      *           Y = ENTRY IS ACTIVE AND ELIGIBLE FOR DISPATCH
      *           N = INACTIVE - SKIPPED DURING ROUTING SEARCH
               10  WS-EVT-ACTIVE     PIC X(01).
      *
      *           IF NON-SPACES: NAME OF THE NEXT MAP IN CHAIN.
      *           ALLOWS SEQUENTIAL MULTI-STEP TRANSFORMATION.
      *           SPACES INDICATE END OF CHAIN.
               10  WS-EVT-CHAIN-NEXT PIC X(64).
      *
      *----------------------------------------------------------------*
      *    SECTION 4: EVENT TABLE WORKING VARIABLES                   *
      *----------------------------------------------------------------*
      *
      * COUNT OF ACTIVE ENTRIES LOADED FROM MAP_REGISTRY
       77  WS-EVENT-COUNT            PIC 99 VALUE ZEROS.
      *
      * HOLDS THE RESOLVED WTX MAP NAME FOR CURRENT TRANSACTION
       77  WS-CURRENT-MAP            PIC X(64) VALUE SPACES.
      *
      * *** DYNAMIC CALL TARGET - CRITICAL ROUTING VARIABLE ***
      * THIS FIELD IS POPULATED WITH THE COBOL PROGRAM NAME THAT
      * WRAPS THE WTX MAP EXECUTION (E.G. 'WTXRUN  ' OR MAP-SPECIFIC
      * STUB SUCH AS 'MSWMT103').
      * USED AS DYNAMIC CALL TARGET IN NET750 PARA-4200 AND PMTROUTE.
      * SYNTAX: CALL WS-MAP-PROGRAM USING WS-CANONICAL-PAYMENT
       77  WS-MAP-PROGRAM            PIC X(32) VALUE SPACES.
      *
      * SECONDARY CALL TARGET - USED FOR CHAIN-NEXT RESOLUTION
      * POPULATED WHEN WS-EVT-CHAIN-NEXT IS NON-SPACE
       77  WS-CALL-TARGET            PIC X(32) VALUE SPACES.
      *
      *----------------------------------------------------------------*
      *    SECTION 5: ROUTING SEARCH CONTROL VARIABLES                *
      *----------------------------------------------------------------*
      *
      * SEARCH RETURN FLAG: Y = MATCHING ENTRY FOUND  N = NOT FOUND
       77  WS-MAP-FOUND-FLAG         PIC X(01) VALUE 'N'.
      *
      * INDEX OF MATCHING EVENT TABLE ENTRY (1-20)
       77  WS-MATCHED-EVT-IDX        PIC 99 VALUE ZEROS.
      *
      * LOOP DETECTION COUNTER - MAX CHAIN DEPTH = 10
       77  WS-CHAIN-DEPTH            PIC 99 VALUE ZEROS.
       77  WS-CHAIN-MAX-DEPTH        PIC 99 VALUE 10.
      *
      *----------------------------------------------------------------*
      * END OF MAPNAMES.CPY                                            *
      *----------------------------------------------------------------*
