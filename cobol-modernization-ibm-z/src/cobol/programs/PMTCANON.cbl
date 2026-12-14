       IDENTIFICATION DIVISION.
       PROGRAM-ID. PMTCANON.
       AUTHOR. ACME GLOBAL PAYMENTS DEVELOPMENT.
       DATE-WRITTEN. 15 MARCH 1998.
      * ═══════════════════════════════════════════════════════════════
      *  PMTCANON - Canonical payment processor - business rules, fraud, 
      *  
      *  CALLED BY: NET750 (CICS XCTL), PMTCPROC
      *  CALLS:     PMTFX (via dynamic CALL), PMTUTILS, PMTERR, PMTNOTIF
      *  
      *  DB2 TABLES: SMISDBA.CANONICAL_SCHEMA, SMISDBA.REFERENCE_DATA, SM
      * ═══════════════════════════════════════════════════════════════
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-370.
       OBJECT-COMPUTER. IBM-370.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * ───────────────────────────────────────────────────────────────
      *  PMTCANON WORKING STORAGE
      * ───────────────────────────────────────────────────────────────
       01  WS-PROGRAM-ID     PIC X(8) VALUE 'PMTCANON'.
       01  WS-RETURN-CODE     PIC S9(4) COMP VALUE ZEROS.
           88  RC-SUCCESS     VALUE 0.
           88  RC-WARNING     VALUE 4.
           88  RC-ERROR       VALUE 8.
           88  RC-FATAL       VALUE 12.
       01  WS-ERROR-CODE      PIC X(8) VALUE SPACES.
       01  WS-ERROR-MSG       PIC X(256) VALUE SPACES.
       01  WS-CICS-RESP       PIC S9(8) COMP VALUE ZEROS.
       01  WS-CICS-RESP2      PIC S9(8) COMP VALUE ZEROS.
           88  CICS-RESP-NORMAL   VALUE 0.
       01  WS-SQLCODE-SAVE    PIC S9(9) COMP VALUE ZEROS.
       01  WS-DB2-NOT-FOUND   PIC X VALUE 'N'.
       01  WS-ABEND-RESP      PIC S9(8) COMP VALUE ZEROS.
       01  WS-COUNTRY-CODE    PIC X(2) VALUE SPACES.
       01  WS-PMT-TYPE-CODE   PIC X(10) VALUE SPACES.
       01  WS-ACTIVE-MAP-COUNT PIC S9(9) COMP VALUE ZEROS.
       COPY CANONPMT.
       COPY ERRCODES.
       COPY COUNTRYC.
       COPY DBATBLS.
       LINKAGE SECTION.
       01  LS-COMMAREA.
           05  LS-PMT-REF     PIC X(35).
           05  LS-COUNTRY     PIC X(2).
           05  LS-PMT-TYPE    PIC X(10).
           05  LS-RETURN-CODE PIC S9(4) COMP.
           05  LS-ERROR-CODE  PIC X(8).
           05  LS-STATUS      PIC X(4).
           05  LS-FILLER      PIC X(452).

       PROCEDURE DIVISION USING LS-COMMAREA.
      * ═══════════════════════════════════════════════════════════════
      *  PROCEDURE DIVISION - PMTCANON
      * ═══════════════════════════════════════════════════════════════
      * ───────────────────────────────────────────────────────────────
      *  0000-MAIN
      *  Canonical processing entry point
      * ───────────────────────────────────────────────────────────────
       0000-MAIN.
           PERFORM 1000-LOAD-CANONICAL-SCHEMA
               THRU 1000-LOAD-CANONICAL-SCHEMA-EXIT
           PERFORM 2000-APPLY-BUSINESS-RULES
               THRU 2000-APPLY-BUSINESS-RULES-EXIT
           PERFORM 3000-FX-CONVERSION-CHECK
               THRU 3000-FX-CONVERSION-CHECK-EXIT
           PERFORM 4000-FRAUD-CHECK
               THRU 4000-FRAUD-CHECK-EXIT
           PERFORM 5000-COMPLIANCE-VALIDATE
               THRU 5000-COMPLIANCE-VALIDATE-EXIT
           PERFORM 6000-ROUTE-OUTBOUND
               THRU 6000-ROUTE-OUTBOUND-EXIT
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE.
       0000-MAIN-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  1000-LOAD-CANONICAL-SCHEMA
      *  Load canonical field definitions from DB2
      * ───────────────────────────────────────────────────────────────
       1000-LOAD-CANONICAL-SCHEMA.
           EXEC SQL
               DECLARE C-CANON-FIELDS CURSOR FOR
               SELECT FIELD_ID, FIELD_NAME, FIELD_GROUP,
                      MANDATORY_FLAG
               FROM   SMISDBA.CANONICAL_SCHEMA
               ORDER BY FIELD_ID
           END-EXEC
           EXEC SQL OPEN C-CANON-FIELDS END-EXEC
           PERFORM UNTIL WS-DB2-NOT-FOUND = 'Y'
               EXEC SQL FETCH C-CANON-FIELDS
                   INTO :WS-FIELD-ID, :WS-FIELD-NAME,
                        :WS-FIELD-GROUP, :WS-MANDATORY-FLAG
               END-EXEC
               EVALUATE SQLCODE
                   WHEN 0    CONTINUE
                   WHEN 100  MOVE 'Y' TO WS-DB2-NOT-FOUND
                   WHEN OTHER PERFORM 9900-DB2-ERROR
                             THRU 9900-DB2-ERROR-EXIT
               END-EVALUATE
           END-PERFORM
           EXEC SQL CLOSE C-CANON-FIELDS END-EXEC
       1000-LOAD-CANONICAL-SCHEMA-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  2000-APPLY-BUSINESS-RULES
      *!STRIP Apply payment business rules - MISLEADING COMMENT TRAP
      * ───────────────────────────────────────────────────────────────
       2000-APPLY-BUSINESS-RULES.
      * Cross-currency SEPA: FX conversion applied if debtor/creditor
      * currencies differ. Rate sourced from PMTFX (Reuters SPOT).
      * NOTE: For EUR-only SEPA, no FX conversion occurs.
      * (Stale comment below - SEPA-INST now also uses FX since 2022)
      * SEPA-INST payments are always EUR - no FX required.
           EVALUATE TRUE
               WHEN PMT-SEPA-SCT
                   IF PMT-INSTD-CCY NOT = PMT-STTLM-CCY
                       MOVE 'Y' TO WS-FX-REQUIRED
                   END-IF
               WHEN PMT-SEPA-INST
                   IF PMT-INSTD-CCY NOT = 'EUR'
                       MOVE 'Y' TO WS-FX-REQUIRED
                   END-IF
               WHEN OTHER
                   CONTINUE
           END-EVALUATE
       2000-APPLY-BUSINESS-RULES-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  3000-FX-CONVERSION-CHECK
      *  Check and invoke FX conversion via dynamic CALL
      * ───────────────────────────────────────────────────────────────
       3000-FX-CONVERSION-CHECK.
           IF WS-FX-REQUIRED = 'Y'
               MOVE 'PMTFX   ' TO WS-MAP-PROGRAM
      *        Dynamic CALL - PMTFX resolved at runtime
               CALL WS-MAP-PROGRAM
                   ON EXCEPTION
                       MOVE 'EPGMPGNF' TO WS-ERROR-CODE
                       MOVE RC-FATAL   TO WS-RETURN-CODE
               END-CALL
           END-IF
       3000-FX-CONVERSION-CHECK-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  4000-FRAUD-CHECK
      *  Fraud detection via PMTCPROC
      * ───────────────────────────────────────────────────────────────
       4000-FRAUD-CHECK.
           EXEC CICS LINK PROGRAM('PMTCPROC')
               COMMAREA(WS-CANONICAL-PAYMENT)
               LENGTH(LENGTH OF WS-CANONICAL-PAYMENT)
               RESP(WS-CICS-RESP) RESP2(WS-CICS-RESP2) END-EXEC
           IF WS-CICS-RESP NOT EQUAL DFHRESP(NORMAL)
               PERFORM 9800-CICS-ERROR THRU 9800-CICS-ERROR-EXIT
           END-IF
           IF PMT-FRAUD-FLAG = 'Y'
               MOVE 'ECMPFRD1' TO WS-ERROR-CODE
               MOVE RC-FATAL   TO WS-RETURN-CODE
               MOVE RC-FATAL   TO LS-RETURN-CODE
               GO TO 0000-MAIN-EXIT
           END-IF
       4000-FRAUD-CHECK-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  5000-COMPLIANCE-VALIDATE
      *  AML and sanctions compliance check
      * ───────────────────────────────────────────────────────────────
       5000-COMPLIANCE-VALIDATE.
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM   SMISDBA.REFERENCE_DATA
               WHERE  REF_TYPE = 'SANCTIONS'
               AND    REF_CODE = :PMT-CDT-BIC
               AND    ACTIVE_FLAG = 'Y'
           END-EXEC
           EVALUATE SQLCODE
               WHEN 0
                   IF WS-ACTIVE-MAP-COUNT > 0
                       MOVE 'Y' TO PMT-COMPLIANCE-HOLD
                       MOVE 'ECMPSANC' TO WS-ERROR-CODE
                       MOVE RC-FATAL TO WS-RETURN-CODE
                   END-IF
               WHEN OTHER
                   PERFORM 9900-DB2-ERROR THRU 9900-DB2-ERROR-EXIT
           END-EVALUATE
       5000-COMPLIANCE-VALIDATE-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  6000-ROUTE-OUTBOUND
      *  Determine outbound routing and set map name
      * ───────────────────────────────────────────────────────────────
       6000-ROUTE-OUTBOUND.
           MOVE 'OUTBOUND' TO WS-DIRECTION
           EXEC CICS LINK PROGRAM('PMTROUTE')
               COMMAREA(WS-ROUTING-WORK)
               LENGTH(512)
               RESP(WS-CICS-RESP) RESP2(WS-CICS-RESP2) END-EXEC
           IF WS-CICS-RESP NOT EQUAL DFHRESP(NORMAL)
               PERFORM 9800-CICS-ERROR THRU 9800-CICS-ERROR-EXIT
           END-IF
           MOVE WS-ROUTING-WORK(1:64) TO PMT-OUTBOUND-MAP.
       6000-ROUTE-OUTBOUND-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  9800-CICS-ERROR
      *  CICS error handler
      * ───────────────────────────────────────────────────────────────
       9800-CICS-ERROR.
           EXEC CICS ABEND ABCODE('HPMT')
               RESP(WS-CICS-RESP) RESP2(WS-CICS-RESP2) END-EXEC.
       9800-CICS-ERROR-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  9900-DB2-ERROR
      *  DB2 error handler
      * ───────────────────────────────────────────────────────────────
       9900-DB2-ERROR.
           EXEC CICS ABEND ABCODE('HCAN')
               RESP(WS-CICS-RESP) RESP2(WS-CICS-RESP2) END-EXEC.
       9900-DB2-ERROR-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10000-VALIDATE-GB-STEP0000
      *  Generated processing step 0 for GB
      * ───────────────────────────────────────────────────────────────
       10000-VALIDATE-GB-STEP0000.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10000-VALIDATE-GB-STEP0000-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10010-PROCESS-DE-STEP0001
      *  Generated processing step 1 for DE
      * ───────────────────────────────────────────────────────────────
       10010-PROCESS-DE-STEP0001.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10010-PROCESS-DE-STEP0001-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10020-CHECK-US-STEP0002
      *  Generated processing step 2 for US
      * ───────────────────────────────────────────────────────────────
       10020-CHECK-US-STEP0002.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10020-CHECK-US-STEP0002-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10030-ENRICH-SG-STEP0003
      *  Generated processing step 3 for SG
      * ───────────────────────────────────────────────────────────────
       10030-ENRICH-SG-STEP0003.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10030-ENRICH-SG-STEP0003-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10040-ROUTE-HK-STEP0004
      *  Generated processing step 4 for HK
      * ───────────────────────────────────────────────────────────────
       10040-ROUTE-HK-STEP0004.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10040-ROUTE-HK-STEP0004-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10050-FORMAT-AU-STEP0005
      *  Generated processing step 5 for AU
      * ───────────────────────────────────────────────────────────────
       10050-FORMAT-AU-STEP0005.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10050-FORMAT-AU-STEP0005-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10060-AUDIT-FR-STEP0006
      *  Generated processing step 6 for FR
      * ───────────────────────────────────────────────────────────────
       10060-AUDIT-FR-STEP0006.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10060-AUDIT-FR-STEP0006-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10070-LOG-JP-STEP0007
      *  Generated processing step 7 for JP
      * ───────────────────────────────────────────────────────────────
       10070-LOG-JP-STEP0007.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10070-LOG-JP-STEP0007-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10080-VALIDATE-GB-STEP0008
      *  Generated processing step 8 for GB
      * ───────────────────────────────────────────────────────────────
       10080-VALIDATE-GB-STEP0008.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10080-VALIDATE-GB-STEP0008-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10090-PROCESS-DE-STEP0009
      *  Generated processing step 9 for DE
      * ───────────────────────────────────────────────────────────────
       10090-PROCESS-DE-STEP0009.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10090-PROCESS-DE-STEP0009-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10100-CHECK-US-STEP0010
      *  Generated processing step 10 for US
      * ───────────────────────────────────────────────────────────────
       10100-CHECK-US-STEP0010.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10100-CHECK-US-STEP0010-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10110-ENRICH-SG-STEP0011
      *  Generated processing step 11 for SG
      * ───────────────────────────────────────────────────────────────
       10110-ENRICH-SG-STEP0011.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10110-ENRICH-SG-STEP0011-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10120-ROUTE-HK-STEP0012
      *  Generated processing step 12 for HK
      * ───────────────────────────────────────────────────────────────
       10120-ROUTE-HK-STEP0012.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10120-ROUTE-HK-STEP0012-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10130-FORMAT-AU-STEP0013
      *  Generated processing step 13 for AU
      * ───────────────────────────────────────────────────────────────
       10130-FORMAT-AU-STEP0013.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10130-FORMAT-AU-STEP0013-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10140-AUDIT-FR-STEP0014
      *  Generated processing step 14 for FR
      * ───────────────────────────────────────────────────────────────
       10140-AUDIT-FR-STEP0014.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10140-AUDIT-FR-STEP0014-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10150-LOG-JP-STEP0015
      *  Generated processing step 15 for JP
      * ───────────────────────────────────────────────────────────────
       10150-LOG-JP-STEP0015.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10150-LOG-JP-STEP0015-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10160-VALIDATE-GB-STEP0016
      *  Generated processing step 16 for GB
      * ───────────────────────────────────────────────────────────────
       10160-VALIDATE-GB-STEP0016.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10160-VALIDATE-GB-STEP0016-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10170-PROCESS-DE-STEP0017
      *  Generated processing step 17 for DE
      * ───────────────────────────────────────────────────────────────
       10170-PROCESS-DE-STEP0017.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10170-PROCESS-DE-STEP0017-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10180-CHECK-US-STEP0018
      *  Generated processing step 18 for US
      * ───────────────────────────────────────────────────────────────
       10180-CHECK-US-STEP0018.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10180-CHECK-US-STEP0018-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10190-ENRICH-SG-STEP0019
      *  Generated processing step 19 for SG
      * ───────────────────────────────────────────────────────────────
       10190-ENRICH-SG-STEP0019.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10190-ENRICH-SG-STEP0019-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10200-ROUTE-HK-STEP0020
      *  Generated processing step 20 for HK
      * ───────────────────────────────────────────────────────────────
       10200-ROUTE-HK-STEP0020.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10200-ROUTE-HK-STEP0020-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10210-FORMAT-AU-STEP0021
      *  Generated processing step 21 for AU
      * ───────────────────────────────────────────────────────────────
       10210-FORMAT-AU-STEP0021.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10210-FORMAT-AU-STEP0021-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10220-AUDIT-FR-STEP0022
      *  Generated processing step 22 for FR
      * ───────────────────────────────────────────────────────────────
       10220-AUDIT-FR-STEP0022.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10220-AUDIT-FR-STEP0022-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10230-LOG-JP-STEP0023
      *  Generated processing step 23 for JP
      * ───────────────────────────────────────────────────────────────
       10230-LOG-JP-STEP0023.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10230-LOG-JP-STEP0023-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10240-VALIDATE-GB-STEP0024
      *  Generated processing step 24 for GB
      * ───────────────────────────────────────────────────────────────
       10240-VALIDATE-GB-STEP0024.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10240-VALIDATE-GB-STEP0024-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10250-PROCESS-DE-STEP0025
      *  Generated processing step 25 for DE
      * ───────────────────────────────────────────────────────────────
       10250-PROCESS-DE-STEP0025.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10250-PROCESS-DE-STEP0025-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10260-CHECK-US-STEP0026
      *  Generated processing step 26 for US
      * ───────────────────────────────────────────────────────────────
       10260-CHECK-US-STEP0026.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10260-CHECK-US-STEP0026-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10270-ENRICH-SG-STEP0027
      *  Generated processing step 27 for SG
      * ───────────────────────────────────────────────────────────────
       10270-ENRICH-SG-STEP0027.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10270-ENRICH-SG-STEP0027-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10280-ROUTE-HK-STEP0028
      *  Generated processing step 28 for HK
      * ───────────────────────────────────────────────────────────────
       10280-ROUTE-HK-STEP0028.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10280-ROUTE-HK-STEP0028-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10290-FORMAT-AU-STEP0029
      *  Generated processing step 29 for AU
      * ───────────────────────────────────────────────────────────────
       10290-FORMAT-AU-STEP0029.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10290-FORMAT-AU-STEP0029-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10300-AUDIT-FR-STEP0030
      *  Generated processing step 30 for FR
      * ───────────────────────────────────────────────────────────────
       10300-AUDIT-FR-STEP0030.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10300-AUDIT-FR-STEP0030-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10310-LOG-JP-STEP0031
      *  Generated processing step 31 for JP
      * ───────────────────────────────────────────────────────────────
       10310-LOG-JP-STEP0031.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10310-LOG-JP-STEP0031-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10320-VALIDATE-GB-STEP0032
      *  Generated processing step 32 for GB
      * ───────────────────────────────────────────────────────────────
       10320-VALIDATE-GB-STEP0032.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10320-VALIDATE-GB-STEP0032-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10330-PROCESS-DE-STEP0033
      *  Generated processing step 33 for DE
      * ───────────────────────────────────────────────────────────────
       10330-PROCESS-DE-STEP0033.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10330-PROCESS-DE-STEP0033-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10340-CHECK-US-STEP0034
      *  Generated processing step 34 for US
      * ───────────────────────────────────────────────────────────────
       10340-CHECK-US-STEP0034.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10340-CHECK-US-STEP0034-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10350-ENRICH-SG-STEP0035
      *  Generated processing step 35 for SG
      * ───────────────────────────────────────────────────────────────
       10350-ENRICH-SG-STEP0035.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10350-ENRICH-SG-STEP0035-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10360-ROUTE-HK-STEP0036
      *  Generated processing step 36 for HK
      * ───────────────────────────────────────────────────────────────
       10360-ROUTE-HK-STEP0036.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10360-ROUTE-HK-STEP0036-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10370-FORMAT-AU-STEP0037
      *  Generated processing step 37 for AU
      * ───────────────────────────────────────────────────────────────
       10370-FORMAT-AU-STEP0037.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10370-FORMAT-AU-STEP0037-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10380-AUDIT-FR-STEP0038
      *  Generated processing step 38 for FR
      * ───────────────────────────────────────────────────────────────
       10380-AUDIT-FR-STEP0038.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10380-AUDIT-FR-STEP0038-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10390-LOG-JP-STEP0039
      *  Generated processing step 39 for JP
      * ───────────────────────────────────────────────────────────────
       10390-LOG-JP-STEP0039.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10390-LOG-JP-STEP0039-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10400-VALIDATE-GB-STEP0040
      *  Generated processing step 40 for GB
      * ───────────────────────────────────────────────────────────────
       10400-VALIDATE-GB-STEP0040.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10400-VALIDATE-GB-STEP0040-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10410-PROCESS-DE-STEP0041
      *  Generated processing step 41 for DE
      * ───────────────────────────────────────────────────────────────
       10410-PROCESS-DE-STEP0041.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10410-PROCESS-DE-STEP0041-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10420-CHECK-US-STEP0042
      *  Generated processing step 42 for US
      * ───────────────────────────────────────────────────────────────
       10420-CHECK-US-STEP0042.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10420-CHECK-US-STEP0042-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10430-ENRICH-SG-STEP0043
      *  Generated processing step 43 for SG
      * ───────────────────────────────────────────────────────────────
       10430-ENRICH-SG-STEP0043.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10430-ENRICH-SG-STEP0043-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10440-ROUTE-HK-STEP0044
      *  Generated processing step 44 for HK
      * ───────────────────────────────────────────────────────────────
       10440-ROUTE-HK-STEP0044.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10440-ROUTE-HK-STEP0044-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10450-FORMAT-AU-STEP0045
      *  Generated processing step 45 for AU
      * ───────────────────────────────────────────────────────────────
       10450-FORMAT-AU-STEP0045.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10450-FORMAT-AU-STEP0045-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10460-AUDIT-FR-STEP0046
      *  Generated processing step 46 for FR
      * ───────────────────────────────────────────────────────────────
       10460-AUDIT-FR-STEP0046.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10460-AUDIT-FR-STEP0046-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10470-LOG-JP-STEP0047
      *  Generated processing step 47 for JP
      * ───────────────────────────────────────────────────────────────
       10470-LOG-JP-STEP0047.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10470-LOG-JP-STEP0047-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10480-VALIDATE-GB-STEP0048
      *  Generated processing step 48 for GB
      * ───────────────────────────────────────────────────────────────
       10480-VALIDATE-GB-STEP0048.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10480-VALIDATE-GB-STEP0048-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10490-PROCESS-DE-STEP0049
      *  Generated processing step 49 for DE
      * ───────────────────────────────────────────────────────────────
       10490-PROCESS-DE-STEP0049.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10490-PROCESS-DE-STEP0049-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10500-CHECK-US-STEP0050
      *  Generated processing step 50 for US
      * ───────────────────────────────────────────────────────────────
       10500-CHECK-US-STEP0050.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10500-CHECK-US-STEP0050-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10510-ENRICH-SG-STEP0051
      *  Generated processing step 51 for SG
      * ───────────────────────────────────────────────────────────────
       10510-ENRICH-SG-STEP0051.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10510-ENRICH-SG-STEP0051-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10520-ROUTE-HK-STEP0052
      *  Generated processing step 52 for HK
      * ───────────────────────────────────────────────────────────────
       10520-ROUTE-HK-STEP0052.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10520-ROUTE-HK-STEP0052-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10530-FORMAT-AU-STEP0053
      *  Generated processing step 53 for AU
      * ───────────────────────────────────────────────────────────────
       10530-FORMAT-AU-STEP0053.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10530-FORMAT-AU-STEP0053-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10540-AUDIT-FR-STEP0054
      *  Generated processing step 54 for FR
      * ───────────────────────────────────────────────────────────────
       10540-AUDIT-FR-STEP0054.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10540-AUDIT-FR-STEP0054-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10550-LOG-JP-STEP0055
      *  Generated processing step 55 for JP
      * ───────────────────────────────────────────────────────────────
       10550-LOG-JP-STEP0055.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10550-LOG-JP-STEP0055-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10560-VALIDATE-GB-STEP0056
      *  Generated processing step 56 for GB
      * ───────────────────────────────────────────────────────────────
       10560-VALIDATE-GB-STEP0056.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10560-VALIDATE-GB-STEP0056-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10570-PROCESS-DE-STEP0057
      *  Generated processing step 57 for DE
      * ───────────────────────────────────────────────────────────────
       10570-PROCESS-DE-STEP0057.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10570-PROCESS-DE-STEP0057-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10580-CHECK-US-STEP0058
      *  Generated processing step 58 for US
      * ───────────────────────────────────────────────────────────────
       10580-CHECK-US-STEP0058.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10580-CHECK-US-STEP0058-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10590-ENRICH-SG-STEP0059
      *  Generated processing step 59 for SG
      * ───────────────────────────────────────────────────────────────
       10590-ENRICH-SG-STEP0059.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10590-ENRICH-SG-STEP0059-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10600-ROUTE-HK-STEP0060
      *  Generated processing step 60 for HK
      * ───────────────────────────────────────────────────────────────
       10600-ROUTE-HK-STEP0060.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10600-ROUTE-HK-STEP0060-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10610-FORMAT-AU-STEP0061
      *  Generated processing step 61 for AU
      * ───────────────────────────────────────────────────────────────
       10610-FORMAT-AU-STEP0061.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10610-FORMAT-AU-STEP0061-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10620-AUDIT-FR-STEP0062
      *  Generated processing step 62 for FR
      * ───────────────────────────────────────────────────────────────
       10620-AUDIT-FR-STEP0062.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10620-AUDIT-FR-STEP0062-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10630-LOG-JP-STEP0063
      *  Generated processing step 63 for JP
      * ───────────────────────────────────────────────────────────────
       10630-LOG-JP-STEP0063.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10630-LOG-JP-STEP0063-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10640-VALIDATE-GB-STEP0064
      *  Generated processing step 64 for GB
      * ───────────────────────────────────────────────────────────────
       10640-VALIDATE-GB-STEP0064.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10640-VALIDATE-GB-STEP0064-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10650-PROCESS-DE-STEP0065
      *  Generated processing step 65 for DE
      * ───────────────────────────────────────────────────────────────
       10650-PROCESS-DE-STEP0065.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10650-PROCESS-DE-STEP0065-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10660-CHECK-US-STEP0066
      *  Generated processing step 66 for US
      * ───────────────────────────────────────────────────────────────
       10660-CHECK-US-STEP0066.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10660-CHECK-US-STEP0066-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10670-ENRICH-SG-STEP0067
      *  Generated processing step 67 for SG
      * ───────────────────────────────────────────────────────────────
       10670-ENRICH-SG-STEP0067.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10670-ENRICH-SG-STEP0067-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10680-ROUTE-HK-STEP0068
      *  Generated processing step 68 for HK
      * ───────────────────────────────────────────────────────────────
       10680-ROUTE-HK-STEP0068.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10680-ROUTE-HK-STEP0068-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10690-FORMAT-AU-STEP0069
      *  Generated processing step 69 for AU
      * ───────────────────────────────────────────────────────────────
       10690-FORMAT-AU-STEP0069.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10690-FORMAT-AU-STEP0069-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10700-AUDIT-FR-STEP0070
      *  Generated processing step 70 for FR
      * ───────────────────────────────────────────────────────────────
       10700-AUDIT-FR-STEP0070.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10700-AUDIT-FR-STEP0070-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10710-LOG-JP-STEP0071
      *  Generated processing step 71 for JP
      * ───────────────────────────────────────────────────────────────
       10710-LOG-JP-STEP0071.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10710-LOG-JP-STEP0071-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10720-VALIDATE-GB-STEP0072
      *  Generated processing step 72 for GB
      * ───────────────────────────────────────────────────────────────
       10720-VALIDATE-GB-STEP0072.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10720-VALIDATE-GB-STEP0072-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10730-PROCESS-DE-STEP0073
      *  Generated processing step 73 for DE
      * ───────────────────────────────────────────────────────────────
       10730-PROCESS-DE-STEP0073.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10730-PROCESS-DE-STEP0073-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10740-CHECK-US-STEP0074
      *  Generated processing step 74 for US
      * ───────────────────────────────────────────────────────────────
       10740-CHECK-US-STEP0074.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10740-CHECK-US-STEP0074-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10750-ENRICH-SG-STEP0075
      *  Generated processing step 75 for SG
      * ───────────────────────────────────────────────────────────────
       10750-ENRICH-SG-STEP0075.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10750-ENRICH-SG-STEP0075-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10760-ROUTE-HK-STEP0076
      *  Generated processing step 76 for HK
      * ───────────────────────────────────────────────────────────────
       10760-ROUTE-HK-STEP0076.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10760-ROUTE-HK-STEP0076-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10770-FORMAT-AU-STEP0077
      *  Generated processing step 77 for AU
      * ───────────────────────────────────────────────────────────────
       10770-FORMAT-AU-STEP0077.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10770-FORMAT-AU-STEP0077-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10780-AUDIT-FR-STEP0078
      *  Generated processing step 78 for FR
      * ───────────────────────────────────────────────────────────────
       10780-AUDIT-FR-STEP0078.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10780-AUDIT-FR-STEP0078-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10790-LOG-JP-STEP0079
      *  Generated processing step 79 for JP
      * ───────────────────────────────────────────────────────────────
       10790-LOG-JP-STEP0079.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10790-LOG-JP-STEP0079-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10800-VALIDATE-GB-STEP0080
      *  Generated processing step 80 for GB
      * ───────────────────────────────────────────────────────────────
       10800-VALIDATE-GB-STEP0080.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10800-VALIDATE-GB-STEP0080-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10810-PROCESS-DE-STEP0081
      *  Generated processing step 81 for DE
      * ───────────────────────────────────────────────────────────────
       10810-PROCESS-DE-STEP0081.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10810-PROCESS-DE-STEP0081-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10820-CHECK-US-STEP0082
      *  Generated processing step 82 for US
      * ───────────────────────────────────────────────────────────────
       10820-CHECK-US-STEP0082.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10820-CHECK-US-STEP0082-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10830-ENRICH-SG-STEP0083
      *  Generated processing step 83 for SG
      * ───────────────────────────────────────────────────────────────
       10830-ENRICH-SG-STEP0083.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10830-ENRICH-SG-STEP0083-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10840-ROUTE-HK-STEP0084
      *  Generated processing step 84 for HK
      * ───────────────────────────────────────────────────────────────
       10840-ROUTE-HK-STEP0084.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10840-ROUTE-HK-STEP0084-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10850-FORMAT-AU-STEP0085
      *  Generated processing step 85 for AU
      * ───────────────────────────────────────────────────────────────
       10850-FORMAT-AU-STEP0085.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10850-FORMAT-AU-STEP0085-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10860-AUDIT-FR-STEP0086
      *  Generated processing step 86 for FR
      * ───────────────────────────────────────────────────────────────
       10860-AUDIT-FR-STEP0086.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10860-AUDIT-FR-STEP0086-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10870-LOG-JP-STEP0087
      *  Generated processing step 87 for JP
      * ───────────────────────────────────────────────────────────────
       10870-LOG-JP-STEP0087.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10870-LOG-JP-STEP0087-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10880-VALIDATE-GB-STEP0088
      *  Generated processing step 88 for GB
      * ───────────────────────────────────────────────────────────────
       10880-VALIDATE-GB-STEP0088.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10880-VALIDATE-GB-STEP0088-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10890-PROCESS-DE-STEP0089
      *  Generated processing step 89 for DE
      * ───────────────────────────────────────────────────────────────
       10890-PROCESS-DE-STEP0089.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10890-PROCESS-DE-STEP0089-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10900-CHECK-US-STEP0090
      *  Generated processing step 90 for US
      * ───────────────────────────────────────────────────────────────
       10900-CHECK-US-STEP0090.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10900-CHECK-US-STEP0090-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10910-ENRICH-SG-STEP0091
      *  Generated processing step 91 for SG
      * ───────────────────────────────────────────────────────────────
       10910-ENRICH-SG-STEP0091.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10910-ENRICH-SG-STEP0091-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10920-ROUTE-HK-STEP0092
      *  Generated processing step 92 for HK
      * ───────────────────────────────────────────────────────────────
       10920-ROUTE-HK-STEP0092.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10920-ROUTE-HK-STEP0092-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10930-FORMAT-AU-STEP0093
      *  Generated processing step 93 for AU
      * ───────────────────────────────────────────────────────────────
       10930-FORMAT-AU-STEP0093.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10930-FORMAT-AU-STEP0093-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10940-AUDIT-FR-STEP0094
      *  Generated processing step 94 for FR
      * ───────────────────────────────────────────────────────────────
       10940-AUDIT-FR-STEP0094.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10940-AUDIT-FR-STEP0094-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10950-LOG-JP-STEP0095
      *  Generated processing step 95 for JP
      * ───────────────────────────────────────────────────────────────
       10950-LOG-JP-STEP0095.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10950-LOG-JP-STEP0095-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10960-VALIDATE-GB-STEP0096
      *  Generated processing step 96 for GB
      * ───────────────────────────────────────────────────────────────
       10960-VALIDATE-GB-STEP0096.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10960-VALIDATE-GB-STEP0096-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10970-PROCESS-DE-STEP0097
      *  Generated processing step 97 for DE
      * ───────────────────────────────────────────────────────────────
       10970-PROCESS-DE-STEP0097.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10970-PROCESS-DE-STEP0097-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10980-CHECK-US-STEP0098
      *  Generated processing step 98 for US
      * ───────────────────────────────────────────────────────────────
       10980-CHECK-US-STEP0098.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10980-CHECK-US-STEP0098-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  10990-ENRICH-SG-STEP0099
      *  Generated processing step 99 for SG
      * ───────────────────────────────────────────────────────────────
       10990-ENRICH-SG-STEP0099.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       10990-ENRICH-SG-STEP0099-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11000-ROUTE-HK-STEP0100
      *  Generated processing step 100 for HK
      * ───────────────────────────────────────────────────────────────
       11000-ROUTE-HK-STEP0100.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11000-ROUTE-HK-STEP0100-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11010-FORMAT-AU-STEP0101
      *  Generated processing step 101 for AU
      * ───────────────────────────────────────────────────────────────
       11010-FORMAT-AU-STEP0101.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11010-FORMAT-AU-STEP0101-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11020-AUDIT-FR-STEP0102
      *  Generated processing step 102 for FR
      * ───────────────────────────────────────────────────────────────
       11020-AUDIT-FR-STEP0102.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11020-AUDIT-FR-STEP0102-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11030-LOG-JP-STEP0103
      *  Generated processing step 103 for JP
      * ───────────────────────────────────────────────────────────────
       11030-LOG-JP-STEP0103.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11030-LOG-JP-STEP0103-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11040-VALIDATE-GB-STEP0104
      *  Generated processing step 104 for GB
      * ───────────────────────────────────────────────────────────────
       11040-VALIDATE-GB-STEP0104.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11040-VALIDATE-GB-STEP0104-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11050-PROCESS-DE-STEP0105
      *  Generated processing step 105 for DE
      * ───────────────────────────────────────────────────────────────
       11050-PROCESS-DE-STEP0105.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11050-PROCESS-DE-STEP0105-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11060-CHECK-US-STEP0106
      *  Generated processing step 106 for US
      * ───────────────────────────────────────────────────────────────
       11060-CHECK-US-STEP0106.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11060-CHECK-US-STEP0106-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11070-ENRICH-SG-STEP0107
      *  Generated processing step 107 for SG
      * ───────────────────────────────────────────────────────────────
       11070-ENRICH-SG-STEP0107.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11070-ENRICH-SG-STEP0107-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11080-ROUTE-HK-STEP0108
      *  Generated processing step 108 for HK
      * ───────────────────────────────────────────────────────────────
       11080-ROUTE-HK-STEP0108.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11080-ROUTE-HK-STEP0108-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11090-FORMAT-AU-STEP0109
      *  Generated processing step 109 for AU
      * ───────────────────────────────────────────────────────────────
       11090-FORMAT-AU-STEP0109.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11090-FORMAT-AU-STEP0109-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11100-AUDIT-FR-STEP0110
      *  Generated processing step 110 for FR
      * ───────────────────────────────────────────────────────────────
       11100-AUDIT-FR-STEP0110.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11100-AUDIT-FR-STEP0110-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11110-LOG-JP-STEP0111
      *  Generated processing step 111 for JP
      * ───────────────────────────────────────────────────────────────
       11110-LOG-JP-STEP0111.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11110-LOG-JP-STEP0111-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11120-VALIDATE-GB-STEP0112
      *  Generated processing step 112 for GB
      * ───────────────────────────────────────────────────────────────
       11120-VALIDATE-GB-STEP0112.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11120-VALIDATE-GB-STEP0112-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11130-PROCESS-DE-STEP0113
      *  Generated processing step 113 for DE
      * ───────────────────────────────────────────────────────────────
       11130-PROCESS-DE-STEP0113.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11130-PROCESS-DE-STEP0113-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11140-CHECK-US-STEP0114
      *  Generated processing step 114 for US
      * ───────────────────────────────────────────────────────────────
       11140-CHECK-US-STEP0114.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11140-CHECK-US-STEP0114-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11150-ENRICH-SG-STEP0115
      *  Generated processing step 115 for SG
      * ───────────────────────────────────────────────────────────────
       11150-ENRICH-SG-STEP0115.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11150-ENRICH-SG-STEP0115-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11160-ROUTE-HK-STEP0116
      *  Generated processing step 116 for HK
      * ───────────────────────────────────────────────────────────────
       11160-ROUTE-HK-STEP0116.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11160-ROUTE-HK-STEP0116-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11170-FORMAT-AU-STEP0117
      *  Generated processing step 117 for AU
      * ───────────────────────────────────────────────────────────────
       11170-FORMAT-AU-STEP0117.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11170-FORMAT-AU-STEP0117-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11180-AUDIT-FR-STEP0118
      *  Generated processing step 118 for FR
      * ───────────────────────────────────────────────────────────────
       11180-AUDIT-FR-STEP0118.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11180-AUDIT-FR-STEP0118-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11190-LOG-JP-STEP0119
      *  Generated processing step 119 for JP
      * ───────────────────────────────────────────────────────────────
       11190-LOG-JP-STEP0119.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11190-LOG-JP-STEP0119-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11200-VALIDATE-GB-STEP0120
      *  Generated processing step 120 for GB
      * ───────────────────────────────────────────────────────────────
       11200-VALIDATE-GB-STEP0120.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11200-VALIDATE-GB-STEP0120-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11210-PROCESS-DE-STEP0121
      *  Generated processing step 121 for DE
      * ───────────────────────────────────────────────────────────────
       11210-PROCESS-DE-STEP0121.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11210-PROCESS-DE-STEP0121-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11220-CHECK-US-STEP0122
      *  Generated processing step 122 for US
      * ───────────────────────────────────────────────────────────────
       11220-CHECK-US-STEP0122.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11220-CHECK-US-STEP0122-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11230-ENRICH-SG-STEP0123
      *  Generated processing step 123 for SG
      * ───────────────────────────────────────────────────────────────
       11230-ENRICH-SG-STEP0123.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11230-ENRICH-SG-STEP0123-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11240-ROUTE-HK-STEP0124
      *  Generated processing step 124 for HK
      * ───────────────────────────────────────────────────────────────
       11240-ROUTE-HK-STEP0124.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11240-ROUTE-HK-STEP0124-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11250-FORMAT-AU-STEP0125
      *  Generated processing step 125 for AU
      * ───────────────────────────────────────────────────────────────
       11250-FORMAT-AU-STEP0125.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11250-FORMAT-AU-STEP0125-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11260-AUDIT-FR-STEP0126
      *  Generated processing step 126 for FR
      * ───────────────────────────────────────────────────────────────
       11260-AUDIT-FR-STEP0126.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11260-AUDIT-FR-STEP0126-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11270-LOG-JP-STEP0127
      *  Generated processing step 127 for JP
      * ───────────────────────────────────────────────────────────────
       11270-LOG-JP-STEP0127.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11270-LOG-JP-STEP0127-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11280-VALIDATE-GB-STEP0128
      *  Generated processing step 128 for GB
      * ───────────────────────────────────────────────────────────────
       11280-VALIDATE-GB-STEP0128.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11280-VALIDATE-GB-STEP0128-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11290-PROCESS-DE-STEP0129
      *  Generated processing step 129 for DE
      * ───────────────────────────────────────────────────────────────
       11290-PROCESS-DE-STEP0129.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11290-PROCESS-DE-STEP0129-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11300-CHECK-US-STEP0130
      *  Generated processing step 130 for US
      * ───────────────────────────────────────────────────────────────
       11300-CHECK-US-STEP0130.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11300-CHECK-US-STEP0130-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11310-ENRICH-SG-STEP0131
      *  Generated processing step 131 for SG
      * ───────────────────────────────────────────────────────────────
       11310-ENRICH-SG-STEP0131.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11310-ENRICH-SG-STEP0131-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11320-ROUTE-HK-STEP0132
      *  Generated processing step 132 for HK
      * ───────────────────────────────────────────────────────────────
       11320-ROUTE-HK-STEP0132.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11320-ROUTE-HK-STEP0132-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11330-FORMAT-AU-STEP0133
      *  Generated processing step 133 for AU
      * ───────────────────────────────────────────────────────────────
       11330-FORMAT-AU-STEP0133.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11330-FORMAT-AU-STEP0133-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11340-AUDIT-FR-STEP0134
      *  Generated processing step 134 for FR
      * ───────────────────────────────────────────────────────────────
       11340-AUDIT-FR-STEP0134.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11340-AUDIT-FR-STEP0134-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11350-LOG-JP-STEP0135
      *  Generated processing step 135 for JP
      * ───────────────────────────────────────────────────────────────
       11350-LOG-JP-STEP0135.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11350-LOG-JP-STEP0135-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11360-VALIDATE-GB-STEP0136
      *  Generated processing step 136 for GB
      * ───────────────────────────────────────────────────────────────
       11360-VALIDATE-GB-STEP0136.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11360-VALIDATE-GB-STEP0136-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11370-PROCESS-DE-STEP0137
      *  Generated processing step 137 for DE
      * ───────────────────────────────────────────────────────────────
       11370-PROCESS-DE-STEP0137.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11370-PROCESS-DE-STEP0137-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11380-CHECK-US-STEP0138
      *  Generated processing step 138 for US
      * ───────────────────────────────────────────────────────────────
       11380-CHECK-US-STEP0138.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11380-CHECK-US-STEP0138-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11390-ENRICH-SG-STEP0139
      *  Generated processing step 139 for SG
      * ───────────────────────────────────────────────────────────────
       11390-ENRICH-SG-STEP0139.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11390-ENRICH-SG-STEP0139-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11400-ROUTE-HK-STEP0140
      *  Generated processing step 140 for HK
      * ───────────────────────────────────────────────────────────────
       11400-ROUTE-HK-STEP0140.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11400-ROUTE-HK-STEP0140-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11410-FORMAT-AU-STEP0141
      *  Generated processing step 141 for AU
      * ───────────────────────────────────────────────────────────────
       11410-FORMAT-AU-STEP0141.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11410-FORMAT-AU-STEP0141-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11420-AUDIT-FR-STEP0142
      *  Generated processing step 142 for FR
      * ───────────────────────────────────────────────────────────────
       11420-AUDIT-FR-STEP0142.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11420-AUDIT-FR-STEP0142-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11430-LOG-JP-STEP0143
      *  Generated processing step 143 for JP
      * ───────────────────────────────────────────────────────────────
       11430-LOG-JP-STEP0143.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11430-LOG-JP-STEP0143-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11440-VALIDATE-GB-STEP0144
      *  Generated processing step 144 for GB
      * ───────────────────────────────────────────────────────────────
       11440-VALIDATE-GB-STEP0144.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11440-VALIDATE-GB-STEP0144-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11450-PROCESS-DE-STEP0145
      *  Generated processing step 145 for DE
      * ───────────────────────────────────────────────────────────────
       11450-PROCESS-DE-STEP0145.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11450-PROCESS-DE-STEP0145-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11460-CHECK-US-STEP0146
      *  Generated processing step 146 for US
      * ───────────────────────────────────────────────────────────────
       11460-CHECK-US-STEP0146.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11460-CHECK-US-STEP0146-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11470-ENRICH-SG-STEP0147
      *  Generated processing step 147 for SG
      * ───────────────────────────────────────────────────────────────
       11470-ENRICH-SG-STEP0147.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11470-ENRICH-SG-STEP0147-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11480-ROUTE-HK-STEP0148
      *  Generated processing step 148 for HK
      * ───────────────────────────────────────────────────────────────
       11480-ROUTE-HK-STEP0148.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11480-ROUTE-HK-STEP0148-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11490-FORMAT-AU-STEP0149
      *  Generated processing step 149 for AU
      * ───────────────────────────────────────────────────────────────
       11490-FORMAT-AU-STEP0149.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11490-FORMAT-AU-STEP0149-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11500-AUDIT-FR-STEP0150
      *  Generated processing step 150 for FR
      * ───────────────────────────────────────────────────────────────
       11500-AUDIT-FR-STEP0150.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11500-AUDIT-FR-STEP0150-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11510-LOG-JP-STEP0151
      *  Generated processing step 151 for JP
      * ───────────────────────────────────────────────────────────────
       11510-LOG-JP-STEP0151.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11510-LOG-JP-STEP0151-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11520-VALIDATE-GB-STEP0152
      *  Generated processing step 152 for GB
      * ───────────────────────────────────────────────────────────────
       11520-VALIDATE-GB-STEP0152.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11520-VALIDATE-GB-STEP0152-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11530-PROCESS-DE-STEP0153
      *  Generated processing step 153 for DE
      * ───────────────────────────────────────────────────────────────
       11530-PROCESS-DE-STEP0153.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11530-PROCESS-DE-STEP0153-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11540-CHECK-US-STEP0154
      *  Generated processing step 154 for US
      * ───────────────────────────────────────────────────────────────
       11540-CHECK-US-STEP0154.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11540-CHECK-US-STEP0154-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11550-ENRICH-SG-STEP0155
      *  Generated processing step 155 for SG
      * ───────────────────────────────────────────────────────────────
       11550-ENRICH-SG-STEP0155.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11550-ENRICH-SG-STEP0155-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11560-ROUTE-HK-STEP0156
      *  Generated processing step 156 for HK
      * ───────────────────────────────────────────────────────────────
       11560-ROUTE-HK-STEP0156.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11560-ROUTE-HK-STEP0156-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11570-FORMAT-AU-STEP0157
      *  Generated processing step 157 for AU
      * ───────────────────────────────────────────────────────────────
       11570-FORMAT-AU-STEP0157.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11570-FORMAT-AU-STEP0157-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11580-AUDIT-FR-STEP0158
      *  Generated processing step 158 for FR
      * ───────────────────────────────────────────────────────────────
       11580-AUDIT-FR-STEP0158.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11580-AUDIT-FR-STEP0158-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11590-LOG-JP-STEP0159
      *  Generated processing step 159 for JP
      * ───────────────────────────────────────────────────────────────
       11590-LOG-JP-STEP0159.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11590-LOG-JP-STEP0159-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11600-VALIDATE-GB-STEP0160
      *  Generated processing step 160 for GB
      * ───────────────────────────────────────────────────────────────
       11600-VALIDATE-GB-STEP0160.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11600-VALIDATE-GB-STEP0160-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11610-PROCESS-DE-STEP0161
      *  Generated processing step 161 for DE
      * ───────────────────────────────────────────────────────────────
       11610-PROCESS-DE-STEP0161.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11610-PROCESS-DE-STEP0161-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11620-CHECK-US-STEP0162
      *  Generated processing step 162 for US
      * ───────────────────────────────────────────────────────────────
       11620-CHECK-US-STEP0162.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11620-CHECK-US-STEP0162-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11630-ENRICH-SG-STEP0163
      *  Generated processing step 163 for SG
      * ───────────────────────────────────────────────────────────────
       11630-ENRICH-SG-STEP0163.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11630-ENRICH-SG-STEP0163-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11640-ROUTE-HK-STEP0164
      *  Generated processing step 164 for HK
      * ───────────────────────────────────────────────────────────────
       11640-ROUTE-HK-STEP0164.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11640-ROUTE-HK-STEP0164-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11650-FORMAT-AU-STEP0165
      *  Generated processing step 165 for AU
      * ───────────────────────────────────────────────────────────────
       11650-FORMAT-AU-STEP0165.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11650-FORMAT-AU-STEP0165-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11660-AUDIT-FR-STEP0166
      *  Generated processing step 166 for FR
      * ───────────────────────────────────────────────────────────────
       11660-AUDIT-FR-STEP0166.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11660-AUDIT-FR-STEP0166-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11670-LOG-JP-STEP0167
      *  Generated processing step 167 for JP
      * ───────────────────────────────────────────────────────────────
       11670-LOG-JP-STEP0167.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11670-LOG-JP-STEP0167-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11680-VALIDATE-GB-STEP0168
      *  Generated processing step 168 for GB
      * ───────────────────────────────────────────────────────────────
       11680-VALIDATE-GB-STEP0168.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11680-VALIDATE-GB-STEP0168-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11690-PROCESS-DE-STEP0169
      *  Generated processing step 169 for DE
      * ───────────────────────────────────────────────────────────────
       11690-PROCESS-DE-STEP0169.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11690-PROCESS-DE-STEP0169-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11700-CHECK-US-STEP0170
      *  Generated processing step 170 for US
      * ───────────────────────────────────────────────────────────────
       11700-CHECK-US-STEP0170.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11700-CHECK-US-STEP0170-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11710-ENRICH-SG-STEP0171
      *  Generated processing step 171 for SG
      * ───────────────────────────────────────────────────────────────
       11710-ENRICH-SG-STEP0171.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11710-ENRICH-SG-STEP0171-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11720-ROUTE-HK-STEP0172
      *  Generated processing step 172 for HK
      * ───────────────────────────────────────────────────────────────
       11720-ROUTE-HK-STEP0172.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11720-ROUTE-HK-STEP0172-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11730-FORMAT-AU-STEP0173
      *  Generated processing step 173 for AU
      * ───────────────────────────────────────────────────────────────
       11730-FORMAT-AU-STEP0173.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11730-FORMAT-AU-STEP0173-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11740-AUDIT-FR-STEP0174
      *  Generated processing step 174 for FR
      * ───────────────────────────────────────────────────────────────
       11740-AUDIT-FR-STEP0174.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11740-AUDIT-FR-STEP0174-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11750-LOG-JP-STEP0175
      *  Generated processing step 175 for JP
      * ───────────────────────────────────────────────────────────────
       11750-LOG-JP-STEP0175.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11750-LOG-JP-STEP0175-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11760-VALIDATE-GB-STEP0176
      *  Generated processing step 176 for GB
      * ───────────────────────────────────────────────────────────────
       11760-VALIDATE-GB-STEP0176.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11760-VALIDATE-GB-STEP0176-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11770-PROCESS-DE-STEP0177
      *  Generated processing step 177 for DE
      * ───────────────────────────────────────────────────────────────
       11770-PROCESS-DE-STEP0177.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11770-PROCESS-DE-STEP0177-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11780-CHECK-US-STEP0178
      *  Generated processing step 178 for US
      * ───────────────────────────────────────────────────────────────
       11780-CHECK-US-STEP0178.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11780-CHECK-US-STEP0178-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11790-ENRICH-SG-STEP0179
      *  Generated processing step 179 for SG
      * ───────────────────────────────────────────────────────────────
       11790-ENRICH-SG-STEP0179.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11790-ENRICH-SG-STEP0179-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11800-ROUTE-HK-STEP0180
      *  Generated processing step 180 for HK
      * ───────────────────────────────────────────────────────────────
       11800-ROUTE-HK-STEP0180.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11800-ROUTE-HK-STEP0180-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11810-FORMAT-AU-STEP0181
      *  Generated processing step 181 for AU
      * ───────────────────────────────────────────────────────────────
       11810-FORMAT-AU-STEP0181.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11810-FORMAT-AU-STEP0181-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11820-AUDIT-FR-STEP0182
      *  Generated processing step 182 for FR
      * ───────────────────────────────────────────────────────────────
       11820-AUDIT-FR-STEP0182.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11820-AUDIT-FR-STEP0182-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11830-LOG-JP-STEP0183
      *  Generated processing step 183 for JP
      * ───────────────────────────────────────────────────────────────
       11830-LOG-JP-STEP0183.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11830-LOG-JP-STEP0183-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11840-VALIDATE-GB-STEP0184
      *  Generated processing step 184 for GB
      * ───────────────────────────────────────────────────────────────
       11840-VALIDATE-GB-STEP0184.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11840-VALIDATE-GB-STEP0184-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11850-PROCESS-DE-STEP0185
      *  Generated processing step 185 for DE
      * ───────────────────────────────────────────────────────────────
       11850-PROCESS-DE-STEP0185.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11850-PROCESS-DE-STEP0185-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11860-CHECK-US-STEP0186
      *  Generated processing step 186 for US
      * ───────────────────────────────────────────────────────────────
       11860-CHECK-US-STEP0186.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11860-CHECK-US-STEP0186-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11870-ENRICH-SG-STEP0187
      *  Generated processing step 187 for SG
      * ───────────────────────────────────────────────────────────────
       11870-ENRICH-SG-STEP0187.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11870-ENRICH-SG-STEP0187-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11880-ROUTE-HK-STEP0188
      *  Generated processing step 188 for HK
      * ───────────────────────────────────────────────────────────────
       11880-ROUTE-HK-STEP0188.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11880-ROUTE-HK-STEP0188-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11890-FORMAT-AU-STEP0189
      *  Generated processing step 189 for AU
      * ───────────────────────────────────────────────────────────────
       11890-FORMAT-AU-STEP0189.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11890-FORMAT-AU-STEP0189-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11900-AUDIT-FR-STEP0190
      *  Generated processing step 190 for FR
      * ───────────────────────────────────────────────────────────────
       11900-AUDIT-FR-STEP0190.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11900-AUDIT-FR-STEP0190-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11910-LOG-JP-STEP0191
      *  Generated processing step 191 for JP
      * ───────────────────────────────────────────────────────────────
       11910-LOG-JP-STEP0191.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11910-LOG-JP-STEP0191-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11920-VALIDATE-GB-STEP0192
      *  Generated processing step 192 for GB
      * ───────────────────────────────────────────────────────────────
       11920-VALIDATE-GB-STEP0192.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11920-VALIDATE-GB-STEP0192-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11930-PROCESS-DE-STEP0193
      *  Generated processing step 193 for DE
      * ───────────────────────────────────────────────────────────────
       11930-PROCESS-DE-STEP0193.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11930-PROCESS-DE-STEP0193-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11940-CHECK-US-STEP0194
      *  Generated processing step 194 for US
      * ───────────────────────────────────────────────────────────────
       11940-CHECK-US-STEP0194.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11940-CHECK-US-STEP0194-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11950-ENRICH-SG-STEP0195
      *  Generated processing step 195 for SG
      * ───────────────────────────────────────────────────────────────
       11950-ENRICH-SG-STEP0195.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11950-ENRICH-SG-STEP0195-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11960-ROUTE-HK-STEP0196
      *  Generated processing step 196 for HK
      * ───────────────────────────────────────────────────────────────
       11960-ROUTE-HK-STEP0196.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11960-ROUTE-HK-STEP0196-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11970-FORMAT-AU-STEP0197
      *  Generated processing step 197 for AU
      * ───────────────────────────────────────────────────────────────
       11970-FORMAT-AU-STEP0197.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11970-FORMAT-AU-STEP0197-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11980-AUDIT-FR-STEP0198
      *  Generated processing step 198 for FR
      * ───────────────────────────────────────────────────────────────
       11980-AUDIT-FR-STEP0198.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11980-AUDIT-FR-STEP0198-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  11990-LOG-JP-STEP0199
      *  Generated processing step 199 for JP
      * ───────────────────────────────────────────────────────────────
       11990-LOG-JP-STEP0199.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       11990-LOG-JP-STEP0199-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12000-VALIDATE-GB-STEP0200
      *  Generated processing step 200 for GB
      * ───────────────────────────────────────────────────────────────
       12000-VALIDATE-GB-STEP0200.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12000-VALIDATE-GB-STEP0200-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12010-PROCESS-DE-STEP0201
      *  Generated processing step 201 for DE
      * ───────────────────────────────────────────────────────────────
       12010-PROCESS-DE-STEP0201.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12010-PROCESS-DE-STEP0201-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12020-CHECK-US-STEP0202
      *  Generated processing step 202 for US
      * ───────────────────────────────────────────────────────────────
       12020-CHECK-US-STEP0202.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12020-CHECK-US-STEP0202-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12030-ENRICH-SG-STEP0203
      *  Generated processing step 203 for SG
      * ───────────────────────────────────────────────────────────────
       12030-ENRICH-SG-STEP0203.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12030-ENRICH-SG-STEP0203-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12040-ROUTE-HK-STEP0204
      *  Generated processing step 204 for HK
      * ───────────────────────────────────────────────────────────────
       12040-ROUTE-HK-STEP0204.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12040-ROUTE-HK-STEP0204-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12050-FORMAT-AU-STEP0205
      *  Generated processing step 205 for AU
      * ───────────────────────────────────────────────────────────────
       12050-FORMAT-AU-STEP0205.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12050-FORMAT-AU-STEP0205-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12060-AUDIT-FR-STEP0206
      *  Generated processing step 206 for FR
      * ───────────────────────────────────────────────────────────────
       12060-AUDIT-FR-STEP0206.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12060-AUDIT-FR-STEP0206-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12070-LOG-JP-STEP0207
      *  Generated processing step 207 for JP
      * ───────────────────────────────────────────────────────────────
       12070-LOG-JP-STEP0207.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12070-LOG-JP-STEP0207-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12080-VALIDATE-GB-STEP0208
      *  Generated processing step 208 for GB
      * ───────────────────────────────────────────────────────────────
       12080-VALIDATE-GB-STEP0208.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12080-VALIDATE-GB-STEP0208-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12090-PROCESS-DE-STEP0209
      *  Generated processing step 209 for DE
      * ───────────────────────────────────────────────────────────────
       12090-PROCESS-DE-STEP0209.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12090-PROCESS-DE-STEP0209-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12100-CHECK-US-STEP0210
      *  Generated processing step 210 for US
      * ───────────────────────────────────────────────────────────────
       12100-CHECK-US-STEP0210.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12100-CHECK-US-STEP0210-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12110-ENRICH-SG-STEP0211
      *  Generated processing step 211 for SG
      * ───────────────────────────────────────────────────────────────
       12110-ENRICH-SG-STEP0211.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12110-ENRICH-SG-STEP0211-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12120-ROUTE-HK-STEP0212
      *  Generated processing step 212 for HK
      * ───────────────────────────────────────────────────────────────
       12120-ROUTE-HK-STEP0212.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12120-ROUTE-HK-STEP0212-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12130-FORMAT-AU-STEP0213
      *  Generated processing step 213 for AU
      * ───────────────────────────────────────────────────────────────
       12130-FORMAT-AU-STEP0213.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12130-FORMAT-AU-STEP0213-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12140-AUDIT-FR-STEP0214
      *  Generated processing step 214 for FR
      * ───────────────────────────────────────────────────────────────
       12140-AUDIT-FR-STEP0214.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12140-AUDIT-FR-STEP0214-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12150-LOG-JP-STEP0215
      *  Generated processing step 215 for JP
      * ───────────────────────────────────────────────────────────────
       12150-LOG-JP-STEP0215.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12150-LOG-JP-STEP0215-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12160-VALIDATE-GB-STEP0216
      *  Generated processing step 216 for GB
      * ───────────────────────────────────────────────────────────────
       12160-VALIDATE-GB-STEP0216.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12160-VALIDATE-GB-STEP0216-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12170-PROCESS-DE-STEP0217
      *  Generated processing step 217 for DE
      * ───────────────────────────────────────────────────────────────
       12170-PROCESS-DE-STEP0217.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12170-PROCESS-DE-STEP0217-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12180-CHECK-US-STEP0218
      *  Generated processing step 218 for US
      * ───────────────────────────────────────────────────────────────
       12180-CHECK-US-STEP0218.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12180-CHECK-US-STEP0218-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12190-ENRICH-SG-STEP0219
      *  Generated processing step 219 for SG
      * ───────────────────────────────────────────────────────────────
       12190-ENRICH-SG-STEP0219.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12190-ENRICH-SG-STEP0219-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12200-ROUTE-HK-STEP0220
      *  Generated processing step 220 for HK
      * ───────────────────────────────────────────────────────────────
       12200-ROUTE-HK-STEP0220.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12200-ROUTE-HK-STEP0220-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12210-FORMAT-AU-STEP0221
      *  Generated processing step 221 for AU
      * ───────────────────────────────────────────────────────────────
       12210-FORMAT-AU-STEP0221.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12210-FORMAT-AU-STEP0221-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12220-AUDIT-FR-STEP0222
      *  Generated processing step 222 for FR
      * ───────────────────────────────────────────────────────────────
       12220-AUDIT-FR-STEP0222.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12220-AUDIT-FR-STEP0222-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12230-LOG-JP-STEP0223
      *  Generated processing step 223 for JP
      * ───────────────────────────────────────────────────────────────
       12230-LOG-JP-STEP0223.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12230-LOG-JP-STEP0223-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12240-VALIDATE-GB-STEP0224
      *  Generated processing step 224 for GB
      * ───────────────────────────────────────────────────────────────
       12240-VALIDATE-GB-STEP0224.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12240-VALIDATE-GB-STEP0224-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12250-PROCESS-DE-STEP0225
      *  Generated processing step 225 for DE
      * ───────────────────────────────────────────────────────────────
       12250-PROCESS-DE-STEP0225.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12250-PROCESS-DE-STEP0225-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12260-CHECK-US-STEP0226
      *  Generated processing step 226 for US
      * ───────────────────────────────────────────────────────────────
       12260-CHECK-US-STEP0226.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12260-CHECK-US-STEP0226-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12270-ENRICH-SG-STEP0227
      *  Generated processing step 227 for SG
      * ───────────────────────────────────────────────────────────────
       12270-ENRICH-SG-STEP0227.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12270-ENRICH-SG-STEP0227-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12280-ROUTE-HK-STEP0228
      *  Generated processing step 228 for HK
      * ───────────────────────────────────────────────────────────────
       12280-ROUTE-HK-STEP0228.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12280-ROUTE-HK-STEP0228-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12290-FORMAT-AU-STEP0229
      *  Generated processing step 229 for AU
      * ───────────────────────────────────────────────────────────────
       12290-FORMAT-AU-STEP0229.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12290-FORMAT-AU-STEP0229-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12300-AUDIT-FR-STEP0230
      *  Generated processing step 230 for FR
      * ───────────────────────────────────────────────────────────────
       12300-AUDIT-FR-STEP0230.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12300-AUDIT-FR-STEP0230-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12310-LOG-JP-STEP0231
      *  Generated processing step 231 for JP
      * ───────────────────────────────────────────────────────────────
       12310-LOG-JP-STEP0231.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12310-LOG-JP-STEP0231-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12320-VALIDATE-GB-STEP0232
      *  Generated processing step 232 for GB
      * ───────────────────────────────────────────────────────────────
       12320-VALIDATE-GB-STEP0232.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12320-VALIDATE-GB-STEP0232-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12330-PROCESS-DE-STEP0233
      *  Generated processing step 233 for DE
      * ───────────────────────────────────────────────────────────────
       12330-PROCESS-DE-STEP0233.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12330-PROCESS-DE-STEP0233-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12340-CHECK-US-STEP0234
      *  Generated processing step 234 for US
      * ───────────────────────────────────────────────────────────────
       12340-CHECK-US-STEP0234.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12340-CHECK-US-STEP0234-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12350-ENRICH-SG-STEP0235
      *  Generated processing step 235 for SG
      * ───────────────────────────────────────────────────────────────
       12350-ENRICH-SG-STEP0235.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12350-ENRICH-SG-STEP0235-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12360-ROUTE-HK-STEP0236
      *  Generated processing step 236 for HK
      * ───────────────────────────────────────────────────────────────
       12360-ROUTE-HK-STEP0236.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12360-ROUTE-HK-STEP0236-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12370-FORMAT-AU-STEP0237
      *  Generated processing step 237 for AU
      * ───────────────────────────────────────────────────────────────
       12370-FORMAT-AU-STEP0237.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12370-FORMAT-AU-STEP0237-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12380-AUDIT-FR-STEP0238
      *  Generated processing step 238 for FR
      * ───────────────────────────────────────────────────────────────
       12380-AUDIT-FR-STEP0238.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12380-AUDIT-FR-STEP0238-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12390-LOG-JP-STEP0239
      *  Generated processing step 239 for JP
      * ───────────────────────────────────────────────────────────────
       12390-LOG-JP-STEP0239.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12390-LOG-JP-STEP0239-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12400-VALIDATE-GB-STEP0240
      *  Generated processing step 240 for GB
      * ───────────────────────────────────────────────────────────────
       12400-VALIDATE-GB-STEP0240.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12400-VALIDATE-GB-STEP0240-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12410-PROCESS-DE-STEP0241
      *  Generated processing step 241 for DE
      * ───────────────────────────────────────────────────────────────
       12410-PROCESS-DE-STEP0241.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12410-PROCESS-DE-STEP0241-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12420-CHECK-US-STEP0242
      *  Generated processing step 242 for US
      * ───────────────────────────────────────────────────────────────
       12420-CHECK-US-STEP0242.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12420-CHECK-US-STEP0242-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12430-ENRICH-SG-STEP0243
      *  Generated processing step 243 for SG
      * ───────────────────────────────────────────────────────────────
       12430-ENRICH-SG-STEP0243.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12430-ENRICH-SG-STEP0243-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12440-ROUTE-HK-STEP0244
      *  Generated processing step 244 for HK
      * ───────────────────────────────────────────────────────────────
       12440-ROUTE-HK-STEP0244.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12440-ROUTE-HK-STEP0244-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12450-FORMAT-AU-STEP0245
      *  Generated processing step 245 for AU
      * ───────────────────────────────────────────────────────────────
       12450-FORMAT-AU-STEP0245.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12450-FORMAT-AU-STEP0245-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12460-AUDIT-FR-STEP0246
      *  Generated processing step 246 for FR
      * ───────────────────────────────────────────────────────────────
       12460-AUDIT-FR-STEP0246.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12460-AUDIT-FR-STEP0246-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12470-LOG-JP-STEP0247
      *  Generated processing step 247 for JP
      * ───────────────────────────────────────────────────────────────
       12470-LOG-JP-STEP0247.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12470-LOG-JP-STEP0247-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12480-VALIDATE-GB-STEP0248
      *  Generated processing step 248 for GB
      * ───────────────────────────────────────────────────────────────
       12480-VALIDATE-GB-STEP0248.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12480-VALIDATE-GB-STEP0248-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12490-PROCESS-DE-STEP0249
      *  Generated processing step 249 for DE
      * ───────────────────────────────────────────────────────────────
       12490-PROCESS-DE-STEP0249.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12490-PROCESS-DE-STEP0249-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12500-CHECK-US-STEP0250
      *  Generated processing step 250 for US
      * ───────────────────────────────────────────────────────────────
       12500-CHECK-US-STEP0250.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12500-CHECK-US-STEP0250-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12510-ENRICH-SG-STEP0251
      *  Generated processing step 251 for SG
      * ───────────────────────────────────────────────────────────────
       12510-ENRICH-SG-STEP0251.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12510-ENRICH-SG-STEP0251-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12520-ROUTE-HK-STEP0252
      *  Generated processing step 252 for HK
      * ───────────────────────────────────────────────────────────────
       12520-ROUTE-HK-STEP0252.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12520-ROUTE-HK-STEP0252-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12530-FORMAT-AU-STEP0253
      *  Generated processing step 253 for AU
      * ───────────────────────────────────────────────────────────────
       12530-FORMAT-AU-STEP0253.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12530-FORMAT-AU-STEP0253-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12540-AUDIT-FR-STEP0254
      *  Generated processing step 254 for FR
      * ───────────────────────────────────────────────────────────────
       12540-AUDIT-FR-STEP0254.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12540-AUDIT-FR-STEP0254-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12550-LOG-JP-STEP0255
      *  Generated processing step 255 for JP
      * ───────────────────────────────────────────────────────────────
       12550-LOG-JP-STEP0255.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12550-LOG-JP-STEP0255-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12560-VALIDATE-GB-STEP0256
      *  Generated processing step 256 for GB
      * ───────────────────────────────────────────────────────────────
       12560-VALIDATE-GB-STEP0256.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12560-VALIDATE-GB-STEP0256-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12570-PROCESS-DE-STEP0257
      *  Generated processing step 257 for DE
      * ───────────────────────────────────────────────────────────────
       12570-PROCESS-DE-STEP0257.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12570-PROCESS-DE-STEP0257-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12580-CHECK-US-STEP0258
      *  Generated processing step 258 for US
      * ───────────────────────────────────────────────────────────────
       12580-CHECK-US-STEP0258.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12580-CHECK-US-STEP0258-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12590-ENRICH-SG-STEP0259
      *  Generated processing step 259 for SG
      * ───────────────────────────────────────────────────────────────
       12590-ENRICH-SG-STEP0259.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12590-ENRICH-SG-STEP0259-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12600-ROUTE-HK-STEP0260
      *  Generated processing step 260 for HK
      * ───────────────────────────────────────────────────────────────
       12600-ROUTE-HK-STEP0260.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12600-ROUTE-HK-STEP0260-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12610-FORMAT-AU-STEP0261
      *  Generated processing step 261 for AU
      * ───────────────────────────────────────────────────────────────
       12610-FORMAT-AU-STEP0261.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12610-FORMAT-AU-STEP0261-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12620-AUDIT-FR-STEP0262
      *  Generated processing step 262 for FR
      * ───────────────────────────────────────────────────────────────
       12620-AUDIT-FR-STEP0262.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12620-AUDIT-FR-STEP0262-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12630-LOG-JP-STEP0263
      *  Generated processing step 263 for JP
      * ───────────────────────────────────────────────────────────────
       12630-LOG-JP-STEP0263.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12630-LOG-JP-STEP0263-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12640-VALIDATE-GB-STEP0264
      *  Generated processing step 264 for GB
      * ───────────────────────────────────────────────────────────────
       12640-VALIDATE-GB-STEP0264.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12640-VALIDATE-GB-STEP0264-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12650-PROCESS-DE-STEP0265
      *  Generated processing step 265 for DE
      * ───────────────────────────────────────────────────────────────
       12650-PROCESS-DE-STEP0265.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12650-PROCESS-DE-STEP0265-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12660-CHECK-US-STEP0266
      *  Generated processing step 266 for US
      * ───────────────────────────────────────────────────────────────
       12660-CHECK-US-STEP0266.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12660-CHECK-US-STEP0266-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12670-ENRICH-SG-STEP0267
      *  Generated processing step 267 for SG
      * ───────────────────────────────────────────────────────────────
       12670-ENRICH-SG-STEP0267.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12670-ENRICH-SG-STEP0267-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12680-ROUTE-HK-STEP0268
      *  Generated processing step 268 for HK
      * ───────────────────────────────────────────────────────────────
       12680-ROUTE-HK-STEP0268.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12680-ROUTE-HK-STEP0268-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12690-FORMAT-AU-STEP0269
      *  Generated processing step 269 for AU
      * ───────────────────────────────────────────────────────────────
       12690-FORMAT-AU-STEP0269.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12690-FORMAT-AU-STEP0269-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12700-AUDIT-FR-STEP0270
      *  Generated processing step 270 for FR
      * ───────────────────────────────────────────────────────────────
       12700-AUDIT-FR-STEP0270.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12700-AUDIT-FR-STEP0270-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12710-LOG-JP-STEP0271
      *  Generated processing step 271 for JP
      * ───────────────────────────────────────────────────────────────
       12710-LOG-JP-STEP0271.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12710-LOG-JP-STEP0271-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12720-VALIDATE-GB-STEP0272
      *  Generated processing step 272 for GB
      * ───────────────────────────────────────────────────────────────
       12720-VALIDATE-GB-STEP0272.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12720-VALIDATE-GB-STEP0272-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12730-PROCESS-DE-STEP0273
      *  Generated processing step 273 for DE
      * ───────────────────────────────────────────────────────────────
       12730-PROCESS-DE-STEP0273.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12730-PROCESS-DE-STEP0273-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12740-CHECK-US-STEP0274
      *  Generated processing step 274 for US
      * ───────────────────────────────────────────────────────────────
       12740-CHECK-US-STEP0274.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12740-CHECK-US-STEP0274-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12750-ENRICH-SG-STEP0275
      *  Generated processing step 275 for SG
      * ───────────────────────────────────────────────────────────────
       12750-ENRICH-SG-STEP0275.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12750-ENRICH-SG-STEP0275-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12760-ROUTE-HK-STEP0276
      *  Generated processing step 276 for HK
      * ───────────────────────────────────────────────────────────────
       12760-ROUTE-HK-STEP0276.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12760-ROUTE-HK-STEP0276-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12770-FORMAT-AU-STEP0277
      *  Generated processing step 277 for AU
      * ───────────────────────────────────────────────────────────────
       12770-FORMAT-AU-STEP0277.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12770-FORMAT-AU-STEP0277-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12780-AUDIT-FR-STEP0278
      *  Generated processing step 278 for FR
      * ───────────────────────────────────────────────────────────────
       12780-AUDIT-FR-STEP0278.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12780-AUDIT-FR-STEP0278-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12790-LOG-JP-STEP0279
      *  Generated processing step 279 for JP
      * ───────────────────────────────────────────────────────────────
       12790-LOG-JP-STEP0279.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12790-LOG-JP-STEP0279-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12800-VALIDATE-GB-STEP0280
      *  Generated processing step 280 for GB
      * ───────────────────────────────────────────────────────────────
       12800-VALIDATE-GB-STEP0280.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12800-VALIDATE-GB-STEP0280-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12810-PROCESS-DE-STEP0281
      *  Generated processing step 281 for DE
      * ───────────────────────────────────────────────────────────────
       12810-PROCESS-DE-STEP0281.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12810-PROCESS-DE-STEP0281-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12820-CHECK-US-STEP0282
      *  Generated processing step 282 for US
      * ───────────────────────────────────────────────────────────────
       12820-CHECK-US-STEP0282.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12820-CHECK-US-STEP0282-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12830-ENRICH-SG-STEP0283
      *  Generated processing step 283 for SG
      * ───────────────────────────────────────────────────────────────
       12830-ENRICH-SG-STEP0283.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12830-ENRICH-SG-STEP0283-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12840-ROUTE-HK-STEP0284
      *  Generated processing step 284 for HK
      * ───────────────────────────────────────────────────────────────
       12840-ROUTE-HK-STEP0284.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12840-ROUTE-HK-STEP0284-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12850-FORMAT-AU-STEP0285
      *  Generated processing step 285 for AU
      * ───────────────────────────────────────────────────────────────
       12850-FORMAT-AU-STEP0285.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12850-FORMAT-AU-STEP0285-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12860-AUDIT-FR-STEP0286
      *  Generated processing step 286 for FR
      * ───────────────────────────────────────────────────────────────
       12860-AUDIT-FR-STEP0286.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12860-AUDIT-FR-STEP0286-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12870-LOG-JP-STEP0287
      *  Generated processing step 287 for JP
      * ───────────────────────────────────────────────────────────────
       12870-LOG-JP-STEP0287.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12870-LOG-JP-STEP0287-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12880-VALIDATE-GB-STEP0288
      *  Generated processing step 288 for GB
      * ───────────────────────────────────────────────────────────────
       12880-VALIDATE-GB-STEP0288.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12880-VALIDATE-GB-STEP0288-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12890-PROCESS-DE-STEP0289
      *  Generated processing step 289 for DE
      * ───────────────────────────────────────────────────────────────
       12890-PROCESS-DE-STEP0289.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12890-PROCESS-DE-STEP0289-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12900-CHECK-US-STEP0290
      *  Generated processing step 290 for US
      * ───────────────────────────────────────────────────────────────
       12900-CHECK-US-STEP0290.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12900-CHECK-US-STEP0290-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12910-ENRICH-SG-STEP0291
      *  Generated processing step 291 for SG
      * ───────────────────────────────────────────────────────────────
       12910-ENRICH-SG-STEP0291.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12910-ENRICH-SG-STEP0291-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12920-ROUTE-HK-STEP0292
      *  Generated processing step 292 for HK
      * ───────────────────────────────────────────────────────────────
       12920-ROUTE-HK-STEP0292.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12920-ROUTE-HK-STEP0292-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12930-FORMAT-AU-STEP0293
      *  Generated processing step 293 for AU
      * ───────────────────────────────────────────────────────────────
       12930-FORMAT-AU-STEP0293.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12930-FORMAT-AU-STEP0293-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12940-AUDIT-FR-STEP0294
      *  Generated processing step 294 for FR
      * ───────────────────────────────────────────────────────────────
       12940-AUDIT-FR-STEP0294.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12940-AUDIT-FR-STEP0294-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12950-LOG-JP-STEP0295
      *  Generated processing step 295 for JP
      * ───────────────────────────────────────────────────────────────
       12950-LOG-JP-STEP0295.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12950-LOG-JP-STEP0295-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12960-VALIDATE-GB-STEP0296
      *  Generated processing step 296 for GB
      * ───────────────────────────────────────────────────────────────
       12960-VALIDATE-GB-STEP0296.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12960-VALIDATE-GB-STEP0296-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12970-PROCESS-DE-STEP0297
      *  Generated processing step 297 for DE
      * ───────────────────────────────────────────────────────────────
       12970-PROCESS-DE-STEP0297.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12970-PROCESS-DE-STEP0297-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12980-CHECK-US-STEP0298
      *  Generated processing step 298 for US
      * ───────────────────────────────────────────────────────────────
       12980-CHECK-US-STEP0298.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12980-CHECK-US-STEP0298-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  12990-ENRICH-SG-STEP0299
      *  Generated processing step 299 for SG
      * ───────────────────────────────────────────────────────────────
       12990-ENRICH-SG-STEP0299.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       12990-ENRICH-SG-STEP0299-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13000-ROUTE-HK-STEP0300
      *  Generated processing step 300 for HK
      * ───────────────────────────────────────────────────────────────
       13000-ROUTE-HK-STEP0300.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13000-ROUTE-HK-STEP0300-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13010-FORMAT-AU-STEP0301
      *  Generated processing step 301 for AU
      * ───────────────────────────────────────────────────────────────
       13010-FORMAT-AU-STEP0301.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13010-FORMAT-AU-STEP0301-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13020-AUDIT-FR-STEP0302
      *  Generated processing step 302 for FR
      * ───────────────────────────────────────────────────────────────
       13020-AUDIT-FR-STEP0302.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13020-AUDIT-FR-STEP0302-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13030-LOG-JP-STEP0303
      *  Generated processing step 303 for JP
      * ───────────────────────────────────────────────────────────────
       13030-LOG-JP-STEP0303.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13030-LOG-JP-STEP0303-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13040-VALIDATE-GB-STEP0304
      *  Generated processing step 304 for GB
      * ───────────────────────────────────────────────────────────────
       13040-VALIDATE-GB-STEP0304.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13040-VALIDATE-GB-STEP0304-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13050-PROCESS-DE-STEP0305
      *  Generated processing step 305 for DE
      * ───────────────────────────────────────────────────────────────
       13050-PROCESS-DE-STEP0305.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13050-PROCESS-DE-STEP0305-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13060-CHECK-US-STEP0306
      *  Generated processing step 306 for US
      * ───────────────────────────────────────────────────────────────
       13060-CHECK-US-STEP0306.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13060-CHECK-US-STEP0306-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13070-ENRICH-SG-STEP0307
      *  Generated processing step 307 for SG
      * ───────────────────────────────────────────────────────────────
       13070-ENRICH-SG-STEP0307.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13070-ENRICH-SG-STEP0307-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13080-ROUTE-HK-STEP0308
      *  Generated processing step 308 for HK
      * ───────────────────────────────────────────────────────────────
       13080-ROUTE-HK-STEP0308.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13080-ROUTE-HK-STEP0308-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13090-FORMAT-AU-STEP0309
      *  Generated processing step 309 for AU
      * ───────────────────────────────────────────────────────────────
       13090-FORMAT-AU-STEP0309.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13090-FORMAT-AU-STEP0309-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13100-AUDIT-FR-STEP0310
      *  Generated processing step 310 for FR
      * ───────────────────────────────────────────────────────────────
       13100-AUDIT-FR-STEP0310.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13100-AUDIT-FR-STEP0310-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13110-LOG-JP-STEP0311
      *  Generated processing step 311 for JP
      * ───────────────────────────────────────────────────────────────
       13110-LOG-JP-STEP0311.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13110-LOG-JP-STEP0311-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13120-VALIDATE-GB-STEP0312
      *  Generated processing step 312 for GB
      * ───────────────────────────────────────────────────────────────
       13120-VALIDATE-GB-STEP0312.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13120-VALIDATE-GB-STEP0312-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13130-PROCESS-DE-STEP0313
      *  Generated processing step 313 for DE
      * ───────────────────────────────────────────────────────────────
       13130-PROCESS-DE-STEP0313.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13130-PROCESS-DE-STEP0313-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13140-CHECK-US-STEP0314
      *  Generated processing step 314 for US
      * ───────────────────────────────────────────────────────────────
       13140-CHECK-US-STEP0314.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13140-CHECK-US-STEP0314-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13150-ENRICH-SG-STEP0315
      *  Generated processing step 315 for SG
      * ───────────────────────────────────────────────────────────────
       13150-ENRICH-SG-STEP0315.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13150-ENRICH-SG-STEP0315-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13160-ROUTE-HK-STEP0316
      *  Generated processing step 316 for HK
      * ───────────────────────────────────────────────────────────────
       13160-ROUTE-HK-STEP0316.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13160-ROUTE-HK-STEP0316-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13170-FORMAT-AU-STEP0317
      *  Generated processing step 317 for AU
      * ───────────────────────────────────────────────────────────────
       13170-FORMAT-AU-STEP0317.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13170-FORMAT-AU-STEP0317-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13180-AUDIT-FR-STEP0318
      *  Generated processing step 318 for FR
      * ───────────────────────────────────────────────────────────────
       13180-AUDIT-FR-STEP0318.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13180-AUDIT-FR-STEP0318-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13190-LOG-JP-STEP0319
      *  Generated processing step 319 for JP
      * ───────────────────────────────────────────────────────────────
       13190-LOG-JP-STEP0319.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13190-LOG-JP-STEP0319-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13200-VALIDATE-GB-STEP0320
      *  Generated processing step 320 for GB
      * ───────────────────────────────────────────────────────────────
       13200-VALIDATE-GB-STEP0320.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13200-VALIDATE-GB-STEP0320-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13210-PROCESS-DE-STEP0321
      *  Generated processing step 321 for DE
      * ───────────────────────────────────────────────────────────────
       13210-PROCESS-DE-STEP0321.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13210-PROCESS-DE-STEP0321-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13220-CHECK-US-STEP0322
      *  Generated processing step 322 for US
      * ───────────────────────────────────────────────────────────────
       13220-CHECK-US-STEP0322.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13220-CHECK-US-STEP0322-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13230-ENRICH-SG-STEP0323
      *  Generated processing step 323 for SG
      * ───────────────────────────────────────────────────────────────
       13230-ENRICH-SG-STEP0323.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13230-ENRICH-SG-STEP0323-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13240-ROUTE-HK-STEP0324
      *  Generated processing step 324 for HK
      * ───────────────────────────────────────────────────────────────
       13240-ROUTE-HK-STEP0324.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13240-ROUTE-HK-STEP0324-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13250-FORMAT-AU-STEP0325
      *  Generated processing step 325 for AU
      * ───────────────────────────────────────────────────────────────
       13250-FORMAT-AU-STEP0325.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13250-FORMAT-AU-STEP0325-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13260-AUDIT-FR-STEP0326
      *  Generated processing step 326 for FR
      * ───────────────────────────────────────────────────────────────
       13260-AUDIT-FR-STEP0326.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13260-AUDIT-FR-STEP0326-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13270-LOG-JP-STEP0327
      *  Generated processing step 327 for JP
      * ───────────────────────────────────────────────────────────────
       13270-LOG-JP-STEP0327.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13270-LOG-JP-STEP0327-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13280-VALIDATE-GB-STEP0328
      *  Generated processing step 328 for GB
      * ───────────────────────────────────────────────────────────────
       13280-VALIDATE-GB-STEP0328.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13280-VALIDATE-GB-STEP0328-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13290-PROCESS-DE-STEP0329
      *  Generated processing step 329 for DE
      * ───────────────────────────────────────────────────────────────
       13290-PROCESS-DE-STEP0329.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13290-PROCESS-DE-STEP0329-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13300-CHECK-US-STEP0330
      *  Generated processing step 330 for US
      * ───────────────────────────────────────────────────────────────
       13300-CHECK-US-STEP0330.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13300-CHECK-US-STEP0330-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13310-ENRICH-SG-STEP0331
      *  Generated processing step 331 for SG
      * ───────────────────────────────────────────────────────────────
       13310-ENRICH-SG-STEP0331.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13310-ENRICH-SG-STEP0331-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13320-ROUTE-HK-STEP0332
      *  Generated processing step 332 for HK
      * ───────────────────────────────────────────────────────────────
       13320-ROUTE-HK-STEP0332.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13320-ROUTE-HK-STEP0332-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13330-FORMAT-AU-STEP0333
      *  Generated processing step 333 for AU
      * ───────────────────────────────────────────────────────────────
       13330-FORMAT-AU-STEP0333.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13330-FORMAT-AU-STEP0333-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13340-AUDIT-FR-STEP0334
      *  Generated processing step 334 for FR
      * ───────────────────────────────────────────────────────────────
       13340-AUDIT-FR-STEP0334.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13340-AUDIT-FR-STEP0334-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13350-LOG-JP-STEP0335
      *  Generated processing step 335 for JP
      * ───────────────────────────────────────────────────────────────
       13350-LOG-JP-STEP0335.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13350-LOG-JP-STEP0335-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13360-VALIDATE-GB-STEP0336
      *  Generated processing step 336 for GB
      * ───────────────────────────────────────────────────────────────
       13360-VALIDATE-GB-STEP0336.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13360-VALIDATE-GB-STEP0336-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13370-PROCESS-DE-STEP0337
      *  Generated processing step 337 for DE
      * ───────────────────────────────────────────────────────────────
       13370-PROCESS-DE-STEP0337.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13370-PROCESS-DE-STEP0337-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13380-CHECK-US-STEP0338
      *  Generated processing step 338 for US
      * ───────────────────────────────────────────────────────────────
       13380-CHECK-US-STEP0338.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13380-CHECK-US-STEP0338-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13390-ENRICH-SG-STEP0339
      *  Generated processing step 339 for SG
      * ───────────────────────────────────────────────────────────────
       13390-ENRICH-SG-STEP0339.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13390-ENRICH-SG-STEP0339-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13400-ROUTE-HK-STEP0340
      *  Generated processing step 340 for HK
      * ───────────────────────────────────────────────────────────────
       13400-ROUTE-HK-STEP0340.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13400-ROUTE-HK-STEP0340-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13410-FORMAT-AU-STEP0341
      *  Generated processing step 341 for AU
      * ───────────────────────────────────────────────────────────────
       13410-FORMAT-AU-STEP0341.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13410-FORMAT-AU-STEP0341-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13420-AUDIT-FR-STEP0342
      *  Generated processing step 342 for FR
      * ───────────────────────────────────────────────────────────────
       13420-AUDIT-FR-STEP0342.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13420-AUDIT-FR-STEP0342-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13430-LOG-JP-STEP0343
      *  Generated processing step 343 for JP
      * ───────────────────────────────────────────────────────────────
       13430-LOG-JP-STEP0343.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13430-LOG-JP-STEP0343-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13440-VALIDATE-GB-STEP0344
      *  Generated processing step 344 for GB
      * ───────────────────────────────────────────────────────────────
       13440-VALIDATE-GB-STEP0344.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13440-VALIDATE-GB-STEP0344-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13450-PROCESS-DE-STEP0345
      *  Generated processing step 345 for DE
      * ───────────────────────────────────────────────────────────────
       13450-PROCESS-DE-STEP0345.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13450-PROCESS-DE-STEP0345-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13460-CHECK-US-STEP0346
      *  Generated processing step 346 for US
      * ───────────────────────────────────────────────────────────────
       13460-CHECK-US-STEP0346.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13460-CHECK-US-STEP0346-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13470-ENRICH-SG-STEP0347
      *  Generated processing step 347 for SG
      * ───────────────────────────────────────────────────────────────
       13470-ENRICH-SG-STEP0347.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13470-ENRICH-SG-STEP0347-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13480-ROUTE-HK-STEP0348
      *  Generated processing step 348 for HK
      * ───────────────────────────────────────────────────────────────
       13480-ROUTE-HK-STEP0348.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13480-ROUTE-HK-STEP0348-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13490-FORMAT-AU-STEP0349
      *  Generated processing step 349 for AU
      * ───────────────────────────────────────────────────────────────
       13490-FORMAT-AU-STEP0349.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13490-FORMAT-AU-STEP0349-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13500-AUDIT-FR-STEP0350
      *  Generated processing step 350 for FR
      * ───────────────────────────────────────────────────────────────
       13500-AUDIT-FR-STEP0350.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13500-AUDIT-FR-STEP0350-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13510-LOG-JP-STEP0351
      *  Generated processing step 351 for JP
      * ───────────────────────────────────────────────────────────────
       13510-LOG-JP-STEP0351.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13510-LOG-JP-STEP0351-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13520-VALIDATE-GB-STEP0352
      *  Generated processing step 352 for GB
      * ───────────────────────────────────────────────────────────────
       13520-VALIDATE-GB-STEP0352.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13520-VALIDATE-GB-STEP0352-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13530-PROCESS-DE-STEP0353
      *  Generated processing step 353 for DE
      * ───────────────────────────────────────────────────────────────
       13530-PROCESS-DE-STEP0353.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13530-PROCESS-DE-STEP0353-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13540-CHECK-US-STEP0354
      *  Generated processing step 354 for US
      * ───────────────────────────────────────────────────────────────
       13540-CHECK-US-STEP0354.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13540-CHECK-US-STEP0354-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13550-ENRICH-SG-STEP0355
      *  Generated processing step 355 for SG
      * ───────────────────────────────────────────────────────────────
       13550-ENRICH-SG-STEP0355.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13550-ENRICH-SG-STEP0355-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13560-ROUTE-HK-STEP0356
      *  Generated processing step 356 for HK
      * ───────────────────────────────────────────────────────────────
       13560-ROUTE-HK-STEP0356.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13560-ROUTE-HK-STEP0356-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13570-FORMAT-AU-STEP0357
      *  Generated processing step 357 for AU
      * ───────────────────────────────────────────────────────────────
       13570-FORMAT-AU-STEP0357.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13570-FORMAT-AU-STEP0357-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13580-AUDIT-FR-STEP0358
      *  Generated processing step 358 for FR
      * ───────────────────────────────────────────────────────────────
       13580-AUDIT-FR-STEP0358.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13580-AUDIT-FR-STEP0358-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13590-LOG-JP-STEP0359
      *  Generated processing step 359 for JP
      * ───────────────────────────────────────────────────────────────
       13590-LOG-JP-STEP0359.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13590-LOG-JP-STEP0359-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13600-VALIDATE-GB-STEP0360
      *  Generated processing step 360 for GB
      * ───────────────────────────────────────────────────────────────
       13600-VALIDATE-GB-STEP0360.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13600-VALIDATE-GB-STEP0360-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13610-PROCESS-DE-STEP0361
      *  Generated processing step 361 for DE
      * ───────────────────────────────────────────────────────────────
       13610-PROCESS-DE-STEP0361.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13610-PROCESS-DE-STEP0361-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13620-CHECK-US-STEP0362
      *  Generated processing step 362 for US
      * ───────────────────────────────────────────────────────────────
       13620-CHECK-US-STEP0362.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13620-CHECK-US-STEP0362-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13630-ENRICH-SG-STEP0363
      *  Generated processing step 363 for SG
      * ───────────────────────────────────────────────────────────────
       13630-ENRICH-SG-STEP0363.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13630-ENRICH-SG-STEP0363-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13640-ROUTE-HK-STEP0364
      *  Generated processing step 364 for HK
      * ───────────────────────────────────────────────────────────────
       13640-ROUTE-HK-STEP0364.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13640-ROUTE-HK-STEP0364-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13650-FORMAT-AU-STEP0365
      *  Generated processing step 365 for AU
      * ───────────────────────────────────────────────────────────────
       13650-FORMAT-AU-STEP0365.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13650-FORMAT-AU-STEP0365-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13660-AUDIT-FR-STEP0366
      *  Generated processing step 366 for FR
      * ───────────────────────────────────────────────────────────────
       13660-AUDIT-FR-STEP0366.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13660-AUDIT-FR-STEP0366-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13670-LOG-JP-STEP0367
      *  Generated processing step 367 for JP
      * ───────────────────────────────────────────────────────────────
       13670-LOG-JP-STEP0367.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13670-LOG-JP-STEP0367-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13680-VALIDATE-GB-STEP0368
      *  Generated processing step 368 for GB
      * ───────────────────────────────────────────────────────────────
       13680-VALIDATE-GB-STEP0368.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13680-VALIDATE-GB-STEP0368-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13690-PROCESS-DE-STEP0369
      *  Generated processing step 369 for DE
      * ───────────────────────────────────────────────────────────────
       13690-PROCESS-DE-STEP0369.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13690-PROCESS-DE-STEP0369-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13700-CHECK-US-STEP0370
      *  Generated processing step 370 for US
      * ───────────────────────────────────────────────────────────────
       13700-CHECK-US-STEP0370.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13700-CHECK-US-STEP0370-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13710-ENRICH-SG-STEP0371
      *  Generated processing step 371 for SG
      * ───────────────────────────────────────────────────────────────
       13710-ENRICH-SG-STEP0371.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13710-ENRICH-SG-STEP0371-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13720-ROUTE-HK-STEP0372
      *  Generated processing step 372 for HK
      * ───────────────────────────────────────────────────────────────
       13720-ROUTE-HK-STEP0372.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13720-ROUTE-HK-STEP0372-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13730-FORMAT-AU-STEP0373
      *  Generated processing step 373 for AU
      * ───────────────────────────────────────────────────────────────
       13730-FORMAT-AU-STEP0373.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13730-FORMAT-AU-STEP0373-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13740-AUDIT-FR-STEP0374
      *  Generated processing step 374 for FR
      * ───────────────────────────────────────────────────────────────
       13740-AUDIT-FR-STEP0374.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13740-AUDIT-FR-STEP0374-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13750-LOG-JP-STEP0375
      *  Generated processing step 375 for JP
      * ───────────────────────────────────────────────────────────────
       13750-LOG-JP-STEP0375.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13750-LOG-JP-STEP0375-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13760-VALIDATE-GB-STEP0376
      *  Generated processing step 376 for GB
      * ───────────────────────────────────────────────────────────────
       13760-VALIDATE-GB-STEP0376.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13760-VALIDATE-GB-STEP0376-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13770-PROCESS-DE-STEP0377
      *  Generated processing step 377 for DE
      * ───────────────────────────────────────────────────────────────
       13770-PROCESS-DE-STEP0377.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13770-PROCESS-DE-STEP0377-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13780-CHECK-US-STEP0378
      *  Generated processing step 378 for US
      * ───────────────────────────────────────────────────────────────
       13780-CHECK-US-STEP0378.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13780-CHECK-US-STEP0378-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13790-ENRICH-SG-STEP0379
      *  Generated processing step 379 for SG
      * ───────────────────────────────────────────────────────────────
       13790-ENRICH-SG-STEP0379.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13790-ENRICH-SG-STEP0379-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13800-ROUTE-HK-STEP0380
      *  Generated processing step 380 for HK
      * ───────────────────────────────────────────────────────────────
       13800-ROUTE-HK-STEP0380.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13800-ROUTE-HK-STEP0380-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13810-FORMAT-AU-STEP0381
      *  Generated processing step 381 for AU
      * ───────────────────────────────────────────────────────────────
       13810-FORMAT-AU-STEP0381.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13810-FORMAT-AU-STEP0381-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13820-AUDIT-FR-STEP0382
      *  Generated processing step 382 for FR
      * ───────────────────────────────────────────────────────────────
       13820-AUDIT-FR-STEP0382.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13820-AUDIT-FR-STEP0382-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13830-LOG-JP-STEP0383
      *  Generated processing step 383 for JP
      * ───────────────────────────────────────────────────────────────
       13830-LOG-JP-STEP0383.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13830-LOG-JP-STEP0383-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13840-VALIDATE-GB-STEP0384
      *  Generated processing step 384 for GB
      * ───────────────────────────────────────────────────────────────
       13840-VALIDATE-GB-STEP0384.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13840-VALIDATE-GB-STEP0384-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13850-PROCESS-DE-STEP0385
      *  Generated processing step 385 for DE
      * ───────────────────────────────────────────────────────────────
       13850-PROCESS-DE-STEP0385.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13850-PROCESS-DE-STEP0385-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13860-CHECK-US-STEP0386
      *  Generated processing step 386 for US
      * ───────────────────────────────────────────────────────────────
       13860-CHECK-US-STEP0386.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13860-CHECK-US-STEP0386-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13870-ENRICH-SG-STEP0387
      *  Generated processing step 387 for SG
      * ───────────────────────────────────────────────────────────────
       13870-ENRICH-SG-STEP0387.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13870-ENRICH-SG-STEP0387-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13880-ROUTE-HK-STEP0388
      *  Generated processing step 388 for HK
      * ───────────────────────────────────────────────────────────────
       13880-ROUTE-HK-STEP0388.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13880-ROUTE-HK-STEP0388-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13890-FORMAT-AU-STEP0389
      *  Generated processing step 389 for AU
      * ───────────────────────────────────────────────────────────────
       13890-FORMAT-AU-STEP0389.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13890-FORMAT-AU-STEP0389-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13900-AUDIT-FR-STEP0390
      *  Generated processing step 390 for FR
      * ───────────────────────────────────────────────────────────────
       13900-AUDIT-FR-STEP0390.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13900-AUDIT-FR-STEP0390-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13910-LOG-JP-STEP0391
      *  Generated processing step 391 for JP
      * ───────────────────────────────────────────────────────────────
       13910-LOG-JP-STEP0391.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13910-LOG-JP-STEP0391-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13920-VALIDATE-GB-STEP0392
      *  Generated processing step 392 for GB
      * ───────────────────────────────────────────────────────────────
       13920-VALIDATE-GB-STEP0392.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13920-VALIDATE-GB-STEP0392-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13930-PROCESS-DE-STEP0393
      *  Generated processing step 393 for DE
      * ───────────────────────────────────────────────────────────────
       13930-PROCESS-DE-STEP0393.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13930-PROCESS-DE-STEP0393-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13940-CHECK-US-STEP0394
      *  Generated processing step 394 for US
      * ───────────────────────────────────────────────────────────────
       13940-CHECK-US-STEP0394.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13940-CHECK-US-STEP0394-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13950-ENRICH-SG-STEP0395
      *  Generated processing step 395 for SG
      * ───────────────────────────────────────────────────────────────
       13950-ENRICH-SG-STEP0395.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13950-ENRICH-SG-STEP0395-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13960-ROUTE-HK-STEP0396
      *  Generated processing step 396 for HK
      * ───────────────────────────────────────────────────────────────
       13960-ROUTE-HK-STEP0396.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13960-ROUTE-HK-STEP0396-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13970-FORMAT-AU-STEP0397
      *  Generated processing step 397 for AU
      * ───────────────────────────────────────────────────────────────
       13970-FORMAT-AU-STEP0397.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13970-FORMAT-AU-STEP0397-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13980-AUDIT-FR-STEP0398
      *  Generated processing step 398 for FR
      * ───────────────────────────────────────────────────────────────
       13980-AUDIT-FR-STEP0398.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13980-AUDIT-FR-STEP0398-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  13990-LOG-JP-STEP0399
      *  Generated processing step 399 for JP
      * ───────────────────────────────────────────────────────────────
       13990-LOG-JP-STEP0399.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       13990-LOG-JP-STEP0399-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14000-VALIDATE-GB-STEP0400
      *  Generated processing step 400 for GB
      * ───────────────────────────────────────────────────────────────
       14000-VALIDATE-GB-STEP0400.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14000-VALIDATE-GB-STEP0400-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14010-PROCESS-DE-STEP0401
      *  Generated processing step 401 for DE
      * ───────────────────────────────────────────────────────────────
       14010-PROCESS-DE-STEP0401.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14010-PROCESS-DE-STEP0401-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14020-CHECK-US-STEP0402
      *  Generated processing step 402 for US
      * ───────────────────────────────────────────────────────────────
       14020-CHECK-US-STEP0402.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14020-CHECK-US-STEP0402-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14030-ENRICH-SG-STEP0403
      *  Generated processing step 403 for SG
      * ───────────────────────────────────────────────────────────────
       14030-ENRICH-SG-STEP0403.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14030-ENRICH-SG-STEP0403-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14040-ROUTE-HK-STEP0404
      *  Generated processing step 404 for HK
      * ───────────────────────────────────────────────────────────────
       14040-ROUTE-HK-STEP0404.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14040-ROUTE-HK-STEP0404-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14050-FORMAT-AU-STEP0405
      *  Generated processing step 405 for AU
      * ───────────────────────────────────────────────────────────────
       14050-FORMAT-AU-STEP0405.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14050-FORMAT-AU-STEP0405-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14060-AUDIT-FR-STEP0406
      *  Generated processing step 406 for FR
      * ───────────────────────────────────────────────────────────────
       14060-AUDIT-FR-STEP0406.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14060-AUDIT-FR-STEP0406-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14070-LOG-JP-STEP0407
      *  Generated processing step 407 for JP
      * ───────────────────────────────────────────────────────────────
       14070-LOG-JP-STEP0407.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14070-LOG-JP-STEP0407-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14080-VALIDATE-GB-STEP0408
      *  Generated processing step 408 for GB
      * ───────────────────────────────────────────────────────────────
       14080-VALIDATE-GB-STEP0408.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14080-VALIDATE-GB-STEP0408-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14090-PROCESS-DE-STEP0409
      *  Generated processing step 409 for DE
      * ───────────────────────────────────────────────────────────────
       14090-PROCESS-DE-STEP0409.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14090-PROCESS-DE-STEP0409-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14100-CHECK-US-STEP0410
      *  Generated processing step 410 for US
      * ───────────────────────────────────────────────────────────────
       14100-CHECK-US-STEP0410.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14100-CHECK-US-STEP0410-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14110-ENRICH-SG-STEP0411
      *  Generated processing step 411 for SG
      * ───────────────────────────────────────────────────────────────
       14110-ENRICH-SG-STEP0411.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14110-ENRICH-SG-STEP0411-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14120-ROUTE-HK-STEP0412
      *  Generated processing step 412 for HK
      * ───────────────────────────────────────────────────────────────
       14120-ROUTE-HK-STEP0412.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14120-ROUTE-HK-STEP0412-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14130-FORMAT-AU-STEP0413
      *  Generated processing step 413 for AU
      * ───────────────────────────────────────────────────────────────
       14130-FORMAT-AU-STEP0413.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14130-FORMAT-AU-STEP0413-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14140-AUDIT-FR-STEP0414
      *  Generated processing step 414 for FR
      * ───────────────────────────────────────────────────────────────
       14140-AUDIT-FR-STEP0414.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14140-AUDIT-FR-STEP0414-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14150-LOG-JP-STEP0415
      *  Generated processing step 415 for JP
      * ───────────────────────────────────────────────────────────────
       14150-LOG-JP-STEP0415.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14150-LOG-JP-STEP0415-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14160-VALIDATE-GB-STEP0416
      *  Generated processing step 416 for GB
      * ───────────────────────────────────────────────────────────────
       14160-VALIDATE-GB-STEP0416.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14160-VALIDATE-GB-STEP0416-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14170-PROCESS-DE-STEP0417
      *  Generated processing step 417 for DE
      * ───────────────────────────────────────────────────────────────
       14170-PROCESS-DE-STEP0417.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14170-PROCESS-DE-STEP0417-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14180-CHECK-US-STEP0418
      *  Generated processing step 418 for US
      * ───────────────────────────────────────────────────────────────
       14180-CHECK-US-STEP0418.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14180-CHECK-US-STEP0418-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14190-ENRICH-SG-STEP0419
      *  Generated processing step 419 for SG
      * ───────────────────────────────────────────────────────────────
       14190-ENRICH-SG-STEP0419.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14190-ENRICH-SG-STEP0419-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14200-ROUTE-HK-STEP0420
      *  Generated processing step 420 for HK
      * ───────────────────────────────────────────────────────────────
       14200-ROUTE-HK-STEP0420.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14200-ROUTE-HK-STEP0420-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14210-FORMAT-AU-STEP0421
      *  Generated processing step 421 for AU
      * ───────────────────────────────────────────────────────────────
       14210-FORMAT-AU-STEP0421.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14210-FORMAT-AU-STEP0421-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14220-AUDIT-FR-STEP0422
      *  Generated processing step 422 for FR
      * ───────────────────────────────────────────────────────────────
       14220-AUDIT-FR-STEP0422.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14220-AUDIT-FR-STEP0422-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14230-LOG-JP-STEP0423
      *  Generated processing step 423 for JP
      * ───────────────────────────────────────────────────────────────
       14230-LOG-JP-STEP0423.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14230-LOG-JP-STEP0423-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14240-VALIDATE-GB-STEP0424
      *  Generated processing step 424 for GB
      * ───────────────────────────────────────────────────────────────
       14240-VALIDATE-GB-STEP0424.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14240-VALIDATE-GB-STEP0424-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14250-PROCESS-DE-STEP0425
      *  Generated processing step 425 for DE
      * ───────────────────────────────────────────────────────────────
       14250-PROCESS-DE-STEP0425.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14250-PROCESS-DE-STEP0425-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14260-CHECK-US-STEP0426
      *  Generated processing step 426 for US
      * ───────────────────────────────────────────────────────────────
       14260-CHECK-US-STEP0426.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14260-CHECK-US-STEP0426-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14270-ENRICH-SG-STEP0427
      *  Generated processing step 427 for SG
      * ───────────────────────────────────────────────────────────────
       14270-ENRICH-SG-STEP0427.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14270-ENRICH-SG-STEP0427-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14280-ROUTE-HK-STEP0428
      *  Generated processing step 428 for HK
      * ───────────────────────────────────────────────────────────────
       14280-ROUTE-HK-STEP0428.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14280-ROUTE-HK-STEP0428-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14290-FORMAT-AU-STEP0429
      *  Generated processing step 429 for AU
      * ───────────────────────────────────────────────────────────────
       14290-FORMAT-AU-STEP0429.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14290-FORMAT-AU-STEP0429-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14300-AUDIT-FR-STEP0430
      *  Generated processing step 430 for FR
      * ───────────────────────────────────────────────────────────────
       14300-AUDIT-FR-STEP0430.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14300-AUDIT-FR-STEP0430-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14310-LOG-JP-STEP0431
      *  Generated processing step 431 for JP
      * ───────────────────────────────────────────────────────────────
       14310-LOG-JP-STEP0431.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14310-LOG-JP-STEP0431-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14320-VALIDATE-GB-STEP0432
      *  Generated processing step 432 for GB
      * ───────────────────────────────────────────────────────────────
       14320-VALIDATE-GB-STEP0432.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14320-VALIDATE-GB-STEP0432-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14330-PROCESS-DE-STEP0433
      *  Generated processing step 433 for DE
      * ───────────────────────────────────────────────────────────────
       14330-PROCESS-DE-STEP0433.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14330-PROCESS-DE-STEP0433-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14340-CHECK-US-STEP0434
      *  Generated processing step 434 for US
      * ───────────────────────────────────────────────────────────────
       14340-CHECK-US-STEP0434.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14340-CHECK-US-STEP0434-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14350-ENRICH-SG-STEP0435
      *  Generated processing step 435 for SG
      * ───────────────────────────────────────────────────────────────
       14350-ENRICH-SG-STEP0435.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14350-ENRICH-SG-STEP0435-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14360-ROUTE-HK-STEP0436
      *  Generated processing step 436 for HK
      * ───────────────────────────────────────────────────────────────
       14360-ROUTE-HK-STEP0436.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14360-ROUTE-HK-STEP0436-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14370-FORMAT-AU-STEP0437
      *  Generated processing step 437 for AU
      * ───────────────────────────────────────────────────────────────
       14370-FORMAT-AU-STEP0437.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14370-FORMAT-AU-STEP0437-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14380-AUDIT-FR-STEP0438
      *  Generated processing step 438 for FR
      * ───────────────────────────────────────────────────────────────
       14380-AUDIT-FR-STEP0438.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14380-AUDIT-FR-STEP0438-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14390-LOG-JP-STEP0439
      *  Generated processing step 439 for JP
      * ───────────────────────────────────────────────────────────────
       14390-LOG-JP-STEP0439.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14390-LOG-JP-STEP0439-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14400-VALIDATE-GB-STEP0440
      *  Generated processing step 440 for GB
      * ───────────────────────────────────────────────────────────────
       14400-VALIDATE-GB-STEP0440.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14400-VALIDATE-GB-STEP0440-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14410-PROCESS-DE-STEP0441
      *  Generated processing step 441 for DE
      * ───────────────────────────────────────────────────────────────
       14410-PROCESS-DE-STEP0441.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14410-PROCESS-DE-STEP0441-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14420-CHECK-US-STEP0442
      *  Generated processing step 442 for US
      * ───────────────────────────────────────────────────────────────
       14420-CHECK-US-STEP0442.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14420-CHECK-US-STEP0442-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14430-ENRICH-SG-STEP0443
      *  Generated processing step 443 for SG
      * ───────────────────────────────────────────────────────────────
       14430-ENRICH-SG-STEP0443.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14430-ENRICH-SG-STEP0443-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14440-ROUTE-HK-STEP0444
      *  Generated processing step 444 for HK
      * ───────────────────────────────────────────────────────────────
       14440-ROUTE-HK-STEP0444.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14440-ROUTE-HK-STEP0444-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14450-FORMAT-AU-STEP0445
      *  Generated processing step 445 for AU
      * ───────────────────────────────────────────────────────────────
       14450-FORMAT-AU-STEP0445.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14450-FORMAT-AU-STEP0445-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14460-AUDIT-FR-STEP0446
      *  Generated processing step 446 for FR
      * ───────────────────────────────────────────────────────────────
       14460-AUDIT-FR-STEP0446.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14460-AUDIT-FR-STEP0446-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14470-LOG-JP-STEP0447
      *  Generated processing step 447 for JP
      * ───────────────────────────────────────────────────────────────
       14470-LOG-JP-STEP0447.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14470-LOG-JP-STEP0447-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14480-VALIDATE-GB-STEP0448
      *  Generated processing step 448 for GB
      * ───────────────────────────────────────────────────────────────
       14480-VALIDATE-GB-STEP0448.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14480-VALIDATE-GB-STEP0448-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14490-PROCESS-DE-STEP0449
      *  Generated processing step 449 for DE
      * ───────────────────────────────────────────────────────────────
       14490-PROCESS-DE-STEP0449.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14490-PROCESS-DE-STEP0449-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14500-CHECK-US-STEP0450
      *  Generated processing step 450 for US
      * ───────────────────────────────────────────────────────────────
       14500-CHECK-US-STEP0450.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14500-CHECK-US-STEP0450-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14510-ENRICH-SG-STEP0451
      *  Generated processing step 451 for SG
      * ───────────────────────────────────────────────────────────────
       14510-ENRICH-SG-STEP0451.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14510-ENRICH-SG-STEP0451-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14520-ROUTE-HK-STEP0452
      *  Generated processing step 452 for HK
      * ───────────────────────────────────────────────────────────────
       14520-ROUTE-HK-STEP0452.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14520-ROUTE-HK-STEP0452-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14530-FORMAT-AU-STEP0453
      *  Generated processing step 453 for AU
      * ───────────────────────────────────────────────────────────────
       14530-FORMAT-AU-STEP0453.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14530-FORMAT-AU-STEP0453-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14540-AUDIT-FR-STEP0454
      *  Generated processing step 454 for FR
      * ───────────────────────────────────────────────────────────────
       14540-AUDIT-FR-STEP0454.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14540-AUDIT-FR-STEP0454-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14550-LOG-JP-STEP0455
      *  Generated processing step 455 for JP
      * ───────────────────────────────────────────────────────────────
       14550-LOG-JP-STEP0455.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14550-LOG-JP-STEP0455-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14560-VALIDATE-GB-STEP0456
      *  Generated processing step 456 for GB
      * ───────────────────────────────────────────────────────────────
       14560-VALIDATE-GB-STEP0456.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14560-VALIDATE-GB-STEP0456-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14570-PROCESS-DE-STEP0457
      *  Generated processing step 457 for DE
      * ───────────────────────────────────────────────────────────────
       14570-PROCESS-DE-STEP0457.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14570-PROCESS-DE-STEP0457-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14580-CHECK-US-STEP0458
      *  Generated processing step 458 for US
      * ───────────────────────────────────────────────────────────────
       14580-CHECK-US-STEP0458.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14580-CHECK-US-STEP0458-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14590-ENRICH-SG-STEP0459
      *  Generated processing step 459 for SG
      * ───────────────────────────────────────────────────────────────
       14590-ENRICH-SG-STEP0459.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14590-ENRICH-SG-STEP0459-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14600-ROUTE-HK-STEP0460
      *  Generated processing step 460 for HK
      * ───────────────────────────────────────────────────────────────
       14600-ROUTE-HK-STEP0460.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14600-ROUTE-HK-STEP0460-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14610-FORMAT-AU-STEP0461
      *  Generated processing step 461 for AU
      * ───────────────────────────────────────────────────────────────
       14610-FORMAT-AU-STEP0461.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14610-FORMAT-AU-STEP0461-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14620-AUDIT-FR-STEP0462
      *  Generated processing step 462 for FR
      * ───────────────────────────────────────────────────────────────
       14620-AUDIT-FR-STEP0462.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14620-AUDIT-FR-STEP0462-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14630-LOG-JP-STEP0463
      *  Generated processing step 463 for JP
      * ───────────────────────────────────────────────────────────────
       14630-LOG-JP-STEP0463.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14630-LOG-JP-STEP0463-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14640-VALIDATE-GB-STEP0464
      *  Generated processing step 464 for GB
      * ───────────────────────────────────────────────────────────────
       14640-VALIDATE-GB-STEP0464.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14640-VALIDATE-GB-STEP0464-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14650-PROCESS-DE-STEP0465
      *  Generated processing step 465 for DE
      * ───────────────────────────────────────────────────────────────
       14650-PROCESS-DE-STEP0465.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14650-PROCESS-DE-STEP0465-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14660-CHECK-US-STEP0466
      *  Generated processing step 466 for US
      * ───────────────────────────────────────────────────────────────
       14660-CHECK-US-STEP0466.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14660-CHECK-US-STEP0466-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14670-ENRICH-SG-STEP0467
      *  Generated processing step 467 for SG
      * ───────────────────────────────────────────────────────────────
       14670-ENRICH-SG-STEP0467.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14670-ENRICH-SG-STEP0467-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14680-ROUTE-HK-STEP0468
      *  Generated processing step 468 for HK
      * ───────────────────────────────────────────────────────────────
       14680-ROUTE-HK-STEP0468.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14680-ROUTE-HK-STEP0468-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14690-FORMAT-AU-STEP0469
      *  Generated processing step 469 for AU
      * ───────────────────────────────────────────────────────────────
       14690-FORMAT-AU-STEP0469.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14690-FORMAT-AU-STEP0469-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14700-AUDIT-FR-STEP0470
      *  Generated processing step 470 for FR
      * ───────────────────────────────────────────────────────────────
       14700-AUDIT-FR-STEP0470.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14700-AUDIT-FR-STEP0470-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14710-LOG-JP-STEP0471
      *  Generated processing step 471 for JP
      * ───────────────────────────────────────────────────────────────
       14710-LOG-JP-STEP0471.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14710-LOG-JP-STEP0471-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14720-VALIDATE-GB-STEP0472
      *  Generated processing step 472 for GB
      * ───────────────────────────────────────────────────────────────
       14720-VALIDATE-GB-STEP0472.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14720-VALIDATE-GB-STEP0472-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14730-PROCESS-DE-STEP0473
      *  Generated processing step 473 for DE
      * ───────────────────────────────────────────────────────────────
       14730-PROCESS-DE-STEP0473.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14730-PROCESS-DE-STEP0473-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14740-CHECK-US-STEP0474
      *  Generated processing step 474 for US
      * ───────────────────────────────────────────────────────────────
       14740-CHECK-US-STEP0474.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14740-CHECK-US-STEP0474-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14750-ENRICH-SG-STEP0475
      *  Generated processing step 475 for SG
      * ───────────────────────────────────────────────────────────────
       14750-ENRICH-SG-STEP0475.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14750-ENRICH-SG-STEP0475-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14760-ROUTE-HK-STEP0476
      *  Generated processing step 476 for HK
      * ───────────────────────────────────────────────────────────────
       14760-ROUTE-HK-STEP0476.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14760-ROUTE-HK-STEP0476-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14770-FORMAT-AU-STEP0477
      *  Generated processing step 477 for AU
      * ───────────────────────────────────────────────────────────────
       14770-FORMAT-AU-STEP0477.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14770-FORMAT-AU-STEP0477-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14780-AUDIT-FR-STEP0478
      *  Generated processing step 478 for FR
      * ───────────────────────────────────────────────────────────────
       14780-AUDIT-FR-STEP0478.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14780-AUDIT-FR-STEP0478-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14790-LOG-JP-STEP0479
      *  Generated processing step 479 for JP
      * ───────────────────────────────────────────────────────────────
       14790-LOG-JP-STEP0479.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14790-LOG-JP-STEP0479-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14800-VALIDATE-GB-STEP0480
      *  Generated processing step 480 for GB
      * ───────────────────────────────────────────────────────────────
       14800-VALIDATE-GB-STEP0480.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14800-VALIDATE-GB-STEP0480-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14810-PROCESS-DE-STEP0481
      *  Generated processing step 481 for DE
      * ───────────────────────────────────────────────────────────────
       14810-PROCESS-DE-STEP0481.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14810-PROCESS-DE-STEP0481-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14820-CHECK-US-STEP0482
      *  Generated processing step 482 for US
      * ───────────────────────────────────────────────────────────────
       14820-CHECK-US-STEP0482.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14820-CHECK-US-STEP0482-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14830-ENRICH-SG-STEP0483
      *  Generated processing step 483 for SG
      * ───────────────────────────────────────────────────────────────
       14830-ENRICH-SG-STEP0483.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14830-ENRICH-SG-STEP0483-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14840-ROUTE-HK-STEP0484
      *  Generated processing step 484 for HK
      * ───────────────────────────────────────────────────────────────
       14840-ROUTE-HK-STEP0484.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14840-ROUTE-HK-STEP0484-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14850-FORMAT-AU-STEP0485
      *  Generated processing step 485 for AU
      * ───────────────────────────────────────────────────────────────
       14850-FORMAT-AU-STEP0485.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14850-FORMAT-AU-STEP0485-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14860-AUDIT-FR-STEP0486
      *  Generated processing step 486 for FR
      * ───────────────────────────────────────────────────────────────
       14860-AUDIT-FR-STEP0486.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14860-AUDIT-FR-STEP0486-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14870-LOG-JP-STEP0487
      *  Generated processing step 487 for JP
      * ───────────────────────────────────────────────────────────────
       14870-LOG-JP-STEP0487.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14870-LOG-JP-STEP0487-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14880-VALIDATE-GB-STEP0488
      *  Generated processing step 488 for GB
      * ───────────────────────────────────────────────────────────────
       14880-VALIDATE-GB-STEP0488.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14880-VALIDATE-GB-STEP0488-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14890-PROCESS-DE-STEP0489
      *  Generated processing step 489 for DE
      * ───────────────────────────────────────────────────────────────
       14890-PROCESS-DE-STEP0489.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14890-PROCESS-DE-STEP0489-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14900-CHECK-US-STEP0490
      *  Generated processing step 490 for US
      * ───────────────────────────────────────────────────────────────
       14900-CHECK-US-STEP0490.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14900-CHECK-US-STEP0490-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14910-ENRICH-SG-STEP0491
      *  Generated processing step 491 for SG
      * ───────────────────────────────────────────────────────────────
       14910-ENRICH-SG-STEP0491.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14910-ENRICH-SG-STEP0491-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14920-ROUTE-HK-STEP0492
      *  Generated processing step 492 for HK
      * ───────────────────────────────────────────────────────────────
       14920-ROUTE-HK-STEP0492.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14920-ROUTE-HK-STEP0492-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14930-FORMAT-AU-STEP0493
      *  Generated processing step 493 for AU
      * ───────────────────────────────────────────────────────────────
       14930-FORMAT-AU-STEP0493.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14930-FORMAT-AU-STEP0493-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14940-AUDIT-FR-STEP0494
      *  Generated processing step 494 for FR
      * ───────────────────────────────────────────────────────────────
       14940-AUDIT-FR-STEP0494.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14940-AUDIT-FR-STEP0494-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14950-LOG-JP-STEP0495
      *  Generated processing step 495 for JP
      * ───────────────────────────────────────────────────────────────
       14950-LOG-JP-STEP0495.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14950-LOG-JP-STEP0495-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14960-VALIDATE-GB-STEP0496
      *  Generated processing step 496 for GB
      * ───────────────────────────────────────────────────────────────
       14960-VALIDATE-GB-STEP0496.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14960-VALIDATE-GB-STEP0496-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14970-PROCESS-DE-STEP0497
      *  Generated processing step 497 for DE
      * ───────────────────────────────────────────────────────────────
       14970-PROCESS-DE-STEP0497.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14970-PROCESS-DE-STEP0497-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14980-CHECK-US-STEP0498
      *  Generated processing step 498 for US
      * ───────────────────────────────────────────────────────────────
       14980-CHECK-US-STEP0498.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14980-CHECK-US-STEP0498-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  14990-ENRICH-SG-STEP0499
      *  Generated processing step 499 for SG
      * ───────────────────────────────────────────────────────────────
       14990-ENRICH-SG-STEP0499.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       14990-ENRICH-SG-STEP0499-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15000-ROUTE-HK-STEP0500
      *  Generated processing step 500 for HK
      * ───────────────────────────────────────────────────────────────
       15000-ROUTE-HK-STEP0500.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15000-ROUTE-HK-STEP0500-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15010-FORMAT-AU-STEP0501
      *  Generated processing step 501 for AU
      * ───────────────────────────────────────────────────────────────
       15010-FORMAT-AU-STEP0501.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15010-FORMAT-AU-STEP0501-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15020-AUDIT-FR-STEP0502
      *  Generated processing step 502 for FR
      * ───────────────────────────────────────────────────────────────
       15020-AUDIT-FR-STEP0502.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15020-AUDIT-FR-STEP0502-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15030-LOG-JP-STEP0503
      *  Generated processing step 503 for JP
      * ───────────────────────────────────────────────────────────────
       15030-LOG-JP-STEP0503.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15030-LOG-JP-STEP0503-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15040-VALIDATE-GB-STEP0504
      *  Generated processing step 504 for GB
      * ───────────────────────────────────────────────────────────────
       15040-VALIDATE-GB-STEP0504.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15040-VALIDATE-GB-STEP0504-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15050-PROCESS-DE-STEP0505
      *  Generated processing step 505 for DE
      * ───────────────────────────────────────────────────────────────
       15050-PROCESS-DE-STEP0505.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15050-PROCESS-DE-STEP0505-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15060-CHECK-US-STEP0506
      *  Generated processing step 506 for US
      * ───────────────────────────────────────────────────────────────
       15060-CHECK-US-STEP0506.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15060-CHECK-US-STEP0506-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15070-ENRICH-SG-STEP0507
      *  Generated processing step 507 for SG
      * ───────────────────────────────────────────────────────────────
       15070-ENRICH-SG-STEP0507.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15070-ENRICH-SG-STEP0507-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15080-ROUTE-HK-STEP0508
      *  Generated processing step 508 for HK
      * ───────────────────────────────────────────────────────────────
       15080-ROUTE-HK-STEP0508.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15080-ROUTE-HK-STEP0508-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15090-FORMAT-AU-STEP0509
      *  Generated processing step 509 for AU
      * ───────────────────────────────────────────────────────────────
       15090-FORMAT-AU-STEP0509.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15090-FORMAT-AU-STEP0509-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15100-AUDIT-FR-STEP0510
      *  Generated processing step 510 for FR
      * ───────────────────────────────────────────────────────────────
       15100-AUDIT-FR-STEP0510.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15100-AUDIT-FR-STEP0510-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15110-LOG-JP-STEP0511
      *  Generated processing step 511 for JP
      * ───────────────────────────────────────────────────────────────
       15110-LOG-JP-STEP0511.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15110-LOG-JP-STEP0511-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15120-VALIDATE-GB-STEP0512
      *  Generated processing step 512 for GB
      * ───────────────────────────────────────────────────────────────
       15120-VALIDATE-GB-STEP0512.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15120-VALIDATE-GB-STEP0512-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15130-PROCESS-DE-STEP0513
      *  Generated processing step 513 for DE
      * ───────────────────────────────────────────────────────────────
       15130-PROCESS-DE-STEP0513.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15130-PROCESS-DE-STEP0513-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15140-CHECK-US-STEP0514
      *  Generated processing step 514 for US
      * ───────────────────────────────────────────────────────────────
       15140-CHECK-US-STEP0514.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15140-CHECK-US-STEP0514-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15150-ENRICH-SG-STEP0515
      *  Generated processing step 515 for SG
      * ───────────────────────────────────────────────────────────────
       15150-ENRICH-SG-STEP0515.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15150-ENRICH-SG-STEP0515-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15160-ROUTE-HK-STEP0516
      *  Generated processing step 516 for HK
      * ───────────────────────────────────────────────────────────────
       15160-ROUTE-HK-STEP0516.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15160-ROUTE-HK-STEP0516-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15170-FORMAT-AU-STEP0517
      *  Generated processing step 517 for AU
      * ───────────────────────────────────────────────────────────────
       15170-FORMAT-AU-STEP0517.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15170-FORMAT-AU-STEP0517-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15180-AUDIT-FR-STEP0518
      *  Generated processing step 518 for FR
      * ───────────────────────────────────────────────────────────────
       15180-AUDIT-FR-STEP0518.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15180-AUDIT-FR-STEP0518-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15190-LOG-JP-STEP0519
      *  Generated processing step 519 for JP
      * ───────────────────────────────────────────────────────────────
       15190-LOG-JP-STEP0519.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15190-LOG-JP-STEP0519-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15200-VALIDATE-GB-STEP0520
      *  Generated processing step 520 for GB
      * ───────────────────────────────────────────────────────────────
       15200-VALIDATE-GB-STEP0520.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15200-VALIDATE-GB-STEP0520-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15210-PROCESS-DE-STEP0521
      *  Generated processing step 521 for DE
      * ───────────────────────────────────────────────────────────────
       15210-PROCESS-DE-STEP0521.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15210-PROCESS-DE-STEP0521-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15220-CHECK-US-STEP0522
      *  Generated processing step 522 for US
      * ───────────────────────────────────────────────────────────────
       15220-CHECK-US-STEP0522.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15220-CHECK-US-STEP0522-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15230-ENRICH-SG-STEP0523
      *  Generated processing step 523 for SG
      * ───────────────────────────────────────────────────────────────
       15230-ENRICH-SG-STEP0523.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15230-ENRICH-SG-STEP0523-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15240-ROUTE-HK-STEP0524
      *  Generated processing step 524 for HK
      * ───────────────────────────────────────────────────────────────
       15240-ROUTE-HK-STEP0524.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15240-ROUTE-HK-STEP0524-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15250-FORMAT-AU-STEP0525
      *  Generated processing step 525 for AU
      * ───────────────────────────────────────────────────────────────
       15250-FORMAT-AU-STEP0525.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15250-FORMAT-AU-STEP0525-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15260-AUDIT-FR-STEP0526
      *  Generated processing step 526 for FR
      * ───────────────────────────────────────────────────────────────
       15260-AUDIT-FR-STEP0526.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15260-AUDIT-FR-STEP0526-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15270-LOG-JP-STEP0527
      *  Generated processing step 527 for JP
      * ───────────────────────────────────────────────────────────────
       15270-LOG-JP-STEP0527.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15270-LOG-JP-STEP0527-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15280-VALIDATE-GB-STEP0528
      *  Generated processing step 528 for GB
      * ───────────────────────────────────────────────────────────────
       15280-VALIDATE-GB-STEP0528.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15280-VALIDATE-GB-STEP0528-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15290-PROCESS-DE-STEP0529
      *  Generated processing step 529 for DE
      * ───────────────────────────────────────────────────────────────
       15290-PROCESS-DE-STEP0529.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15290-PROCESS-DE-STEP0529-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15300-CHECK-US-STEP0530
      *  Generated processing step 530 for US
      * ───────────────────────────────────────────────────────────────
       15300-CHECK-US-STEP0530.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15300-CHECK-US-STEP0530-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15310-ENRICH-SG-STEP0531
      *  Generated processing step 531 for SG
      * ───────────────────────────────────────────────────────────────
       15310-ENRICH-SG-STEP0531.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15310-ENRICH-SG-STEP0531-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15320-ROUTE-HK-STEP0532
      *  Generated processing step 532 for HK
      * ───────────────────────────────────────────────────────────────
       15320-ROUTE-HK-STEP0532.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15320-ROUTE-HK-STEP0532-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15330-FORMAT-AU-STEP0533
      *  Generated processing step 533 for AU
      * ───────────────────────────────────────────────────────────────
       15330-FORMAT-AU-STEP0533.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15330-FORMAT-AU-STEP0533-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15340-AUDIT-FR-STEP0534
      *  Generated processing step 534 for FR
      * ───────────────────────────────────────────────────────────────
       15340-AUDIT-FR-STEP0534.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15340-AUDIT-FR-STEP0534-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15350-LOG-JP-STEP0535
      *  Generated processing step 535 for JP
      * ───────────────────────────────────────────────────────────────
       15350-LOG-JP-STEP0535.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15350-LOG-JP-STEP0535-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15360-VALIDATE-GB-STEP0536
      *  Generated processing step 536 for GB
      * ───────────────────────────────────────────────────────────────
       15360-VALIDATE-GB-STEP0536.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15360-VALIDATE-GB-STEP0536-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15370-PROCESS-DE-STEP0537
      *  Generated processing step 537 for DE
      * ───────────────────────────────────────────────────────────────
       15370-PROCESS-DE-STEP0537.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15370-PROCESS-DE-STEP0537-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15380-CHECK-US-STEP0538
      *  Generated processing step 538 for US
      * ───────────────────────────────────────────────────────────────
       15380-CHECK-US-STEP0538.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15380-CHECK-US-STEP0538-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15390-ENRICH-SG-STEP0539
      *  Generated processing step 539 for SG
      * ───────────────────────────────────────────────────────────────
       15390-ENRICH-SG-STEP0539.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15390-ENRICH-SG-STEP0539-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15400-ROUTE-HK-STEP0540
      *  Generated processing step 540 for HK
      * ───────────────────────────────────────────────────────────────
       15400-ROUTE-HK-STEP0540.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15400-ROUTE-HK-STEP0540-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15410-FORMAT-AU-STEP0541
      *  Generated processing step 541 for AU
      * ───────────────────────────────────────────────────────────────
       15410-FORMAT-AU-STEP0541.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15410-FORMAT-AU-STEP0541-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15420-AUDIT-FR-STEP0542
      *  Generated processing step 542 for FR
      * ───────────────────────────────────────────────────────────────
       15420-AUDIT-FR-STEP0542.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15420-AUDIT-FR-STEP0542-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15430-LOG-JP-STEP0543
      *  Generated processing step 543 for JP
      * ───────────────────────────────────────────────────────────────
       15430-LOG-JP-STEP0543.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15430-LOG-JP-STEP0543-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15440-VALIDATE-GB-STEP0544
      *  Generated processing step 544 for GB
      * ───────────────────────────────────────────────────────────────
       15440-VALIDATE-GB-STEP0544.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15440-VALIDATE-GB-STEP0544-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15450-PROCESS-DE-STEP0545
      *  Generated processing step 545 for DE
      * ───────────────────────────────────────────────────────────────
       15450-PROCESS-DE-STEP0545.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15450-PROCESS-DE-STEP0545-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15460-CHECK-US-STEP0546
      *  Generated processing step 546 for US
      * ───────────────────────────────────────────────────────────────
       15460-CHECK-US-STEP0546.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15460-CHECK-US-STEP0546-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15470-ENRICH-SG-STEP0547
      *  Generated processing step 547 for SG
      * ───────────────────────────────────────────────────────────────
       15470-ENRICH-SG-STEP0547.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15470-ENRICH-SG-STEP0547-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15480-ROUTE-HK-STEP0548
      *  Generated processing step 548 for HK
      * ───────────────────────────────────────────────────────────────
       15480-ROUTE-HK-STEP0548.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15480-ROUTE-HK-STEP0548-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15490-FORMAT-AU-STEP0549
      *  Generated processing step 549 for AU
      * ───────────────────────────────────────────────────────────────
       15490-FORMAT-AU-STEP0549.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15490-FORMAT-AU-STEP0549-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15500-AUDIT-FR-STEP0550
      *  Generated processing step 550 for FR
      * ───────────────────────────────────────────────────────────────
       15500-AUDIT-FR-STEP0550.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15500-AUDIT-FR-STEP0550-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15510-LOG-JP-STEP0551
      *  Generated processing step 551 for JP
      * ───────────────────────────────────────────────────────────────
       15510-LOG-JP-STEP0551.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15510-LOG-JP-STEP0551-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15520-VALIDATE-GB-STEP0552
      *  Generated processing step 552 for GB
      * ───────────────────────────────────────────────────────────────
       15520-VALIDATE-GB-STEP0552.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15520-VALIDATE-GB-STEP0552-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15530-PROCESS-DE-STEP0553
      *  Generated processing step 553 for DE
      * ───────────────────────────────────────────────────────────────
       15530-PROCESS-DE-STEP0553.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15530-PROCESS-DE-STEP0553-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15540-CHECK-US-STEP0554
      *  Generated processing step 554 for US
      * ───────────────────────────────────────────────────────────────
       15540-CHECK-US-STEP0554.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15540-CHECK-US-STEP0554-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15550-ENRICH-SG-STEP0555
      *  Generated processing step 555 for SG
      * ───────────────────────────────────────────────────────────────
       15550-ENRICH-SG-STEP0555.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15550-ENRICH-SG-STEP0555-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15560-ROUTE-HK-STEP0556
      *  Generated processing step 556 for HK
      * ───────────────────────────────────────────────────────────────
       15560-ROUTE-HK-STEP0556.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15560-ROUTE-HK-STEP0556-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15570-FORMAT-AU-STEP0557
      *  Generated processing step 557 for AU
      * ───────────────────────────────────────────────────────────────
       15570-FORMAT-AU-STEP0557.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15570-FORMAT-AU-STEP0557-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15580-AUDIT-FR-STEP0558
      *  Generated processing step 558 for FR
      * ───────────────────────────────────────────────────────────────
       15580-AUDIT-FR-STEP0558.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15580-AUDIT-FR-STEP0558-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15590-LOG-JP-STEP0559
      *  Generated processing step 559 for JP
      * ───────────────────────────────────────────────────────────────
       15590-LOG-JP-STEP0559.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15590-LOG-JP-STEP0559-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15600-VALIDATE-GB-STEP0560
      *  Generated processing step 560 for GB
      * ───────────────────────────────────────────────────────────────
       15600-VALIDATE-GB-STEP0560.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15600-VALIDATE-GB-STEP0560-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15610-PROCESS-DE-STEP0561
      *  Generated processing step 561 for DE
      * ───────────────────────────────────────────────────────────────
       15610-PROCESS-DE-STEP0561.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 11 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15610-PROCESS-DE-STEP0561-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15620-CHECK-US-STEP0562
      *  Generated processing step 562 for US
      * ───────────────────────────────────────────────────────────────
       15620-CHECK-US-STEP0562.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15620-CHECK-US-STEP0562-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15630-ENRICH-SG-STEP0563
      *  Generated processing step 563 for SG
      * ───────────────────────────────────────────────────────────────
       15630-ENRICH-SG-STEP0563.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'SG' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - ENRICH for SG
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15630-ENRICH-SG-STEP0563-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15640-ROUTE-HK-STEP0564
      *  Generated processing step 564 for HK
      * ───────────────────────────────────────────────────────────────
       15640-ROUTE-HK-STEP0564.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'HK' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - ROUTE for HK
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15640-ROUTE-HK-STEP0564-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15650-FORMAT-AU-STEP0565
      *  Generated processing step 565 for AU
      * ───────────────────────────────────────────────────────────────
       15650-FORMAT-AU-STEP0565.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'AU' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - FORMAT for AU
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15650-FORMAT-AU-STEP0565-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15660-AUDIT-FR-STEP0566
      *  Generated processing step 566 for FR
      * ───────────────────────────────────────────────────────────────
       15660-AUDIT-FR-STEP0566.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'FR' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.WAKEDTL
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - AUDIT for FR
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15660-AUDIT-FR-STEP0566-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15670-LOG-JP-STEP0567
      *  Generated processing step 567 for JP
      * ───────────────────────────────────────────────────────────────
       15670-LOG-JP-STEP0567.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'JP' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.REFERENCE_DATA
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - LOG for JP
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15670-LOG-JP-STEP0567-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15680-VALIDATE-GB-STEP0568
      *  Generated processing step 568 for GB
      * ───────────────────────────────────────────────────────────────
       15680-VALIDATE-GB-STEP0568.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'GB' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.MAP_REGISTRY
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - VALIDATE for GB
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15680-VALIDATE-GB-STEP0568-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15690-PROCESS-DE-STEP0569
      *  Generated processing step 569 for DE
      * ───────────────────────────────────────────────────────────────
       15690-PROCESS-DE-STEP0569.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'DE' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.PAYMENT_TYPES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - PROCESS for DE
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15690-PROCESS-DE-STEP0569-EXIT. EXIT.

      * ───────────────────────────────────────────────────────────────
      *  15700-CHECK-US-STEP0570
      *  Generated processing step 570 for US
      * ───────────────────────────────────────────────────────────────
       15700-CHECK-US-STEP0570.
           MOVE SPACES TO WS-ERROR-CODE
           MOVE 'US' TO WS-COUNTRY-CODE
           EXEC SQL
               SELECT COUNT(*) INTO :WS-ACTIVE-MAP-COUNT
               FROM SMISDBA.COUNTRY_RULES
               WHERE COUNTRY_CODE = :WS-COUNTRY-CODE
               AND ACTIVE_FLAG = 'Y'
           END-EXEC
      *   Extended step 0 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 1 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 2 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 3 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 4 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 5 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 6 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 7 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 8 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 9 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
      *   Extended step 10 - CHECK for US
           MOVE SPACES TO WS-ERROR-MSG
           CONTINUE.
       15700-CHECK-US-STEP0570-EXIT. EXIT.

