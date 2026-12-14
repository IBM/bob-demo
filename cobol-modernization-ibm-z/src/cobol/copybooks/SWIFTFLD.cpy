      *----------------------------------------------------------------*
      * SWIFTFLD.CPY - SWIFT MT103 Field Definitions                  *
      * ACME Global Payments - Inbound Message Parsing                *
      * IBM Enterprise COBOL for z/OS 6.4                             *
      * Used by: PMTPARSE, NET750, PMTVALUK, PMTVALEU, PMTVALUS       *
      *----------------------------------------------------------------*
       01 WS-SWIFT-MT103-FIELDS.
      *----------------------------------------------------------------*
      * Field 20 - Transaction Reference Number (Mandatory)           *
      *----------------------------------------------------------------*
           05 WS-FLD20-TXN-REF              PIC X(16).
      *----------------------------------------------------------------*
      * Field 23B - Bank Operation Code (Mandatory)                   *
      *----------------------------------------------------------------*
           05 WS-FLD23B-BANK-OP-CODE        PIC X(4).
               88 SWIFT-OP-CRED             VALUE 'CRED'.
               88 SWIFT-OP-CRTS             VALUE 'CRTS'.
               88 SWIFT-OP-SPAY             VALUE 'SPAY'.
               88 SWIFT-OP-SSTD             VALUE 'SSTD'.
               88 SWIFT-OP-SPRI             VALUE 'SPRI'.
      *----------------------------------------------------------------*
      * Field 32A - Value Date / Currency / Amount (Mandatory)        *
      *----------------------------------------------------------------*
           05 WS-FLD32A-VALUE-DATE-CCY-AMT.
               10 WS-FLD32A-VALUE-DATE      PIC X(6).
               10 WS-FLD32A-CURRENCY        PIC X(3).
               10 WS-FLD32A-AMOUNT          PIC 9(13)V99 COMP-3.
      *----------------------------------------------------------------*
      * Field 33B - Currency / Instructed Amount (Optional)           *
      *----------------------------------------------------------------*
           05 WS-FLD33B-CCY-INST-AMT.
               10 WS-FLD33B-CURRENCY        PIC X(3).
               10 WS-FLD33B-AMOUNT          PIC 9(13)V99 COMP-3.
      *----------------------------------------------------------------*
      * Field 50K/50F - Ordering Customer                             *
      *----------------------------------------------------------------*
           05 WS-FLD50-ORDERING-CUSTOMER.
               10 WS-FLD50-ACCOUNT          PIC X(35).
               10 WS-FLD50-NAME             PIC X(35).
               10 WS-FLD50-ADDR-LINE-1      PIC X(35).
               10 WS-FLD50-ADDR-LINE-2      PIC X(35).
               10 WS-FLD50-ADDR-LINE-3      PIC X(35).
               10 WS-FLD50-ADDR-LINE-4      PIC X(35).
               10 WS-FLD50-OPTION-FLAG      PIC X(1).
                   88 SWIFT-50K             VALUE 'K'.
                   88 SWIFT-50F             VALUE 'F'.
      *----------------------------------------------------------------*
      * Field 52A/52D - Ordering Institution                          *
      *----------------------------------------------------------------*
           05 WS-FLD52-ORDERING-INST.
               10 WS-FLD52-BIC             PIC X(11).
               10 WS-FLD52-NAME            PIC X(35).
               10 WS-FLD52-ADDR-LINE-1     PIC X(35).
               10 WS-FLD52-ADDR-LINE-2     PIC X(35).
               10 WS-FLD52-OPTION-FLAG     PIC X(1).
                   88 SWIFT-52A            VALUE 'A'.
                   88 SWIFT-52D            VALUE 'D'.
      *----------------------------------------------------------------*
      * Field 53A/53B - Sender's Correspondent                        *
      *----------------------------------------------------------------*
           05 WS-FLD53-SENDER-CORRESP.
               10 WS-FLD53-BIC             PIC X(11).
               10 WS-FLD53-ACCOUNT         PIC X(35).
               10 WS-FLD53-NAME            PIC X(35).
               10 WS-FLD53-OPTION-FLAG     PIC X(1).
                   88 SWIFT-53A            VALUE 'A'.
                   88 SWIFT-53B            VALUE 'B'.
      *----------------------------------------------------------------*
      * Field 54A - Receiver's Correspondent                          *
      *----------------------------------------------------------------*
           05 WS-FLD54A-RECV-CORRESP.
               10 WS-FLD54A-BIC            PIC X(11).
               10 WS-FLD54A-ACCOUNT        PIC X(35).
      *----------------------------------------------------------------*
      * Field 56A/56C/56D - Intermediary Institution                  *
      *----------------------------------------------------------------*
           05 WS-FLD56-INTERMEDIARY.
               10 WS-FLD56-BIC             PIC X(11).
               10 WS-FLD56-ACCOUNT         PIC X(35).
               10 WS-FLD56-NAME            PIC X(35).
               10 WS-FLD56-ADDR-LINE-1     PIC X(35).
               10 WS-FLD56-OPTION-FLAG     PIC X(1).
                   88 SWIFT-56A            VALUE 'A'.
                   88 SWIFT-56C            VALUE 'C'.
                   88 SWIFT-56D            VALUE 'D'.
      *----------------------------------------------------------------*
      * Field 57A/57C/57D - Account With Institution                  *
      *----------------------------------------------------------------*
           05 WS-FLD57-ACCT-WITH-INST.
               10 WS-FLD57-BIC             PIC X(11).
               10 WS-FLD57-ACCOUNT         PIC X(35).
               10 WS-FLD57-NAME            PIC X(35).
               10 WS-FLD57-ADDR-LINE-1     PIC X(35).
               10 WS-FLD57-OPTION-FLAG     PIC X(1).
                   88 SWIFT-57A            VALUE 'A'.
                   88 SWIFT-57C            VALUE 'C'.
                   88 SWIFT-57D            VALUE 'D'.
      *----------------------------------------------------------------*
      * Field 59/59F - Beneficiary Customer (Mandatory)               *
      *----------------------------------------------------------------*
           05 WS-FLD59-BENEFICIARY.
               10 WS-FLD59-ACCOUNT         PIC X(35).
               10 WS-FLD59-NAME            PIC X(35).
               10 WS-FLD59-ADDR-LINE-1     PIC X(35).
               10 WS-FLD59-ADDR-LINE-2     PIC X(35).
               10 WS-FLD59-ADDR-LINE-3     PIC X(35).
               10 WS-FLD59-OPTION-FLAG     PIC X(1).
                   88 SWIFT-59             VALUE ' '.
                   88 SWIFT-59F            VALUE 'F'.
      *----------------------------------------------------------------*
      * Field 70 - Remittance Information (Optional)                  *
      *----------------------------------------------------------------*
           05 WS-FLD70-REMITTANCE.
               10 WS-FLD70-LINE-1          PIC X(35).
               10 WS-FLD70-LINE-2          PIC X(35).
               10 WS-FLD70-LINE-3          PIC X(35).
               10 WS-FLD70-LINE-4          PIC X(35).
      *----------------------------------------------------------------*
      * Field 71A - Details of Charges (Mandatory)                    *
      *----------------------------------------------------------------*
           05 WS-FLD71A-CHARGE-DETAILS     PIC X(3).
               88 CHARGES-BEN              VALUE 'BEN'.
               88 CHARGES-OUR              VALUE 'OUR'.
               88 CHARGES-SHA              VALUE 'SHA'.
      *----------------------------------------------------------------*
      * Field 72 - Sender to Receiver Information (Optional)          *
      *----------------------------------------------------------------*
           05 WS-FLD72-SENDER-RECV-INFO.
               10 WS-FLD72-LINE-1          PIC X(35).
               10 WS-FLD72-LINE-2          PIC X(35).
               10 WS-FLD72-LINE-3          PIC X(35).
               10 WS-FLD72-LINE-4          PIC X(35).
               10 WS-FLD72-LINE-5          PIC X(35).
               10 WS-FLD72-LINE-6          PIC X(35).
      *----------------------------------------------------------------*
      * Field 77B - Regulatory Reporting (Optional)                   *
      *----------------------------------------------------------------*
           05 WS-FLD77B-REG-REPORTING.
               10 WS-FLD77B-LINE-1         PIC X(35).
               10 WS-FLD77B-LINE-2         PIC X(35).
               10 WS-FLD77B-LINE-3         PIC X(35).
      *----------------------------------------------------------------*
      * WS-SWIFT-VALIDATION-FLAGS                                     *
      * Mandatory field presence indicators for MT103 validation      *
      *----------------------------------------------------------------*
       01 WS-SWIFT-VALIDATION-FLAGS.
           05 WS-SWIFT-VAL-FLD20           PIC X(1).
               88 SWIFT-FLD20-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD20-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD23B          PIC X(1).
               88 SWIFT-FLD23B-PRESENT     VALUE 'Y'.
               88 SWIFT-FLD23B-ABSENT      VALUE 'N'.
           05 WS-SWIFT-VAL-FLD32A          PIC X(1).
               88 SWIFT-FLD32A-PRESENT     VALUE 'Y'.
               88 SWIFT-FLD32A-ABSENT      VALUE 'N'.
           05 WS-SWIFT-VAL-FLD33B          PIC X(1).
               88 SWIFT-FLD33B-PRESENT     VALUE 'Y'.
               88 SWIFT-FLD33B-ABSENT      VALUE 'N'.
           05 WS-SWIFT-VAL-FLD50           PIC X(1).
               88 SWIFT-FLD50-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD50-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD52           PIC X(1).
               88 SWIFT-FLD52-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD52-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD53           PIC X(1).
               88 SWIFT-FLD53-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD53-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD54A          PIC X(1).
               88 SWIFT-FLD54A-PRESENT     VALUE 'Y'.
               88 SWIFT-FLD54A-ABSENT      VALUE 'N'.
           05 WS-SWIFT-VAL-FLD56           PIC X(1).
               88 SWIFT-FLD56-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD56-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD57           PIC X(1).
               88 SWIFT-FLD57-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD57-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD59           PIC X(1).
               88 SWIFT-FLD59-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD59-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD70           PIC X(1).
               88 SWIFT-FLD70-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD70-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD71A          PIC X(1).
               88 SWIFT-FLD71A-PRESENT     VALUE 'Y'.
               88 SWIFT-FLD71A-ABSENT      VALUE 'N'.
           05 WS-SWIFT-VAL-FLD72           PIC X(1).
               88 SWIFT-FLD72-PRESENT      VALUE 'Y'.
               88 SWIFT-FLD72-ABSENT       VALUE 'N'.
           05 WS-SWIFT-VAL-FLD77B          PIC X(1).
               88 SWIFT-FLD77B-PRESENT     VALUE 'Y'.
               88 SWIFT-FLD77B-ABSENT      VALUE 'N'.
           05 WS-SWIFT-VAL-OVERALL         PIC X(1).
               88 SWIFT-MSG-VALID          VALUE 'Y'.
               88 SWIFT-MSG-INVALID        VALUE 'N'.
           05 WS-SWIFT-VAL-ERROR-CODE      PIC X(8).
           05 WS-SWIFT-VAL-ERROR-TEXT      PIC X(80).
      *----------------------------------------------------------------*
      * WS-SWIFT-PARSE-WORK                                           *
      * Working storage for MT103 message parsing                     *
      *----------------------------------------------------------------*
       01 WS-SWIFT-PARSE-WORK.
           05 WS-SWIFT-PARSE-POS           PIC S9(4) COMP.
           05 WS-SWIFT-PARSE-LEN           PIC S9(4) COMP.
           05 WS-SWIFT-MSG-BUFFER          PIC X(2048).
           05 WS-SWIFT-FIELD-TAG           PIC X(6).
           05 WS-SWIFT-FIELD-OPTION        PIC X(1).
           05 WS-SWIFT-FIELD-VALUE         PIC X(256).
           05 WS-SWIFT-FIELD-VALUE-LEN     PIC S9(4) COMP.
           05 WS-SWIFT-BLOCK1-BUFFER       PIC X(64).
           05 WS-SWIFT-BLOCK2-BUFFER       PIC X(64).
           05 WS-SWIFT-BLOCK3-BUFFER       PIC X(128).
           05 WS-SWIFT-BLOCK4-BUFFER       PIC X(2048).
           05 WS-SWIFT-PARSE-PHASE         PIC X(8).
               88 SWIFT-PHASE-BLOCK1       VALUE 'BLOCK1  '.
               88 SWIFT-PHASE-BLOCK2       VALUE 'BLOCK2  '.
               88 SWIFT-PHASE-BLOCK3       VALUE 'BLOCK3  '.
               88 SWIFT-PHASE-BLOCK4       VALUE 'BLOCK4  '.
               88 SWIFT-PHASE-COMPLETE     VALUE 'COMPLETE'.
           05 WS-SWIFT-PARSE-RC            PIC S9(4) COMP.
               88 SWIFT-PARSE-OK           VALUE 0.
               88 SWIFT-PARSE-WARN         VALUE 4.
               88 SWIFT-PARSE-ERROR        VALUE 8.
               88 SWIFT-PARSE-FATAL        VALUE 12.
