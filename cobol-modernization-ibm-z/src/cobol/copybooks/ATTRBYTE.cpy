      *----------------------------------------------------------------*
      * COPYBOOK : ATTRBYTE.CPY                                       *
      * SYSTEM   : ACME GLOBAL PAYMENTS - MAINFRAME CICS/TS           *
      * PURPOSE  : CICS ATTRIBUTE BYTE DEFINITIONS FOR SCREEN         *
      *            HANDLING. LOCAL COPY OF DFHBMSCA CONSTANTS PLUS    *
      *            ACME-SPECIFIC EXTENDED ATTRIBUTES.                 *
      * AUTHOR   : ACME SMIS PAYMENTS TEAM                            *
      * DATE     : 2024-01-15                                         *
      * VERSION  : 1.4                                                *
      *----------------------------------------------------------------*
      *                                                                *
      * CICS ATTRIBUTE BYTE STRUCTURE (8 BITS):                       *
      *                                                                *
      *   BIT 7 (HIGH)  : ALWAYS 0 (RESERVED)                        *
      *   BIT 6         : 1 = MODIFIED DATA TAG (MDT) SET            *
      *   BIT 5         : BRIGHTNESS HIGH BIT                         *
      *   BIT 4         : BRIGHTNESS LOW BIT                          *
      *                   00 = NORMAL    01 = NORMAL                  *
      *                   10 = BRIGHT    11 = DARK (NON-DISPLAY)      *
      *   BIT 3         : PROTECTION: 1 = PROTECTED                   *
      *   BIT 2         : NUMERIC:    1 = NUMERIC ONLY                *
      *   BIT 1         : SKIP:       1 = SKIP (AUTO-TAB)             *
      *   BIT 0 (LOW)   : ALWAYS 0 (RESERVED)                        *
      *                                                                *
      * STANDARD ATTRIBUTE BYTE HEX VALUES:                           *
      *   UNPROT NORMAL    = X'60'   UNPROT BRIGHT    = X'C8'         *
      *   UNPROT DARK      = X'4C'   PROT   NORMAL    = X'F0'         *
      *   PROT   BRIGHT    = X'F8'   PROT   DARK      = X'FC'         *
      *   SKIP   NORMAL    = X'70'   SKIP   BRIGHT    = X'78'         *
      *   NUM    UNPROT    = X'50'   NUM    BRIGHT     = X'D8'         *
      *----------------------------------------------------------------*
      *                                                                *
      * COPY OF STANDARD DFHBMSCA DEFINITIONS, LOCALLY DECLARED.     *
      * THIS AVOIDS REQUIRING DFHBMSCA IN THE STEPLIB AT COMPILE TIME.*
      *                                                                *
       01  DFHBMSCA-COPY.
           05  DFHBMSCA-UNMOD      PIC X VALUE X'00'.
           05  DFHBMSCA-FSET       PIC X VALUE X'A1'.
           05  DFHBMSCA-UNPROT     PIC X VALUE X'60'.
           05  DFHBMSCA-UNPNORM    PIC X VALUE X'60'.
           05  DFHBMSCA-UNPBRIG    PIC X VALUE X'C8'.
           05  DFHBMSCA-UNPDARK    PIC X VALUE X'4C'.
           05  DFHBMSCA-UNPFSET    PIC X VALUE X'A1'.
           05  DFHBMSCA-UNPNUM     PIC X VALUE X'50'.
           05  DFHBMSCA-UNPNBRI    PIC X VALUE X'D8'.
           05  DFHBMSCA-ASKIP      PIC X VALUE X'70'.
           05  DFHBMSCA-ASKIPNORM  PIC X VALUE X'70'.
           05  DFHBMSCA-ASKIPBRIG  PIC X VALUE X'78'.
           05  DFHBMSCA-ASKIPDARK  PIC X VALUE X'7C'.
           05  DFHBMSCA-PROT       PIC X VALUE X'F0'.
           05  DFHBMSCA-PROTNORM   PIC X VALUE X'F0'.
           05  DFHBMSCA-PROTBRIG   PIC X VALUE X'F8'.
           05  DFHBMSCA-PROTDARK   PIC X VALUE X'FC'.
      *----------------------------------------------------------------*
      * WORKING STORAGE ATTRIBUTE BYTE DEFINITIONS                    *
      * 88-LEVEL CONDITION NAMES MAP TO STANDARD DFHBMSCA HEX VALUES  *
      *----------------------------------------------------------------*
       01  WS-ATTRBYTE-DEFS.
      *    ---- BASE ATTRIBUTE BYTE WORK AREA -------------------------*
           02  DFHBMASB              PIC X VALUE X'60'.
      *       -- INTENSITY / VISIBILITY --
               88  DFHNORM           VALUE X'60'.
               88  DFHBRIGHT         VALUE X'C8'.
               88  DFHDARK           VALUE X'4C'.
      *       -- PROTECTION STATUS --
               88  DFHPROT           VALUE X'F0'.
               88  DFHUNPROT         VALUE X'60'.
               88  DFHSKIP           VALUE X'70'.
      *       -- DATA TYPE --
               88  DFHNUM            VALUE X'50'.
               88  DFHALPHA          VALUE X'60'.
      *       -- MODIFIED DATA TAG --
               88  DFHFSET           VALUE X'A1'.
               88  DFHFRSET          VALUE X'00'.
      *       -- INITIAL CURSOR POSITION INDICATOR --
               88  DFHIC             VALUE X'C0'.
      *       -- BMS EXTENDED ATTRIBUTES --
               88  DFHBMPEM          VALUE X'01'.
               88  DFHBMEOF          VALUE X'80'.
      *----------------------------------------------------------------*
      *    ---- ACME CUSTOM PAYMENT SCREEN ATTRIBUTES ----------------*
      *    ACME-ATTR-MAND-FIELD  : MANDATORY INPUT - BRIGHT UNPROTECT *
      *    ACME-ATTR-OPT-FIELD   : OPTIONAL INPUT  - NORMAL UNPROTECT *
      *    ACME-ATTR-ERROR-FIELD : FIELD IN ERROR  - BRIGHT UNPROTECT *
      *    ACME-ATTR-DISPLAY-ONLY: OUTPUT DISPLAY  - DARK  PROTECTED  *
      *----------------------------------------------------------------*
           02  WS-ACME-ATTR          PIC X VALUE X'60'.
               88  ACME-ATTR-MAND-FIELD
                                     VALUE X'C8'.
               88  ACME-ATTR-OPT-FIELD
                                     VALUE X'60'.
               88  ACME-ATTR-ERROR-FIELD
                                     VALUE X'C8'.
               88  ACME-ATTR-DISPLAY-ONLY
                                     VALUE X'FC'.
      *----------------------------------------------------------------*
      *    ---- COMBINED PROTECTION + INTENSITY SHORTCUTS ------------*
      *    THESE MIRROR THE COMMON COMBINATIONS USED IN ACME BMS MAPS *
      *----------------------------------------------------------------*
           02  WS-ATTR-PROT-NORM     PIC X VALUE X'F0'.
           02  WS-ATTR-PROT-BRIG     PIC X VALUE X'F8'.
           02  WS-ATTR-PROT-DARK     PIC X VALUE X'FC'.
           02  WS-ATTR-UNPROT-NORM   PIC X VALUE X'60'.
           02  WS-ATTR-UNPROT-BRIG   PIC X VALUE X'C8'.
           02  WS-ATTR-UNPROT-DARK   PIC X VALUE X'4C'.
           02  WS-ATTR-UNPROT-NUM    PIC X VALUE X'50'.
           02  WS-ATTR-SKIP-NORM     PIC X VALUE X'70'.
           02  WS-ATTR-SKIP-BRIG     PIC X VALUE X'78'.
           02  WS-ATTR-SKIP-DARK     PIC X VALUE X'7C'.
      *----------------------------------------------------------------*
      *    ---- ATTRIBUTE BYTE WITH MDT PRESET -----------------------*
      *    USE THESE WHEN FIELD MUST ALWAYS BE RETURNED ON SEND MAP   *
      *----------------------------------------------------------------*
           02  WS-ATTR-UNPROT-MDT    PIC X VALUE X'A1'.
           02  WS-ATTR-UNPROT-BRIG-MDT
                                     PIC X VALUE X'E9'.
           02  WS-ATTR-NUM-MDT       PIC X VALUE X'91'.
      *----------------------------------------------------------------*
      *    ---- GENERAL ATTRIBUTE WORK AREA FOR DYNAMIC SETTING ------*
      *----------------------------------------------------------------*
       77  WS-ATTR-WORK              PIC X VALUE X'60'.
      *----------------------------------------------------------------*
      * SCREEN DIMENSION CONSTANTS                                     *
      * ACME PAYMENTS SCREENS ARE STANDARD 24 X 80 (MODEL 2 3270)     *
      *----------------------------------------------------------------*
       01  WS-SCREEN-DIMENSIONS.
           05  WS-SCREEN-ROWS        PIC 99 VALUE 24.
           05  WS-SCREEN-COLS        PIC 99 VALUE 80.
           05  WS-SCREEN-SIZE        PIC 9(5) VALUE 1920.
      *----------------------------------------------------------------*
      * CICS COLOUR EXTENDED ATTRIBUTE VALUES (3270 EXTENDED DS)      *
      * USED WITH EXEC CICS SEND MAP ... MAPONLY WHEN COLOUR REQUIRED  *
      *----------------------------------------------------------------*
       01  WS-COLOUR-ATTRS.
           05  WS-COLOUR-DEFAULT     PIC X VALUE X'00'.
           05  WS-COLOUR-BLUE        PIC X VALUE X'01'.
           05  WS-COLOUR-RED         PIC X VALUE X'02'.
           05  WS-COLOUR-PINK        PIC X VALUE X'03'.
           05  WS-COLOUR-GREEN       PIC X VALUE X'04'.
           05  WS-COLOUR-TURQUOISE   PIC X VALUE X'05'.
           05  WS-COLOUR-YELLOW      PIC X VALUE X'06'.
           05  WS-COLOUR-NEUTRAL     PIC X VALUE X'07'.
      *----------------------------------------------------------------*
      * CICS HIGHLIGHT EXTENDED ATTRIBUTE VALUES                       *
      *----------------------------------------------------------------*
       01  WS-HIGHLIGHT-ATTRS.
           05  WS-HI-DEFAULT         PIC X VALUE X'00'.
           05  WS-HI-BLINK           PIC X VALUE X'01'.
           05  WS-HI-REVERSE         PIC X VALUE X'02'.
           05  WS-HI-UNDERSCORE      PIC X VALUE X'04'.
           05  WS-HI-INTENSE         PIC X VALUE X'08'.
      *----------------------------------------------------------------*
      * END OF ATTRBYTE.CPY                                            *
      *----------------------------------------------------------------*
