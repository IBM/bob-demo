//PMTCICS  JOB (ACME,PMT,PROD),'CICS REGION STARTUP',
//         CLASS=S,MSGCLASS=X
//*================================================================
//* PMTCICS - CICS REGION STARTUP JCL FOR GLOBAL PAYMENTS
//* CICS TRANSACTIONS DEFINED:
//*   PMTI - PMTINIT  - Payment Initiation (entry point)
//*   PMTC - PMTCANON - Canonical Processor (invoked 4 ways):
//*          1. EXEC CICS LINK   PROGRAM('PMTCANON') - para 1300
//*          2. EXEC CICS XCTL   PROGRAM('PMTCANON') - para 1300
//*          3. EXEC CICS START  TRANSID('PMTC')     - para 7300
//*          4. EXEC CICS START  TRANSID(WS-TRANS-ID)- para 2600
//*   PMTO - PMTOUT   - Output Handler
//*   PMTR - PMTROUTE - Routing Engine (also dynamic via WS-TRANS-ID)
//*================================================================
//DFHSTART EXEC PGM=DFHSIP,REGION=0M,
//            PARM='SI,APPLID=PMTCICS'
//STEPLIB  DD DSN=CICSTS.V6R1M0.CICS.SDFHLOAD,DISP=SHR
//         DD DSN=ACME.PMT.LOADLIB,DISP=SHR
//DFHRPL   DD DSN=ACME.PMT.LOADLIB,DISP=SHR
//DFHCSD   DD DSN=ACME.PMT.CICSCSD,DISP=SHR
//SYSPRINT DD SYSOUT=*
//SYSIN    DD *
  APPLID=PMTCICS
  GRPLIST=PMTGRP
  TRANISO=NONE
  IRCSTRT=YES
