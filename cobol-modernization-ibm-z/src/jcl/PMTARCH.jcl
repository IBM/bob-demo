//PMTARCH  JOB (ACME,PMT,PROD),'NIGHTLY ARCHIVE',
//         CLASS=A,MSGCLASS=X,SCHENV=OVERNIGHT
//*================================================================
//* PMTARCH - NIGHTLY PAYMENT ARCHIVE JOB
//* Calls PMTARCH.cbl to archive AUDIT_LOG records > 90 days
//* Schedule: Daily 02:00 AM
//*================================================================
//ARCHSTEP EXEC PGM=PMTARCH,REGION=256M
//STEPLIB  DD DSN=ACME.PMT.LOADLIB,DISP=SHR
//         DD DSN=ACME.DB2.SDSNLOAD,DISP=SHR
//SYSOUT   DD SYSOUT=*
//ARCHOUT  DD DSN=ACME.PMT.ARCHIVE.G0000V00,
//            DISP=(NEW,CATLG,DELETE),
//            UNIT=TAPE,LABEL=(,SL)
