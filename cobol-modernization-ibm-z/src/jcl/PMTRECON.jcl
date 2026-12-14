//PMTRECON JOB (ACME,PMT,PROD),'DAILY RECONCILIATION',
//         CLASS=A,MSGCLASS=X
//*================================================================
//* PMTRECON - DAILY PAYMENT RECONCILIATION JOB
//* Calls PMTRECON.cbl to reconcile AUDIT_LOG vs MAP_REGISTRY
//* Schedule: Daily 07:00 AM
//*================================================================
//RECSTEP  EXEC PGM=PMTRECON,REGION=256M
//STEPLIB  DD DSN=ACME.PMT.LOADLIB,DISP=SHR
//         DD DSN=ACME.DB2.SDSNLOAD,DISP=SHR
//SYSOUT   DD SYSOUT=*
