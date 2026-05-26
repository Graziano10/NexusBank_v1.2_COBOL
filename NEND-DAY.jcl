//NENDDAY  JOB (NEXUSBANK,EOD),'END OF DAY',CLASS=A,
//         MSGCLASS=X,MSGLEVEL=(1,1),NOTIFY=&SYSUID,
//         REGION=256M,TIME=1440
//*
//*================================================================
//* NEND-DAY.JCL — Job Control Language: chiusura giornata
//* Schedulato da IBM TWS ogni giorno alle 22:00
//* Dipendenze: NEXSONL1 (CICS region) deve essere inattivo
//* Notifica: DBA on-call in caso di RC > 4
//*================================================================
//*
//JOBLIB   DD DISP=SHR,DSN=NEXUSBANK.LOADLIB
//*
//*----------------------------------------------------------------
//* Passo 1: Verifica che CICS sia quiescente
//*----------------------------------------------------------------
//CHKCICS  EXEC PGM=IKJEFT01
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  STATUS CICS(NEXBANK1) NOQUIESCE
/*
//         IF (CHKCICS.RC > 0) THEN
//ABNDCICS EXEC PGM=IEFBR14
//SYSOUT   DD SYSOUT=*,DCB=(RECFM=FB,LRECL=80)
//*        JOB FALLISCE SE CICS NON E' QUIESCENTE
//         ENDIF
//*
//*----------------------------------------------------------------
//* Passo 2: Backup DB2 tablespace ACCTTS prima della modifica
//*----------------------------------------------------------------
//BACKUPDB EXEC PGM=DSNUTILB,PARM='NEXUSDB,NDBAK001'
//DSNUPROC DD DISP=SHR,DSN=NEXUSBANK.PROCLIB(DSNUPROC)
//SYSIN    DD *
  COPY TABLESPACE NEXUSDB.ACCTTS
       FULL YES
       SHRLEVEL REFERENCE
       COPYDDN(SYSUT1)
  COPY TABLESPACE NEXUSDB.TRANTS
       FULL YES
       SHRLEVEL REFERENCE
       COPYDDN(SYSUT2)
/*
//SYSUT1   DD DISP=(NEW,CATLG),
//         DSN=NEXUSBANK.BACKUP.ACCTTS.&DATE.,
//         UNIT=TAPE,VOL=SER=NXB001
//SYSUT2   DD DISP=(NEW,CATLG),
//         DSN=NEXUSBANK.BACKUP.TRANTS.&DATE.,
//         UNIT=TAPE,VOL=SER=NXB002
//SYSPRINT DD SYSOUT=*
//*
//*----------------------------------------------------------------
//* Passo 3: Esecuzione programma COBOL chiusura giornata
//*----------------------------------------------------------------
//ENDDAY   EXEC PGM=NEND-DAY,
//         PARM='DATE=&DATE.'
//STEPLIB  DD DISP=SHR,DSN=NEXUSBANK.LOADLIB
//*
//* Report giornaliero — output per direzione
//NDRPRT   DD DISP=(NEW,CATLG),
//         DSN=NEXUSBANK.REPORT.EOD.&DATE.,
//         UNIT=SYSDA,SPACE=(CYL,(10,5),RLSE),
//         DCB=(RECFM=FB,LRECL=132,BLKSIZE=13200)
//*
//* Checkpoint file — consente riavvio da punto di interruzione
//NDCHKPT  DD DISP=(NEW,CATLG),
//         DSN=NEXUSBANK.CHKPT.EOD.&DATE.,
//         UNIT=SYSDA,SPACE=(TRK,(5,5),RLSE),
//         DCB=(RECFM=FB,LRECL=80)
//*
//SYSOUT   DD SYSOUT=*
//SYSUDUMP DD SYSOUT=*
//DB2CONN  DD *
  SUBSYS=(DB2A,DSNELI)
/*
//*
//*----------------------------------------------------------------
//* Passo 4: Runstat su tabelle modificate (ottimizzatore DB2)
//* Aggiorna le statistiche per il prossimo giorno operativo.
//*----------------------------------------------------------------
//RUNSTATS EXEC PGM=DSNUTILB,PARM='NEXUSDB,NRST001',
//         COND=(8,LT,ENDDAY)
//SYSIN    DD *
  RUNSTATS TABLESPACE NEXUSDB.ACCTTS
           TABLE (NEXUSBANK.ACCOUNTS)
           INDEX ALL
  RUNSTATS TABLESPACE NEXUSDB.TRANTS
           TABLE (NEXUSBANK.TRANSACTIONS)
           INDEX ALL
/*
//SYSPRINT DD SYSOUT=*
//*
//*----------------------------------------------------------------
//* Passo 5: Notifica esito a DBA e schedulatore TWS
//*----------------------------------------------------------------
//NOTIFY   EXEC PGM=IKJEFT01,COND=(4,LT,ENDDAY)
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  SEND MSG('NEND-DAY COMPLETATO - RC='||ENDDAY.RC),
       USER(DBATEAM)
/*
//
