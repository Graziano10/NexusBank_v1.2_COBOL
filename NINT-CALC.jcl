//NINTCALC JOB (NEXUSBANK,INT),'CALCOLO INTERESSI',CLASS=A,
//         MSGCLASS=X,MSGLEVEL=(1,1),NOTIFY=&SYSUID,
//         REGION=256M,TIME=600
//*================================================================
//* NINT-CALC.JCL — Calcolo interessi mensili
//* Schedulato: primo del mese alle 01:00 (dopo NEND-DAY)
//* Prerequisiti: NEND-DAY completato RC<=4
//*               Finestra batch aperta (CICS quiescente)
//* Output:  NEXUSBANK.REPORT.INT.&DATE. (report interessi)
//*          Aggiornamento ACCOUNTS.SALDO per ogni conto attivo
//*          INSERT TRANSACTIONS tipo=INT per ogni conto
//*================================================================
//JOBLIB   DD DISP=SHR,DSN=NEXUSBANK.LOADLIB
//*
//*----------------------------------------------------------------
//* Passo 1: Verifica prerequisiti (NEND-DAY completato)
//*----------------------------------------------------------------
//CHKPRE   EXEC PGM=IKJEFT01
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  IF TWSLIB.NEND-DAY.RC > 4 THEN
    ERROR 'NEND-DAY non completato correttamente'
  ENDIF
/*
//*
//*----------------------------------------------------------------
//* Passo 2: Calcolo interessi
//*----------------------------------------------------------------
//INTCALC  EXEC PGM=NINT-CALC,COND=(4,LT,CHKPRE)
//STEPLIB  DD DISP=SHR,DSN=NEXUSBANK.LOADLIB
//NIRPRT   DD DISP=(NEW,CATLG),
//         DSN=NEXUSBANK.REPORT.INT.&DATE.,
//         UNIT=SYSDA,
//         SPACE=(CYL,(5,2),RLSE),
//         DCB=(RECFM=FB,LRECL=132,BLKSIZE=13200)
//SYSOUT   DD SYSOUT=*
//SYSUDUMP DD SYSOUT=*
//SYSPRINT DD SYSOUT=*
//*
//*----------------------------------------------------------------
//* Passo 3: Notifica completamento a TWS
//*----------------------------------------------------------------
//NOTIFY   EXEC PGM=IKJEFT01,COND=(4,LT,INTCALC)
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  SEND MSG('NINT-CALC COMPLETATO RC=' || INTCALC.RC),
       USER(DBATEAM)
/*
//
