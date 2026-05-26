//NSTMTGEN JOB (NEXUSBANK,STMT),'ESTRATTI CONTO',CLASS=A,
//         MSGCLASS=X,MSGLEVEL=(1,1),NOTIFY=&SYSUID,
//         REGION=512M,TIME=1440
//*================================================================
//* NSTMT-GEN.JCL — Generazione estratti conto mensili
//* Schedulato: primo del mese alle 03:00 (dopo NINT-CALC)
//* Prerequisiti: NINT-CALC completato RC<=4
//* Output:
//*   NEXUSBANK.STMT.&DATE. — file estratti 132 col per AFP
//*   Inviato al sistema di stampa AFP (passo AFPPRINT)
//*   e al sistema email clienti (passo EMAILSND, opzionale)
//*
//* REGION 512M: necessaria per grandi volumi clienti.
//* TIME=1440: massimo 24h (elaborazione completa mese di punta).
//*================================================================
//JOBLIB   DD DISP=SHR,DSN=NEXUSBANK.LOADLIB
//*
//*----------------------------------------------------------------
//* Passo 1: Verifica prerequisiti NINT-CALC
//*----------------------------------------------------------------
//CHKINT   EXEC PGM=IKJEFT01
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  IF TWSLIB.NINT-CALC.RC > 4 THEN
    ERROR 'NINT-CALC non completato. Estratti non generabili.'
  ENDIF
/*
//*
//*----------------------------------------------------------------
//* Passo 2: Generazione estratti conto su file sequenziale
//*----------------------------------------------------------------
//STMTGEN  EXEC PGM=NSTMT-GEN,COND=(4,LT,CHKINT)
//STEPLIB  DD DISP=SHR,DSN=NEXUSBANK.LOADLIB
//NSTPRT   DD DISP=(NEW,CATLG),
//         DSN=NEXUSBANK.STMT.&DATE.,
//         UNIT=SYSDA,
//         SPACE=(CYL,(200,100),RLSE),
//         DCB=(RECFM=FB,LRECL=132,BLKSIZE=13200)
//SYSOUT   DD SYSOUT=*
//SYSUDUMP DD SYSOUT=*
//SYSPRINT DD SYSOUT=*
//*
//*----------------------------------------------------------------
//* Passo 3: Stampa AFP (Advanced Function Presentation)
//* Converte il file sequenziale in formato AFP per stampa laser.
//* PRMODE=SOSI gestisce il formato mixed-pitch EBCDIC.
//*----------------------------------------------------------------
//AFPPRINT EXEC PGM=ACIF,
//         PARM='PRMODE=SOSI,FORMDEF=F1A10111,PAGEDEF=P1A06462',
//         COND=(8,LT,STMTGEN)
//SYSUT1   DD DISP=SHR,DSN=NEXUSBANK.STMT.&DATE.
//SYSUT2   DD SYSOUT=(A,AFP01),
//         DCB=(RECFM=VBM,LRECL=32756)
//SYSPRINT DD SYSOUT=*
//*
//*----------------------------------------------------------------
//* Passo 4: Backup del file estratti su nastro
//*----------------------------------------------------------------
//BACKUP   EXEC PGM=IEBGENER,COND=(8,LT,STMTGEN)
//SYSUT1   DD DISP=SHR,DSN=NEXUSBANK.STMT.&DATE.
//SYSUT2   DD DISP=(NEW,CATLG),
//         DSN=NEXUSBANK.STMT.ARCHIVE.&DATE.,
//         UNIT=TAPE,VOL=SER=NST001,
//         LABEL=(1,SL),
//         DCB=(RECFM=FB,LRECL=132,BLKSIZE=13200)
//SYSIN    DD DUMMY
//SYSPRINT DD SYSOUT=*
//*
//*----------------------------------------------------------------
//* Passo 5: Notifica completamento
//*----------------------------------------------------------------
//NOTIFY   EXEC PGM=IKJEFT01,COND=(4,LT,STMTGEN)
//SYSTSPRT DD SYSOUT=*
//SYSTSIN  DD *
  SEND MSG('NSTMT-GEN COMPLETATO - ESTRATTI PRONTI PER AFP'),
       USER(OPSTEAM)
  SEND MSG('NSTMT-GEN COMPLETATO - ESTRATTI PRONTI PER AFP'),
       USER(DBATEAM)
/*
//
