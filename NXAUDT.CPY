      *================================================================
      * NXAUDT.CPY — NexusBank Audit Log Record
      * Struttura dati per inserimento in NEXUSBANK.AUDIT_LOG.
      * Inclusa con: COPY NXAUDT.
      * Usata da: NXAUDIT.cbl (subroutine audit) e programmi batch.
      *
      * AUDIT_LOG è immutabile — solo INSERT, mai UPDATE o DELETE.
      * Ogni operazione che modifica saldi o dati cliente
      * deve produrre almeno un record qui.
      *================================================================
       01 NX-AUDIT-RECORD.
          05 NX-AUD-AUDIT-ID        PIC S9(18)    COMP-3.
          05 NX-AUD-TIMESTAMP       PIC X(26).
          05 NX-AUD-OPERATORE-ID    PIC S9(8)     COMP-3.
          05 NX-AUD-OPERATORE-UID   PIC X(08).
          05 NX-AUD-TRANSID-CICS    PIC X(04).
          05 NX-AUD-TIPO-OPERAZ     PIC X(30).
          05 NX-AUD-TABELLA-TARGET  PIC X(30).
          05 NX-AUD-RECORD-ID       PIC S9(18)    COMP-3.
          05 NX-AUD-BEFORE-VALUE    PIC X(200).
          05 NX-AUD-AFTER-VALUE     PIC X(200).
          05 NX-AUD-RETURN-CODE     PIC S9(04)    COMP.
          05 NX-AUD-IP-ADDRESS      PIC X(45).
          05 NX-AUD-TERMINAL-ID     PIC X(08).
          05 NX-AUD-CANALE          PIC X(04).
          05 NX-AUD-ACCT-ID         PIC S9(12)    COMP-3.
          05 NX-AUD-IMPORTO         PIC S9(13)V99 COMP-3.
          05 NX-AUD-ESITO.
             10 NX-AUD-ESITO-CODE   PIC X(02).
                88 AUDIT-ESITO-OK        VALUE 'OK'.
                88 AUDIT-ESITO-KO        VALUE 'KO'.
                88 AUDIT-ESITO-WARN      VALUE 'WN'.
          05 NX-AUD-NOTE            PIC X(100).
          05 NX-AUD-FILLER          PIC X(10).
