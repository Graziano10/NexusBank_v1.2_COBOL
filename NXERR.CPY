      *================================================================
      * NXERR.CPY — NexusBank Standard Error Codes
      * Codici errore e messaggi standard dell'intero sistema.
      * Inclusa con: COPY NXERR.
      *
      * Convenzione return code:
      *    0        = successo
      *   -1..-9    = errori funzionali (dati, stato)
      *  -10..-19   = errori di sistema (DB2, CICS)
      *  -20..-29   = errori di validazione importi
      *  -30..-39   = errori su IBAN e valuta
      *  -40..-49   = errori su causali e descrizioni
      *  -50..-59   = errori normativi (AML, limiti, blocchi)
      *  -90..-99   = errori gravi (batch, DR, infrastruttura)
      *================================================================
       01 NX-ERROR-TABLE.
      * Successo
          05 ERR-OK                  PIC S9(04) COMP VALUE    0.

      * Errori funzionali
          05 ERR-GENERICO            PIC S9(04) COMP VALUE   -1.
          05 ERR-NOT-FOUND           PIC S9(04) COMP VALUE   -2.
          05 ERR-SALDO-INSUFF        PIC S9(04) COMP VALUE   -3.
          05 ERR-ACCT-BLOCCATO       PIC S9(04) COMP VALUE   -4.
          05 ERR-NON-AUTORIZZATO     PIC S9(04) COMP VALUE   -5.
          05 ERR-CUST-NON-ATTIVO     PIC S9(04) COMP VALUE   -6.
          05 ERR-CONTO-CHIUSO        PIC S9(04) COMP VALUE   -7.
          05 ERR-DUPLICATO           PIC S9(04) COMP VALUE   -8.

      * Errori di sistema
          05 ERR-DB2                 PIC S9(04) COMP VALUE  -10.
          05 ERR-DB2-DEADLOCK        PIC S9(04) COMP VALUE  -11.
          05 ERR-DB2-TIMEOUT         PIC S9(04) COMP VALUE  -12.
          05 ERR-CICS                PIC S9(04) COMP VALUE  -13.
          05 ERR-CICS-SYNCPOINT      PIC S9(04) COMP VALUE  -14.
          05 ERR-FILE-IO             PIC S9(04) COMP VALUE  -15.

      * Errori validazione importi
          05 ERR-IMPORTO-NEG         PIC S9(04) COMP VALUE  -20.
          05 ERR-IMPORTO-ZERO        PIC S9(04) COMP VALUE  -21.
          05 ERR-IMPORTO-MAX         PIC S9(04) COMP VALUE  -22.
          05 ERR-IMPORTO-ARROTON     PIC S9(04) COMP VALUE  -23.

      * Errori IBAN e valuta
          05 ERR-IBAN-INVALIDO       PIC S9(04) COMP VALUE  -30.
          05 ERR-IBAN-DUPLICATO      PIC S9(04) COMP VALUE  -31.
          05 ERR-VALUTA-INCOMPAT     PIC S9(04) COMP VALUE  -32.
          05 ERR-PAESE-NON-SEPA      PIC S9(04) COMP VALUE  -33.

      * Errori causali
          05 ERR-CAUSALE-MANCANTE    PIC S9(04) COMP VALUE  -40.
          05 ERR-CAUSALE-INVALIDA    PIC S9(04) COMP VALUE  -41.

      * Errori normativi e limiti
          05 ERR-AML-BLOCCATO        PIC S9(04) COMP VALUE  -50.
          05 ERR-LIMITE-GIORN        PIC S9(04) COMP VALUE  -51.
          05 ERR-LIMITE-RUOLO        PIC S9(04) COMP VALUE  -52.
          05 ERR-PIGNORAMENTO        PIC S9(04) COMP VALUE  -53.
          05 ERR-HOLD-ATTIVO         PIC S9(04) COMP VALUE  -54.

      * Errori gravi batch/infrastruttura
          05 ERR-BATCH-ABORT         PIC S9(04) COMP VALUE  -90.
          05 ERR-CHECKPOINT          PIC S9(04) COMP VALUE  -91.
          05 ERR-DR-FAILOVER         PIC S9(04) COMP VALUE  -92.

      * Area messaggi corrispondenti (parallel array)
       01 NX-ERROR-MESSAGES.
          05 ERRMSG-OK               PIC X(60)
             VALUE 'Operazione completata con successo.'.
          05 ERRMSG-GENERICO         PIC X(60)
             VALUE 'Errore generico. Contattare supporto tecnico.'.
          05 ERRMSG-NOT-FOUND        PIC X(60)
             VALUE 'Record non trovato. Verificare i dati inseriti.'.
          05 ERRMSG-SALDO-INSUFF     PIC X(60)
             VALUE 'Saldo disponibile insufficiente per operazione.'.
          05 ERRMSG-ACCT-BLOCCATO    PIC X(60)
             VALUE 'Conto bloccato. Operazione non consentita.'.
          05 ERRMSG-NON-AUTORIZZ     PIC X(60)
             VALUE 'Operazione non autorizzata per questo ruolo.'.
          05 ERRMSG-AML              PIC X(60)
             VALUE 'Cliente bloccato per procedura AML.'.
          05 ERRMSG-LIMITE-RUOLO     PIC X(60)
             VALUE 'Importo supera limite autorizzato per ruolo.'.
