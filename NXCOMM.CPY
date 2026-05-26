      *================================================================
      * NXCOMM.CPY — NexusBank Standard COMMAREA
      * Struttura dati passata tra tutti i programmi CICS via LINK/XCTL.
      * Dimensione fissa: consente versioning senza recompilazione.
      *================================================================
       01 NX-COMMAREA.
          05 CA-HEADER.
             10 CA-VERSION          PIC X(04) VALUE '0001'.
             10 CA-TRANSID          PIC X(04).
             10 CA-TIMESTAMP        PIC X(26).
             10 CA-CANALE           PIC X(04).
          05 CA-OPERATORE.
             10 CA-OPR-ID           PIC 9(08)  COMP.
             10 CA-OPR-USERID       PIC X(08).
             10 CA-OPR-FILIALE      PIC 9(04)  COMP.
             10 CA-OPR-RUOLO        PIC X(04).
                88 OPR-CASSIERE         VALUE 'CASS'.
                88 OPR-RESPONSABILE     VALUE 'RESP'.
                88 OPR-DIRETTORE        VALUE 'DIR '.
                88 OPR-ADMIN            VALUE 'ADMN'.
          05 CA-STATO-SESSIONE.
             10 CA-STATO            PIC X(02).
                88 CA-PRIMA-CHIAMATA    VALUE '00'.
                88 CA-ATTESA-INPUT      VALUE '01'.
                88 CA-CONFERMA-RICH     VALUE '02'.
                88 CA-OPERAZ-COMPLETA   VALUE '99'.
             10 CA-FUNZIONE          PIC X(04).
          05 CA-DATI-OPERAZIONE.
             10 CA-CUST-ID          PIC 9(10)  COMP.
             10 CA-ACCT-ID          PIC 9(12)  COMP.
             10 CA-IBAN             PIC X(27).
             10 CA-IMPORTO          PIC S9(13)V99 COMP-3.
             10 CA-CAUSALE          PIC X(06).
             10 CA-DESCRIZIONE      PIC X(100).
             10 CA-ACCT-CONTROP     PIC 9(12)  COMP.
             10 CA-IBAN-CONTROP     PIC X(27).
          05 CA-RISPOSTA.
             10 CA-RETURN-CODE      PIC S9(04) COMP.
                88 CA-OK                VALUE 0.
                88 CA-ERRORE            VALUE -1.
                88 CA-NOT-FOUND         VALUE -2.
                88 CA-SALDO-INS         VALUE -3.
                88 CA-ACCT-BLOCCATO     VALUE -4.
                88 CA-NON-AUTORIZZATO   VALUE -5.
             10 CA-MESSAGGIO         PIC X(79).
             10 CA-TRAN-ID-GENERATO  PIC 9(18)  COMP.
          05 CA-PAGINAZIONE.
             10 CA-PAGINA-CORR       PIC 9(04)  COMP.
             10 CA-TOT-PAGINE        PIC 9(04)  COMP.
             10 CA-RIGHE-PER-PAG     PIC 9(02)  COMP VALUE 15.
          05 CA-FILLER               PIC X(50).

      *================================================================
      * NXERR.CPY — Codici errore standard NexusBank
      * Inclusa separatamente per uso in batch (senza COMMAREA).
      *================================================================
       01 NX-ERROR-CODES.
          05 ERR-OK                  PIC S9(04) COMP VALUE    0.
          05 ERR-GENERICO            PIC S9(04) COMP VALUE   -1.
          05 ERR-NOT-FOUND           PIC S9(04) COMP VALUE   -2.
          05 ERR-SALDO-INSUFF        PIC S9(04) COMP VALUE   -3.
          05 ERR-ACCT-BLOCCATO       PIC S9(04) COMP VALUE   -4.
          05 ERR-NON-AUTORIZZATO     PIC S9(04) COMP VALUE   -5.
          05 ERR-DB2                 PIC S9(04) COMP VALUE  -10.
          05 ERR-CICS                PIC S9(04) COMP VALUE  -11.
          05 ERR-IMPORTO-NEG         PIC S9(04) COMP VALUE  -20.
          05 ERR-IMPORTO-ZERO        PIC S9(04) COMP VALUE  -21.
          05 ERR-IMPORTO-MAX         PIC S9(04) COMP VALUE  -22.
          05 ERR-IBAN-INVALIDO       PIC S9(04) COMP VALUE  -30.
          05 ERR-VALUTA-INCOMPAT     PIC S9(04) COMP VALUE  -31.
          05 ERR-CAUSALE-MANCANTE    PIC S9(04) COMP VALUE  -40.
          05 ERR-AML-BLOCCATO        PIC S9(04) COMP VALUE  -50.
          05 ERR-LIMITE-GIORN        PIC S9(04) COMP VALUE  -51.
