      *================================================================
      * NXTRAN.CPY — NexusBank Transaction Record
      * Ogni movimento bancario genera un record immutabile qui.
      * INSERT only — mai UPDATE o DELETE su questa tabella.
      *================================================================
       01 NX-TRANSACTION-RECORD.
          05 NX-TRAN-ID            PIC 9(18)      COMP.
          05 NX-TRAN-ACCT-ID       PIC 9(12)      COMP.
          05 NX-TRAN-TIPO.
             10 NX-TRAN-TIPO-CODE  PIC X(03).
                88 TRAN-DEPOSITO        VALUE 'DEP'.
                88 TRAN-PRELIEVO        VALUE 'WIT'.
                88 TRAN-BONIFICO-OUT    VALUE 'BON'.
                88 TRAN-BONIFICO-IN     VALUE 'BIN'.
                88 TRAN-INTERESSI       VALUE 'INT'.
                88 TRAN-COMMISSIONE     VALUE 'COM'.
                88 TRAN-STORNO          VALUE 'STO'.
                88 TRAN-BLOCCO          VALUE 'BLK'.
                88 TRAN-SBLOCCO         VALUE 'UBK'.
          05 NX-TRAN-IMPORTO       PIC S9(13)V99  COMP-3.
          05 NX-TRAN-SEGNO         PIC X(01).
             88 TRAN-DARE               VALUE 'D'.
             88 TRAN-AVERE              VALUE 'A'.
          05 NX-TRAN-SALDO-POST    PIC S9(13)V99  COMP-3.
          05 NX-TRAN-VALUTA        PIC X(03).
          05 NX-TRAN-CAUSALE       PIC X(06).
          05 NX-TRAN-DESCRIZ       PIC X(100).
          05 NX-TRAN-DATA-CONTAB   PIC X(10).
          05 NX-TRAN-DATA-VALUTA   PIC X(10).
          05 NX-TRAN-TIMESTAMP     PIC X(26).
          05 NX-TRAN-OPERATORE-ID  PIC 9(08)      COMP.
          05 NX-TRAN-CANALE        PIC X(04).
             88 TRAN-CANALE-3270        VALUE '3270'.
             88 TRAN-CANALE-ATM         VALUE 'CATM'.
             88 TRAN-CANALE-WEB         VALUE 'CWEB'.
             88 TRAN-CANALE-BATCH       VALUE 'CBTC'.
          05 NX-TRAN-ACCT-CONTROP   PIC 9(12)     COMP.
          05 NX-TRAN-IBAN-CONTROP   PIC X(27).
          05 NX-TRAN-RIF-ESTERNO    PIC X(35).
          05 NX-TRAN-STATO          PIC X(02).
             88 TRAN-COMPLETATA         VALUE 'OK'.
             88 TRAN-STORNATA           VALUE 'ST'.
             88 TRAN-SOSPESA            VALUE 'SP'.
          05 NX-TRAN-FILLER         PIC X(10).
