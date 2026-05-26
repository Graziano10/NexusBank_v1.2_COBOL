      *================================================================
      * NXACCT.CPY — NexusBank Account Record
      * Struttura dati conto corrente.
      * COMP-3 (packed decimal) obbligatorio per tutti i valori monetari.
      *================================================================
       01 NX-ACCOUNT-RECORD.
          05 NX-ACCT-ID            PIC 9(12)      COMP.
          05 NX-ACCT-IBAN          PIC X(27).
          05 NX-ACCT-CUST-ID       PIC 9(10)      COMP.
          05 NX-ACCT-TIPO.
             10 NX-ACCT-TIPO-CODE  PIC X(02).
                88 ACCT-CORRENTE        VALUE 'CC'.
                88 ACCT-RISPARMIO       VALUE 'RS'.
                88 ACCT-DEPOSITO        VALUE 'DP'.
                88 ACCT-INVESTIMENTO    VALUE 'IN'.
          05 NX-ACCT-FILIALE-ID    PIC 9(04)      COMP.
          05 NX-ACCT-SALDO         PIC S9(13)V99  COMP-3.
          05 NX-ACCT-SALDO-DISP    PIC S9(13)V99  COMP-3.
          05 NX-ACCT-SALDO-BLOCCATO PIC S9(13)V99 COMP-3.
          05 NX-ACCT-FIDO          PIC S9(13)V99  COMP-3.
          05 NX-ACCT-TASSO-AVERE   PIC S9(03)V9(5) COMP-3.
          05 NX-ACCT-TASSO-DARE    PIC S9(03)V9(5) COMP-3.
          05 NX-ACCT-STATO.
             10 NX-ACCT-STATO-CODE PIC X(02).
                88 ACCT-ATTIVO          VALUE 'AT'.
                88 ACCT-BLOCCATO        VALUE 'BL'.
                88 ACCT-SOSPESO         VALUE 'SO'.
                88 ACCT-CHIUSO          VALUE 'CH'.
                88 ACCT-PIGNORATO       VALUE 'PG'.
          05 NX-ACCT-DATA-APERTURA PIC X(10).
          05 NX-ACCT-DATA-CHIUSURA PIC X(10).
          05 NX-ACCT-DATA-ULT-MOV  PIC X(10).
          05 NX-ACCT-DATA-MOD      PIC X(26).
          05 NX-ACCT-VALUTA        PIC X(03).
             88 ACCT-VALUTA-EUR         VALUE 'EUR'.
             88 ACCT-VALUTA-USD         VALUE 'USD'.
             88 ACCT-VALUTA-GBP         VALUE 'GBP'.
          05 NX-ACCT-FILLER        PIC X(10).
