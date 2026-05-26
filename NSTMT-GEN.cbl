      *================================================================
      * NSTMT-GEN.CBL — NexusBank Statement Generation
      * Schedulato: ogni primo del mese (ore 03:00, dopo NINT-CALC)
      * Funzione: genera estratti conto mensili per ogni cliente.
      *
      * Output:
      *   - File sequenziale NSTPRT (132 colonne, formato stampante)
      *   - Un estratto per conto, separati da form feed (X'0C')
      *   - Intestazione banca, dati cliente, movimenti del mese,
      *     riepilogo saldi, informativa tassi
      *
      * Struttura estratto conto:
      *   [INTESTAZIONE NEXUSBANK]
      *   [DATI CLIENTE E CONTO]
      *   [MOVIMENTI DEL MESE: data | descriz | dare | avere | saldo]
      *   [RIEPILOGO: saldo iniziale / totale dare / avere / saldo fin.]
      *   [NOTE LEGALI E INFORMATIVA TASSI]
      *   [FORM FEED per separare estratti]
      *
      * Il file viene poi inviato al sistema di stampa centralizzato
      * (IBM AFP) o al sistema di invio email clienti.
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NSTMT-GEN.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-05.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT STATEMENT-FILE
               ASSIGN       TO NSTPRT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE  IS SEQUENTIAL
               FILE STATUS  IS WS-STMT-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  STATEMENT-FILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 132 CHARACTERS.
       01  STMT-RECORD            PIC X(132).

       WORKING-STORAGE SECTION.

           EXEC SQL INCLUDE SQLCA END-EXEC.

      *----------------------------------------------------------------
      * Host variables — loop clienti e conti
      *----------------------------------------------------------------
       01 HV-CUST.
          05 HV-CUST-ID          PIC S9(10)    COMP-3.
          05 HV-CUST-NOME        PIC X(72).
          05 HV-CUST-CF          PIC X(16).
          05 HV-CUST-IND         PIC X(60).
          05 HV-CUST-CAP         PIC X(05).
          05 HV-CUST-COMUNE      PIC X(40).
          05 HV-CUST-PROV        PIC X(02).
          05 HV-CUST-EMAIL       PIC X(80).

       01 HV-ACCT.
          05 HV-ACCT-ID          PIC S9(12)    COMP-3.
          05 HV-ACCT-IBAN        PIC X(27).
          05 HV-ACCT-TIPO        PIC X(02).
          05 HV-ACCT-SALDO-INI   PIC S9(13)V99 COMP-3.
          05 HV-ACCT-SALDO-FIN   PIC S9(13)V99 COMP-3.
          05 HV-ACCT-TASSO-AV    PIC S9(6)V9(5) COMP-3.
          05 HV-ACCT-VALUTA      PIC X(03).

       01 HV-TRAN.
          05 HV-TRAN-ID          PIC S9(18)    COMP-3.
          05 HV-TRAN-DATA        PIC X(10).
          05 HV-TRAN-TIPO        PIC X(03).
          05 HV-TRAN-IMPORTO     PIC S9(13)V99 COMP-3.
          05 HV-TRAN-SEGNO       PIC X(01).
          05 HV-TRAN-SALDO-POST  PIC S9(13)V99 COMP-3.
          05 HV-TRAN-DESCRIZ     PIC X(60).
          05 HV-TRAN-CAUSALE     PIC X(06).

      * Cursor loop clienti con almeno un conto
           EXEC SQL
               DECLARE CUR-CUST-STMT CURSOR FOR
               SELECT DISTINCT
                      C.CUSTOMER_ID,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE),
                      C.CODICE_FISCALE,
                      COALESCE(C.IND_RESIDENZA, ' '),
                      COALESCE(C.CAP_RESIDENZA, '     '),
                      COALESCE(C.COMUNE_RESIDENZA, ' '),
                      COALESCE(C.PROV_RESIDENZA, '  '),
                      COALESCE(C.EMAIL, ' ')
               FROM   NEXUSBANK.CUSTOMERS C
               JOIN   NEXUSBANK.ACCOUNTS  A
                   ON C.CUSTOMER_ID = A.CUSTOMER_ID
               WHERE  A.STATO_CONTO  <> 'CH'
               AND    C.STATO_CLIENTE <> 'CH'
               ORDER BY C.CUSTOMER_ID ASC
               FOR READ ONLY
           END-EXEC.

      * Cursor movimenti del mese per un conto
           EXEC SQL
               DECLARE CUR-TRAN-STMT CURSOR FOR
               SELECT TRANSACTION_ID,
                      CHAR(DATA_CONTABILE, ISO),
                      TIPO_TRANSAZIONE,
                      IMPORTO,
                      SEGNO,
                      SALDO_POST_TRAN,
                      COALESCE(VARCHAR(DESCRIZIONE, 60), ' '),
                      CODICE_CAUSALE
               FROM   NEXUSBANK.TRANSACTIONS
               WHERE  ACCOUNT_ID    = :HV-ACCT-ID
               AND    DATA_CONTABILE >= :WS-PRIMO-MESE
               AND    DATA_CONTABILE <= :WS-ULTIMO-MESE
               ORDER BY DATA_CONTABILE ASC, TRANSACTION_ID ASC
               FOR READ ONLY
           END-EXEC.

      * Periodi elaborazione
       01 WS-PRIMO-MESE          PIC X(10).
       01 WS-ULTIMO-MESE         PIC X(10).
       01 WS-MESE-DESCRIZ        PIC X(20).
       01 WS-DATA-STAMPA         PIC X(10).

      * Totali per estratto conto singolo
       01 WS-TOT-DARE            PIC S9(13)V99 COMP-3.
       01 WS-TOT-AVERE           PIC S9(13)V99 COMP-3.
       01 WS-TOT-MOV             PIC 9(06)     COMP.

      * Counters generali
       01 WS-TOT-CLIENTI         PIC 9(07)     COMP VALUE ZEROS.
       01 WS-TOT-CONTI           PIC 9(07)     COMP VALUE ZEROS.
       01 WS-TOT-ERRORI          PIC 9(05)     COMP VALUE ZEROS.
       01 WS-RETURN-CODE         PIC S9(04)    COMP VALUE ZEROS.
       01 WS-STMT-STATUS         PIC X(02).

       01 WS-EOF-CUST            PIC X VALUE 'N'.
          88 EOF-CUST                 VALUE 'Y'.
       01 WS-EOF-TRAN            PIC X VALUE 'N'.
          88 EOF-TRAN                 VALUE 'Y'.

      * Display fields
       01 WS-IMP-DARE-DSP        PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-IMP-AVERE-DSP       PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-SALDO-DSP           PIC ZZZ.ZZZ.ZZZ,99-.

      * Righe di stampa
       01 WS-FORM-FEED           PIC X VALUE X'0C'.
       01 WS-LINE-BLANK          PIC X(132) VALUE SPACES.
       01 WS-LINE-SEPARATOR      PIC X(132) VALUE ALL '-'.

       01 WS-MOV-LINE.
          05 WS-ML-DATA          PIC X(10).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-ML-DESCRIZ       PIC X(48).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-ML-DARE          PIC ZZZ.ZZZ.ZZZ,99.
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-ML-AVERE         PIC ZZZ.ZZZ.ZZZ,99.
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-ML-SALDO         PIC ZZZ.ZZZ.ZZZ,99-.
          05 FILLER               PIC X(08) VALUE SPACES.

       PROCEDURE DIVISION.

       0000-MAIN.
           PERFORM 0100-INIZIALIZZA
           PERFORM 1000-APRI-FILES
           PERFORM 2000-LOOP-CLIENTI
           PERFORM 3000-CHIUDI-E-AUDIT
           MOVE WS-RETURN-CODE TO RETURN-CODE
           STOP RUN.

       0100-INIZIALIZZA.
           MOVE FUNCTION CURRENT-DATE (1:10) TO WS-DATA-STAMPA
      * Calcola primo e ultimo giorno del mese precedente
      * (semplificato: in produzione si usa una routine calendario)
           MOVE WS-DATA-STAMPA (1:7) TO WS-PRIMO-MESE (1:7)
           MOVE '-01'                 TO WS-PRIMO-MESE (8:3)
           MOVE WS-DATA-STAMPA (1:7) TO WS-ULTIMO-MESE (1:7)
           MOVE '-28'                 TO WS-ULTIMO-MESE (8:3)
           DISPLAY "NSTMT-GEN: Periodo " WS-PRIMO-MESE
                   " - " WS-ULTIMO-MESE.

       1000-APRI-FILES.
           OPEN OUTPUT STATEMENT-FILE
           IF WS-STMT-STATUS NOT = '00'
               DISPLAY "Errore apertura STATEMENT-FILE: " WS-STMT-STATUS
               MOVE 12 TO WS-RETURN-CODE
               STOP RUN
           END-IF.

      *================================================================
      * 2000-LOOP-CLIENTI — genera un estratto per ogni cliente
      *================================================================
       2000-LOOP-CLIENTI.
           EXEC SQL OPEN CUR-CUST-STMT END-EXEC
           IF SQLCODE NOT = 0
               DISPLAY "Errore OPEN CUR-CUST-STMT SQLCODE=" SQLCODE
               MOVE 12 TO WS-RETURN-CODE
               GO TO 2000-EXIT
           END-IF

           PERFORM UNTIL EOF-CUST
               EXEC SQL
                   FETCH CUR-CUST-STMT
                   INTO  :HV-CUST-ID,
                         :HV-CUST-NOME,
                         :HV-CUST-CF,
                         :HV-CUST-IND,
                         :HV-CUST-CAP,
                         :HV-CUST-COMUNE,
                         :HV-CUST-PROV,
                         :HV-CUST-EMAIL
               END-EXEC

               EVALUATE SQLCODE
                   WHEN 0
                       ADD 1 TO WS-TOT-CLIENTI
                       PERFORM 2100-GENERA-ESTRATTI-CLIENTE
                   WHEN +100
                       SET EOF-CUST TO TRUE
                   WHEN OTHER
                       ADD 1 TO WS-TOT-ERRORI
                       DISPLAY "Errore FETCH CUST SQLCODE=" SQLCODE
               END-EVALUATE
           END-PERFORM

           EXEC SQL CLOSE CUR-CUST-STMT END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 2100-GENERA-ESTRATTI-CLIENTE
      * Per ogni cliente, loop su tutti i suoi conti
      *================================================================
       2100-GENERA-ESTRATTI-CLIENTE.
           EXEC SQL
               DECLARE CUR-ACCT-STMT CURSOR FOR
               SELECT ACCOUNT_ID,
                      IBAN,
                      TIPO_CONTO,
                      SALDO,
                      TASSO_AVERE,
                      VALUTA
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  CUSTOMER_ID  = :HV-CUST-ID
               AND    STATO_CONTO <> 'CH'
               ORDER BY ACCOUNT_ID ASC
               FOR READ ONLY
           END-EXEC

           EXEC SQL OPEN CUR-ACCT-STMT END-EXEC

           PERFORM UNTIL 1 = 0
               EXEC SQL
                   FETCH CUR-ACCT-STMT
                   INTO  :HV-ACCT-ID,
                         :HV-ACCT-IBAN,
                         :HV-ACCT-TIPO,
                         :HV-ACCT-SALDO-FIN,
                         :HV-ACCT-TASSO-AV,
                         :HV-ACCT-VALUTA
               END-EXEC

               IF SQLCODE = +100
                   EXIT PERFORM
               END-IF

               IF SQLCODE NOT = 0
                   ADD 1 TO WS-TOT-ERRORI
                   EXIT PERFORM
               END-IF

               ADD 1 TO WS-TOT-CONTI
               PERFORM 2200-GENERA-SINGOLO-ESTRATTO
           END-PERFORM

           EXEC SQL CLOSE CUR-ACCT-STMT END-EXEC.

      *================================================================
      * 2200-GENERA-SINGOLO-ESTRATTO — un estratto per un conto
      *================================================================
       2200-GENERA-SINGOLO-ESTRATTO.
           MOVE ZEROS         TO WS-TOT-DARE
                                 WS-TOT-AVERE
                                 WS-TOT-MOV
           MOVE 'N'           TO WS-EOF-TRAN

      * Leggi saldo al primo del mese (primo movimento del mese - importo)
      * Semplificato: usiamo saldo attuale come saldo finale
           MOVE HV-ACCT-SALDO-FIN TO HV-ACCT-SALDO-INI

      * Intestazione estratto
           WRITE STMT-RECORD FROM WS-LINE-BLANK
           WRITE STMT-RECORD FROM WS-LINE-BLANK

      * Logo e intestazione banca
           MOVE SPACES TO STMT-RECORD
           MOVE '  NEXUSBANK S.p.A. — Via Roma 1, 70100 Bari (BA)'
               TO STMT-RECORD (1:60)
           WRITE STMT-RECORD FROM STMT-RECORD
           MOVE '  Tel: 080.000.0000 | www.nexusbank.it | ABI 03111'
               TO STMT-RECORD (1:60)
           WRITE STMT-RECORD FROM STMT-RECORD

           WRITE STMT-RECORD FROM WS-LINE-SEPARATOR

      * Dati cliente
           MOVE SPACES TO STMT-RECORD
           STRING '  Cliente: ' HV-CUST-NOME
               DELIMITED SIZE INTO STMT-RECORD
           WRITE STMT-RECORD FROM STMT-RECORD

           MOVE SPACES TO STMT-RECORD
           STRING '  ' HV-CUST-IND ' - ' HV-CUST-CAP ' '
                  HV-CUST-COMUNE ' (' HV-CUST-PROV ')'
               DELIMITED SIZE INTO STMT-RECORD
           WRITE STMT-RECORD FROM STMT-RECORD

           MOVE SPACES TO STMT-RECORD
           STRING '  Cod.Fisc./P.IVA: ' HV-CUST-CF
               DELIMITED SIZE INTO STMT-RECORD
           WRITE STMT-RECORD FROM STMT-RECORD

           WRITE STMT-RECORD FROM WS-LINE-BLANK

      * Dati conto
           MOVE SPACES TO STMT-RECORD
           STRING '  IBAN: ' HV-ACCT-IBAN
                  '    Tipo: ' HV-ACCT-TIPO
                  '    Valuta: ' HV-ACCT-VALUTA
               DELIMITED SIZE INTO STMT-RECORD
           WRITE STMT-RECORD FROM STMT-RECORD

           MOVE SPACES TO STMT-RECORD
           MOVE WS-PRIMO-MESE TO STMT-RECORD (21:10)
           MOVE ' AL ' TO STMT-RECORD (32:4)
           MOVE WS-ULTIMO-MESE TO STMT-RECORD (36:10)
           MOVE '  ESTRATTO CONTO DAL ' TO STMT-RECORD (1:21)
           WRITE STMT-RECORD FROM STMT-RECORD

           WRITE STMT-RECORD FROM WS-LINE-SEPARATOR

      * Header colonne movimenti
           MOVE SPACES TO STMT-RECORD
           MOVE '  DATA      ' TO STMT-RECORD (1:12)
           MOVE 'DESCRIZIONE                                     '
               TO STMT-RECORD (13:50)
           MOVE '     ADDEBITI' TO STMT-RECORD (63:13)
           MOVE '     ACCREDITI' TO STMT-RECORD (76:14)
           MOVE '        SALDO' TO STMT-RECORD (90:13)
           WRITE STMT-RECORD FROM STMT-RECORD
           WRITE STMT-RECORD FROM WS-LINE-SEPARATOR

      * Saldo iniziale
           MOVE HV-ACCT-SALDO-INI TO WS-SALDO-DSP
           MOVE SPACES TO STMT-RECORD
           MOVE '  Saldo al ' TO STMT-RECORD (1:11)
           MOVE WS-PRIMO-MESE TO STMT-RECORD (12:10)
           MOVE WS-SALDO-DSP TO STMT-RECORD (90:14)
           WRITE STMT-RECORD FROM STMT-RECORD
           WRITE STMT-RECORD FROM WS-LINE-BLANK

      * Movimenti del mese
           EXEC SQL OPEN CUR-TRAN-STMT END-EXEC

           PERFORM UNTIL EOF-TRAN
               EXEC SQL
                   FETCH CUR-TRAN-STMT
                   INTO  :HV-TRAN-ID,
                         :HV-TRAN-DATA,
                         :HV-TRAN-TIPO,
                         :HV-TRAN-IMPORTO,
                         :HV-TRAN-SEGNO,
                         :HV-TRAN-SALDO-POST,
                         :HV-TRAN-DESCRIZ,
                         :HV-TRAN-CAUSALE
               END-EXEC

               EVALUATE SQLCODE
                   WHEN 0
                       ADD 1 TO WS-TOT-MOV
                       PERFORM 2300-SCRIVI-RIGA-MOVIMENTO
                   WHEN +100
                       SET EOF-TRAN TO TRUE
                   WHEN OTHER
                       ADD 1 TO WS-TOT-ERRORI
                       SET EOF-TRAN TO TRUE
               END-EVALUATE
           END-PERFORM

           EXEC SQL CLOSE CUR-TRAN-STMT END-EXEC

           IF WS-TOT-MOV = 0
               MOVE SPACES TO STMT-RECORD
               MOVE '  Nessun movimento nel periodo.' TO STMT-RECORD
               WRITE STMT-RECORD FROM STMT-RECORD
           END-IF

      * Riepilogo saldi
           WRITE STMT-RECORD FROM WS-LINE-SEPARATOR
           MOVE WS-TOT-DARE    TO WS-IMP-DARE-DSP
           MOVE WS-TOT-AVERE   TO WS-IMP-AVERE-DSP
           MOVE HV-ACCT-SALDO-FIN TO WS-SALDO-DSP

           MOVE SPACES TO STMT-RECORD
           MOVE '  TOTALI PERIODO:' TO STMT-RECORD (1:18)
           MOVE WS-IMP-DARE-DSP  TO STMT-RECORD (63:13)
           MOVE WS-IMP-AVERE-DSP TO STMT-RECORD (76:14)
           MOVE WS-SALDO-DSP     TO STMT-RECORD (90:14)
           WRITE STMT-RECORD FROM STMT-RECORD

           WRITE STMT-RECORD FROM WS-LINE-SEPARATOR
           WRITE STMT-RECORD FROM WS-LINE-BLANK

      * Note legali e tassi
           MOVE SPACES TO STMT-RECORD
           MOVE '  Tasso creditore annuo lordo applicato: '
               TO STMT-RECORD (1:42)
           MOVE HV-ACCT-TASSO-AV TO WS-SALDO-DSP
           MOVE WS-SALDO-DSP TO STMT-RECORD (43:14)
           MOVE '%' TO STMT-RECORD (57:1)
           WRITE STMT-RECORD FROM STMT-RECORD

           MOVE SPACES TO STMT-RECORD
           MOVE '  Ritenuta fiscale interessi: 26% (D.Lgs 239/96)'
               TO STMT-RECORD
           WRITE STMT-RECORD FROM STMT-RECORD

           MOVE SPACES TO STMT-RECORD
           MOVE '  Reclami: ufficio.reclami@nexusbank.it | ABF: www.arbitrobancariofinanziario.it'
               TO STMT-RECORD
           WRITE STMT-RECORD FROM STMT-RECORD

      * Form feed per separare estratti (codice ASCII 0C hex)
           WRITE STMT-RECORD FROM WS-FORM-FEED.

      *================================================================
      * 2300-SCRIVI-RIGA-MOVIMENTO
      *================================================================
       2300-SCRIVI-RIGA-MOVIMENTO.
           MOVE HV-TRAN-DATA    TO WS-ML-DATA
           MOVE HV-TRAN-DESCRIZ TO WS-ML-DESCRIZ

           IF HV-TRAN-SEGNO = 'D'
               MOVE HV-TRAN-IMPORTO TO WS-IMP-DARE-DSP
               MOVE WS-IMP-DARE-DSP TO WS-ML-DARE
               MOVE SPACES          TO WS-ML-AVERE
               ADD HV-TRAN-IMPORTO  TO WS-TOT-DARE
           ELSE
               MOVE SPACES             TO WS-ML-DARE
               MOVE HV-TRAN-IMPORTO    TO WS-IMP-AVERE-DSP
               MOVE WS-IMP-AVERE-DSP   TO WS-ML-AVERE
               ADD HV-TRAN-IMPORTO     TO WS-TOT-AVERE
           END-IF

           MOVE HV-TRAN-SALDO-POST TO WS-SALDO-DSP
           MOVE WS-SALDO-DSP       TO WS-ML-SALDO

           WRITE STMT-RECORD FROM WS-MOV-LINE.

      *================================================================
      * 3000-CHIUDI-E-AUDIT
      *================================================================
       3000-CHIUDI-E-AUDIT.
           CLOSE STATEMENT-FILE
           DISPLAY "=== NSTMT-GEN COMPLETATO ==="
           DISPLAY "Clienti: " WS-TOT-CLIENTI
           DISPLAY "Conti  : " WS-TOT-CONTI
           DISPLAY "Errori : " WS-TOT-ERRORI

           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID, OPERATORE_USERID, TRANSID_CICS,
                    TIPO_OPERAZIONE, RETURN_CODE)
               VALUES
                   (0, 'BATCH   ', 'STMG',
                    'GENERAZIONE ESTRATTI CONTO', :WS-RETURN-CODE)
           END-EXEC
           EXEC SQL COMMIT END-EXEC.
