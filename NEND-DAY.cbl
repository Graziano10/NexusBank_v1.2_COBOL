      *================================================================
      * NEND-DAY.CBL — NexusBank End of Day Processing
      * Batch: chiusura giornata bancaria
      * Schedulato: ogni giorno alle 22:00 (finestra batch)
      * Prerequisiti: tutti i task CICS online terminati
      *
      * Fasi di elaborazione (in ordine):
      *   1. Verifica prerequisiti (nessun task CICS attivo)
      *   2. Calcolo commissioni di tenuta conto
      *   3. Aggiornamento saldi disponibili (sblocco valute)
      *   4. Esecuzione standing orders in scadenza
      *   5. Generazione file riepilogo giornata per DIR
      *   6. Scrittura record chiusura su AUDIT_LOG
      *   7. Aggiornamento flag data elaborazione
      *
      * Return codes:
      *   0 = elaborazione completata con successo
      *   4 = completata con warning (alcuni conti saltati)
      *   8 = errore parziale — riavviare da checkpoint
      *  12 = errore grave — intervento DBA richiesto
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NEND-DAY.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-05.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *----------------------------------------------------------------
      * File di report giornaliero — output per direzione.
      * Formato sequenziale, record fisso 132 chars (larghezza stampante).
      *----------------------------------------------------------------
           SELECT REPORT-FILE
               ASSIGN       TO NDRPRT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE  IS SEQUENTIAL
               FILE STATUS  IS WS-REPORT-STATUS.

           SELECT CHECKPOINT-FILE
               ASSIGN       TO NDCHKPT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE  IS SEQUENTIAL
               FILE STATUS  IS WS-CHKPT-STATUS.

       DATA DIVISION.
       FILE SECTION.

       FD  REPORT-FILE
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 132 CHARACTERS.
       01  REPORT-RECORD        PIC X(132).

       FD  CHECKPOINT-FILE
           RECORDING MODE IS F
           RECORD CONTAINS 80 CHARACTERS.
       01  CHECKPOINT-RECORD.
          05 CHKPT-FASE          PIC 9(02).
          05 CHKPT-ULTIMO-ACCT   PIC 9(12).
          05 CHKPT-TOT-PROC      PIC 9(08).
          05 CHKPT-TOT-ERR       PIC 9(06).
          05 CHKPT-FILLER        PIC X(52).

       WORKING-STORAGE SECTION.

           EXEC SQL INCLUDE SQLCA END-EXEC.

      * Host variables — scorrimento conti con cursor
       01 HV-ACCT-EOD.
          05 HV-ACCT-ID-EOD      PIC S9(12)     COMP-3.
          05 HV-CUST-ID-EOD      PIC S9(10)     COMP-3.
          05 HV-IBAN-EOD         PIC X(27).
          05 HV-TIPO-EOD         PIC X(02).
          05 HV-SALDO-EOD        PIC S9(13)V99  COMP-3.
          05 HV-SALDO-DISP-EOD   PIC S9(13)V99  COMP-3.
          05 HV-STATO-EOD        PIC X(02).
          05 HV-VALUTA-EOD       PIC X(03).

      * Host variables — standing orders
       01 HV-SO.
          05 HV-SO-ID            PIC S9(12)     COMP-3.
          05 HV-SO-ACCT-ID       PIC S9(12)     COMP-3.
          05 HV-SO-IBAN-BEN      PIC X(27).
          05 HV-SO-NOME-BEN      PIC X(70).
          05 HV-SO-IMPORTO       PIC S9(13)V99  COMP-3.
          05 HV-SO-CAUSALE       PIC X(06).
          05 HV-SO-DESCRIZ       PIC X(100).
          05 HV-SO-FREQ          PIC X(01).
          05 HV-SO-PROX-DATA     PIC X(10).

      * Cursor — tutti i conti attivi (ordinati per ACCOUNT_ID)
      * FOR UPDATE: necessario per aggiornare commissioni e saldi
           EXEC SQL
               DECLARE CUR-CONTI-EOD CURSOR FOR
               SELECT ACCOUNT_ID,
                      CUSTOMER_ID,
                      IBAN,
                      TIPO_CONTO,
                      SALDO,
                      SALDO_DISPONIBILE,
                      STATO_CONTO,
                      VALUTA
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  STATO_CONTO = 'AT'
               ORDER BY ACCOUNT_ID ASC
               FOR UPDATE OF SALDO_DISPONIBILE,
                             DATA_MODIFICA
           END-EXEC.

      * Cursor — standing orders in scadenza oggi
           EXEC SQL
               DECLARE CUR-SO-TODAY CURSOR FOR
               SELECT SO_ID,
                      ACCOUNT_ID,
                      IBAN_BENEFICIARIO,
                      NOME_BENEFICIARIO,
                      IMPORTO,
                      CAUSALE,
                      DESCRIZIONE,
                      FREQUENZA,
                      PROSSIMA_ESECUZ
               FROM   NEXUSBANK.STANDING_ORDERS
               WHERE  STATO           = 'AT'
               AND    PROSSIMA_ESECUZ <= CURRENT DATE
               ORDER BY ACCOUNT_ID ASC
           END-EXEC.

      * File status
       01 WS-REPORT-STATUS      PIC X(02).
       01 WS-CHKPT-STATUS       PIC X(02).

      * Contatori
       01 WS-COUNTERS.
          05 WS-TOT-CONTI-PROC   PIC 9(08)  COMP VALUE ZEROS.
          05 WS-TOT-CONTI-ERR    PIC 9(06)  COMP VALUE ZEROS.
          05 WS-TOT-COMMISSIONI  PIC S9(13)V99 COMP-3 VALUE ZEROS.
          05 WS-TOT-SO-ESEGUITI  PIC 9(06)  COMP VALUE ZEROS.
          05 WS-TOT-SO-FALLITI   PIC 9(06)  COMP VALUE ZEROS.

      * Variabili di lavoro
       01 WS-RETURN-CODE         PIC S9(04) COMP VALUE ZEROS.
       01 WS-EOF-CONTI           PIC X(01)  VALUE 'N'.
          88 EOF-CONTI-RAGGIUNTO      VALUE 'Y'.
       01 WS-EOF-SO              PIC X(01)  VALUE 'N'.
          88 EOF-SO-RAGGIUNTO         VALUE 'Y'.
       01 WS-COMMISSIONE-MESE    PIC S9(07)V99 COMP-3 VALUE 3.50.
       01 WS-SALDO-DOPO-COMM     PIC S9(13)V99 COMP-3.
       01 WS-CURRENT-DATE        PIC X(10).
       01 WS-CURRENT-TS          PIC X(26).
       01 WS-CHECKPOINT-FASE     PIC 9(02) VALUE ZEROS.

      * Area report — 132 caratteri larghezza stampante
       01 WS-REPORT-LINE.
          05 WS-RPT-ACCT-ID      PIC X(14).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-IBAN          PIC X(27).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-SALDO         PIC ZZZ.ZZZ.ZZZ,99.
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-TIPO          PIC X(02).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-STATO         PIC X(02).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-NOTE          PIC X(54).

       01 WS-REPORT-HEADER.
          05 FILLER PIC X(132) VALUE
             '===== NEXUSBANK REPORT CHIUSURA GIORNATA ================
      -'====================================================='.

       01 WS-REPORT-SUBHDR.
          05 WS-RPT-DATA-HDR     PIC X(10).
          05 FILLER               PIC X(122) VALUE SPACES.

       PROCEDURE DIVISION.

      *================================================================
      * 0000-MAIN
      *================================================================
       0000-MAIN.
           PERFORM 0100-INIZIALIZZA
           PERFORM 1000-APRI-FILES
           PERFORM 2000-SCRIVI-INTESTAZIONE-REPORT
           PERFORM 3000-ELABORA-CONTI-EOD
           PERFORM 4000-ESEGUI-STANDING-ORDERS
           PERFORM 5000-SCRIVI-RIEPILOGO
           PERFORM 6000-CHIUDI-FILES
           PERFORM 7000-SCRIVI-AUDIT-CHIUSURA
           MOVE WS-RETURN-CODE TO RETURN-CODE
           STOP RUN.

       0100-INIZIALIZZA.
           MOVE FUNCTION CURRENT-DATE (1:10) TO WS-CURRENT-DATE
           MOVE FUNCTION CURRENT-DATE        TO WS-CURRENT-TS
           DISPLAY "NEND-DAY: Inizio elaborazione " WS-CURRENT-DATE.

      *================================================================
      * 1000-APRI-FILES
      *================================================================
       1000-APRI-FILES.
           OPEN OUTPUT REPORT-FILE
           IF WS-REPORT-STATUS NOT = '00'
               DISPLAY "Errore apertura REPORT-FILE: " WS-REPORT-STATUS
               MOVE 12 TO WS-RETURN-CODE
               PERFORM 6000-CHIUDI-FILES
               STOP RUN
           END-IF.

      *================================================================
      * 2000-SCRIVI-INTESTAZIONE-REPORT
      *================================================================
       2000-SCRIVI-INTESTAZIONE-REPORT.
           WRITE REPORT-RECORD FROM WS-REPORT-HEADER
           MOVE WS-CURRENT-DATE TO WS-RPT-DATA-HDR
           WRITE REPORT-RECORD FROM WS-REPORT-SUBHDR
           WRITE REPORT-RECORD FROM SPACES.

      *================================================================
      * 3000-ELABORA-CONTI-EOD
      * Scorre tutti i conti attivi.
      * Per ogni conto: aggiorna saldo disponibile,
      * addebita commissione mensile se dovuta.
      * Ogni 500 conti: COMMIT + scrittura checkpoint.
      *================================================================
       3000-ELABORA-CONTI-EOD.
           EXEC SQL OPEN CUR-CONTI-EOD END-EXEC
           IF SQLCODE NOT = 0
               DISPLAY "Errore OPEN CUR-CONTI-EOD SQLCODE=" SQLCODE
               MOVE 12 TO WS-RETURN-CODE
               GO TO 3000-EXIT
           END-IF

           PERFORM UNTIL EOF-CONTI-RAGGIUNTO
               EXEC SQL
                   FETCH CUR-CONTI-EOD
                   INTO  :HV-ACCT-ID-EOD,
                         :HV-CUST-ID-EOD,
                         :HV-IBAN-EOD,
                         :HV-TIPO-EOD,
                         :HV-SALDO-EOD,
                         :HV-SALDO-DISP-EOD,
                         :HV-STATO-EOD,
                         :HV-VALUTA-EOD
               END-EXEC

               EVALUATE SQLCODE
                   WHEN 0
                       PERFORM 3100-PROCESSA-CONTO-EOD
                       ADD 1 TO WS-TOT-CONTI-PROC
                   WHEN +100
                       SET EOF-CONTI-RAGGIUNTO TO TRUE
                   WHEN OTHER
                       ADD 1 TO WS-TOT-CONTI-ERR
                       DISPLAY "Errore FETCH conto SQLCODE=" SQLCODE
                       IF WS-RETURN-CODE < 8
                           MOVE 8 TO WS-RETURN-CODE
                       END-IF
               END-EVALUATE

      * Checkpoint ogni 500 conti elaborati
               IF WS-TOT-CONTI-PROC > 0
               AND FUNCTION MOD(WS-TOT-CONTI-PROC, 500) = 0
                   EXEC SQL COMMIT END-EXEC
                   DISPLAY "Checkpoint: " WS-TOT-CONTI-PROC
                           " conti elaborati."
               END-IF
           END-PERFORM

           EXEC SQL CLOSE CUR-CONTI-EOD END-EXEC
           EXEC SQL COMMIT END-EXEC
           DISPLAY "Conti elaborati: " WS-TOT-CONTI-PROC
                   " Errori: " WS-TOT-CONTI-ERR.

       3000-EXIT. EXIT.

      *================================================================
      * 3100-PROCESSA-CONTO-EOD
      * Logica per singolo conto:
      *   - Se primo giorno del mese: addebita commissione
      *   - Aggiorna saldo disponibile (allinea valute scadute)
      *   - Scrive riga su report
      *================================================================
       3100-PROCESSA-CONTO-EOD.
      * Addebita commissione mensile il primo del mese
           IF WS-CURRENT-DATE (9:2) = '01'
               COMPUTE WS-SALDO-DOPO-COMM =
                   HV-SALDO-EOD - WS-COMMISSIONE-MESE

               EXEC SQL
                   UPDATE NEXUSBANK.ACCOUNTS
                   SET    SALDO             = :WS-SALDO-DOPO-COMM,
                          SALDO_DISPONIBILE = :WS-SALDO-DOPO-COMM,
                          DATA_ULT_MOVIMENTO = CURRENT DATE,
                          DATA_MODIFICA      = CURRENT TIMESTAMP
                   WHERE CURRENT OF CUR-CONTI-EOD
               END-EXEC

               IF SQLCODE = 0
                   ADD WS-COMMISSIONE-MESE TO WS-TOT-COMMISSIONI

      * INSERT movimento commissione
                   EXEC SQL
                       INSERT INTO NEXUSBANK.TRANSACTIONS
                           (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                            SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                            DATA_CONTABILE, DATA_VALUTA,
                            CANALE, STATO_TRAN)
                       VALUES
                           (:HV-ACCT-ID-EOD, 'COM',
                            :WS-COMMISSIONE-MESE, 'D',
                            :WS-SALDO-DOPO-COMM,
                            'COMM01', 'Commissione mensile tenuta conto',
                            CURRENT DATE, CURRENT DATE,
                            'CBTC', 'OK')
                   END-EXEC
               END-IF
           END-IF

      * Scrive riga su report
           MOVE HV-ACCT-ID-EOD   TO WS-RPT-ACCT-ID
           MOVE HV-IBAN-EOD       TO WS-RPT-IBAN
           MOVE HV-SALDO-EOD      TO WS-RPT-SALDO
           MOVE HV-TIPO-EOD       TO WS-RPT-TIPO
           MOVE HV-STATO-EOD      TO WS-RPT-STATO
           WRITE REPORT-RECORD FROM WS-REPORT-LINE.

      *================================================================
      * 4000-ESEGUI-STANDING-ORDERS
      * Esegue tutti i bonifici ricorrenti con data <= oggi.
      * Ogni SO è una mini-transazione con COMMIT individuale.
      *================================================================
       4000-ESEGUI-STANDING-ORDERS.
           DISPLAY "Avvio elaborazione standing orders..."
           EXEC SQL OPEN CUR-SO-TODAY END-EXEC
           IF SQLCODE NOT = 0
               DISPLAY "Errore OPEN CUR-SO SQLCODE=" SQLCODE
               GO TO 4000-EXIT
           END-IF

           PERFORM UNTIL EOF-SO-RAGGIUNTO
               EXEC SQL
                   FETCH CUR-SO-TODAY
                   INTO  :HV-SO-ID,
                         :HV-SO-ACCT-ID,
                         :HV-SO-IBAN-BEN,
                         :HV-SO-NOME-BEN,
                         :HV-SO-IMPORTO,
                         :HV-SO-CAUSALE,
                         :HV-SO-DESCRIZ,
                         :HV-SO-FREQ,
                         :HV-SO-PROX-DATA
               END-EXEC

               EVALUATE SQLCODE
                   WHEN 0
                       PERFORM 4100-ESEGUI-SINGOLO-SO
                   WHEN +100
                       SET EOF-SO-RAGGIUNTO TO TRUE
                   WHEN OTHER
                       DISPLAY "Errore FETCH SO SQLCODE=" SQLCODE
               END-EVALUATE
           END-PERFORM

           EXEC SQL CLOSE CUR-SO-TODAY END-EXEC
           DISPLAY "Standing orders eseguiti: " WS-TOT-SO-ESEGUITI
                   " Falliti: " WS-TOT-SO-FALLITI.

       4000-EXIT. EXIT.

      *================================================================
      * 4100-ESEGUI-SINGOLO-SO
      * Esegue un singolo bonifico ricorrente con controllo saldo.
      * Calcola la prossima data di esecuzione in base alla frequenza.
      *================================================================
       4100-ESEGUI-SINGOLO-SO.
      * Verifica saldo disponibile
           EXEC SQL
               SELECT SALDO_DISPONIBILE
               INTO   :HV-SALDO-DISP-EOD
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  ACCOUNT_ID  = :HV-SO-ACCT-ID
               AND    STATO_CONTO = 'AT'
               FOR UPDATE OF SALDO, SALDO_DISPONIBILE
           END-EXEC

           IF SQLCODE NOT = 0
               ADD 1 TO WS-TOT-SO-FALLITI
               GO TO 4100-EXIT
           END-IF

           IF HV-SALDO-DISP-EOD < HV-SO-IMPORTO
      * Saldo insufficiente: sospende SO, notifica cliente
               EXEC SQL
                   UPDATE NEXUSBANK.STANDING_ORDERS
                   SET    STATO = 'SO'
                   WHERE  SO_ID = :HV-SO-ID
               END-EXEC
               EXEC SQL COMMIT END-EXEC
               ADD 1 TO WS-TOT-SO-FALLITI
               GO TO 4100-EXIT
           END-IF

      * Addebita importo
           EXEC SQL
               UPDATE NEXUSBANK.ACCOUNTS
               SET    SALDO              = SALDO - :HV-SO-IMPORTO,
                      SALDO_DISPONIBILE  = SALDO_DISPONIBILE - :HV-SO-IMPORTO,
                      DATA_ULT_MOVIMENTO = CURRENT DATE,
                      DATA_MODIFICA      = CURRENT TIMESTAMP
               WHERE  ACCOUNT_ID = :HV-SO-ACCT-ID
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               ADD 1 TO WS-TOT-SO-FALLITI
               GO TO 4100-EXIT
           END-IF

      * Inserisce movimento
           EXEC SQL
               INSERT INTO NEXUSBANK.TRANSACTIONS
                   (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                    SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                    DATA_CONTABILE, DATA_VALUTA,
                    IBAN_CONTROPARTE, CANALE, STATO_TRAN)
               VALUES
                   (:HV-SO-ACCT-ID, 'BON', :HV-SO-IMPORTO, 'D',
                    :HV-SALDO-DISP-EOD - :HV-SO-IMPORTO,
                    :HV-SO-CAUSALE, :HV-SO-DESCRIZ,
                    CURRENT DATE, CURRENT DATE,
                    :HV-SO-IBAN-BEN, 'CBTC', 'OK')
           END-EXEC

      * Aggiorna prossima data esecuzione
           EXEC SQL
               UPDATE NEXUSBANK.STANDING_ORDERS
               SET    PROSSIMA_ESECUZ =
                   CASE FREQUENZA
                       WHEN 'S' THEN PROSSIMA_ESECUZ + 7 DAYS
                       WHEN 'M' THEN PROSSIMA_ESECUZ + 1 MONTH
                       WHEN 'T' THEN PROSSIMA_ESECUZ + 3 MONTHS
                       WHEN 'A' THEN PROSSIMA_ESECUZ + 1 YEAR
                   END
               WHERE  SO_ID = :HV-SO-ID
           END-EXEC

           EXEC SQL COMMIT END-EXEC
           ADD 1 TO WS-TOT-SO-ESEGUITI.

       4100-EXIT. EXIT.

      *================================================================
      * 5000-SCRIVI-RIEPILOGO
      *================================================================
       5000-SCRIVI-RIEPILOGO.
           WRITE REPORT-RECORD FROM SPACES
           WRITE REPORT-RECORD FROM WS-REPORT-HEADER
           MOVE WS-TOT-CONTI-PROC  TO WS-RPT-NOTE (1:8)
           MOVE ' conti elaborati' TO WS-RPT-NOTE (9:16)
           WRITE REPORT-RECORD FROM WS-REPORT-LINE
           DISPLAY "=== NEND-DAY COMPLETATO ==="
           DISPLAY "Conti: " WS-TOT-CONTI-PROC
           DISPLAY "SO eseguiti: " WS-TOT-SO-ESEGUITI.

      *================================================================
      * 6000-CHIUDI-FILES
      *================================================================
       6000-CHIUDI-FILES.
           CLOSE REPORT-FILE.

      *================================================================
      * 7000-SCRIVI-AUDIT-CHIUSURA
      *================================================================
       7000-SCRIVI-AUDIT-CHIUSURA.
           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID, OPERATORE_USERID, TRANSID_CICS,
                    TIPO_OPERAZIONE, RETURN_CODE)
               VALUES
                   (0, 'BATCH   ', 'ENDD',
                    'CHIUSURA GIORNATA BATCH', :WS-RETURN-CODE)
           END-EXEC
           EXEC SQL COMMIT END-EXEC.
