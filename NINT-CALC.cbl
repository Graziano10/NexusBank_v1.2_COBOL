      *================================================================
      * NINT-CALC.CBL — NexusBank Interest Calculation Batch
      * Schedulato: ogni primo del mese (ore 01:00, dopo NEND-DAY)
      * Funzione: calcola e accredita interessi su tutti i conti
      *           con saldo medio positivo nel mese precedente.
      *
      * Algoritmo interessi (metodo amburghese bancario):
      *   Per ogni conto, somma (saldo_giornaliero * giorni) nel mese
      *   Divide per 365 (convenzione ACTUAL/365)
      *   Moltiplica per tasso_avere annuo dalla tabella INTEREST_RATES
      *   Applica ritenuta fiscale 26% (D.Lgs 239/96)
      *
      * Semplificazione: usiamo saldo di fine mese come proxy
      * del saldo medio (in produzione si usano i saldi giornalieri
      * conservati in una tabella DAILY_BALANCES).
      *
      * Return codes:
      *   0 = OK
      *   4 = completato con warning (conti saltati)
      *   8 = errore parziale — verificare log
      *  12 = errore grave — rollback totale richiesto
      *
      * Dati output:
      *   - File report interessi accreditati (NIRPRT)
      *   - Movimenti in NEXUSBANK.TRANSACTIONS (tipo=INT)
      *   - Righe in NEXUSBANK.AUDIT_LOG
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NINT-CALC.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-05.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INTEREST-REPORT
               ASSIGN       TO NIRPRT
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE  IS SEQUENTIAL
               FILE STATUS  IS WS-RPT-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  INTEREST-REPORT
           RECORDING MODE IS F
           BLOCK CONTAINS 0 RECORDS
           RECORD CONTAINS 132 CHARACTERS.
       01  RPT-RECORD             PIC X(132).

       WORKING-STORAGE SECTION.

           EXEC SQL INCLUDE SQLCA END-EXEC.

      *----------------------------------------------------------------
      * Host variables
      *----------------------------------------------------------------
       01 HV-ACCT.
          05 HV-ACCT-ID          PIC S9(12)    COMP-3.
          05 HV-ACCT-TIPO        PIC X(02).
          05 HV-ACCT-SALDO       PIC S9(13)V99 COMP-3.
          05 HV-ACCT-DISP        PIC S9(13)V99 COMP-3.
          05 HV-ACCT-VALUTA      PIC X(03).
          05 HV-ACCT-CUST-ID     PIC S9(10)    COMP-3.

       01 HV-RATE.
          05 HV-RATE-TASSO       PIC S9(6)V9(5) COMP-3.
          05 HV-RATE-IND         PIC S9(4)      COMP.

       01 HV-INTERESSE-LORDO     PIC S9(13)V99  COMP-3.
       01 HV-RITENUTA            PIC S9(13)V99  COMP-3.
       01 HV-INTERESSE-NETTO     PIC S9(13)V99  COMP-3.
       01 HV-SALDO-DOPO          PIC S9(13)V99  COMP-3.

      * Cursor conti attivi con saldo > 0
           EXEC SQL
               DECLARE CUR-CONTI-INT CURSOR FOR
               SELECT ACCOUNT_ID,
                      TIPO_CONTO,
                      SALDO,
                      SALDO_DISPONIBILE,
                      VALUTA,
                      CUSTOMER_ID
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  STATO_CONTO = 'AT'
               AND    SALDO       > 0.00
               AND    VALUTA      = 'EUR'
               ORDER BY ACCOUNT_ID ASC
               FOR UPDATE OF SALDO, SALDO_DISPONIBILE
           END-EXEC.

      * Contatori e variabili di elaborazione
       01 WS-COUNTERS.
          05 WS-TOT-PROC         PIC 9(08)     COMP VALUE ZEROS.
          05 WS-TOT-ERR          PIC 9(06)     COMP VALUE ZEROS.
          05 WS-TOT-INTEREST     PIC S9(13)V99 COMP-3 VALUE ZEROS.
          05 WS-TOT-RITENUTA     PIC S9(13)V99 COMP-3 VALUE ZEROS.
          05 WS-TOT-NETTO        PIC S9(13)V99 COMP-3 VALUE ZEROS.

       01 WS-GIORNI-MESE         PIC 9(03)     COMP VALUE 30.
       01 WS-GIORNI-ANNO         PIC 9(03)     COMP VALUE 365.
       01 WS-ALIQ-RITENUTA       PIC S9(3)V99  COMP-3 VALUE 0.26.
       01 WS-EOF-FLAG            PIC X(01)     VALUE 'N'.
          88 EOF-CONTI-INT            VALUE 'Y'.
       01 WS-RETURN-CODE         PIC S9(04)    COMP VALUE ZEROS.
       01 WS-RPT-STATUS          PIC X(02).
       01 WS-MESE-ELAB           PIC X(07).
       01 WS-DATA-ELAB           PIC X(10).

      * Calcolo interessi — variabili intermedie (COMP-3 obbligatorio)
       01 WS-SALDO-GIORNI        PIC S9(15)V99 COMP-3.
       01 WS-TASSO-GIORN         PIC S9(3)V9(8) COMP-3.
       01 WS-INTERESSE-CALC      PIC S9(13)V99 COMP-3.

      * Area report
       01 WS-RPT-LINE.
          05 WS-RPT-ACCT         PIC X(14).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-TIPO         PIC X(04).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-SALDO        PIC ZZZ.ZZZ.ZZZ,99.
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-TASSO        PIC Z.9(5).
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-LORDO        PIC ZZZ.ZZZ,99.
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-RIT          PIC ZZZ.ZZZ,99.
          05 FILLER               PIC X(02) VALUE SPACES.
          05 WS-RPT-NETTO        PIC ZZZ.ZZZ,99.
          05 FILLER               PIC X(58) VALUE SPACES.

       01 WS-RPT-HEADER.
          05 FILLER PIC X(132) VALUE
             'ACCOUNT ID     TIPO  SALDO           TASSO    LORDO    
      -'  RITENUTA 26%  NETTO ACCRED   '.

       01 WS-RPT-TITLE.
          05 FILLER PIC X(132) VALUE
             '====NEXUSBANK CALCOLO INTERESSI MENSILI================
      -'=============================================='.

       PROCEDURE DIVISION.

       0000-MAIN.
           PERFORM 0100-INIZIALIZZA
           PERFORM 1000-APRI-FILES
           PERFORM 2000-SCRIVI-INTESTAZIONE
           PERFORM 3000-ELABORA-TUTTI-CONTI
           PERFORM 4000-SCRIVI-TOTALI
           PERFORM 5000-CHIUDI-E-AUDIT
           MOVE WS-RETURN-CODE TO RETURN-CODE
           STOP RUN.

       0100-INIZIALIZZA.
           MOVE FUNCTION CURRENT-DATE (1:10) TO WS-DATA-ELAB
           MOVE WS-DATA-ELAB (1:7)           TO WS-MESE-ELAB
           DISPLAY "NINT-CALC: Inizio elaborazione mese " WS-MESE-ELAB.

       1000-APRI-FILES.
           OPEN OUTPUT INTEREST-REPORT
           IF WS-RPT-STATUS NOT = '00'
               DISPLAY "Errore apertura INTEREST-REPORT: " WS-RPT-STATUS
               MOVE 12 TO WS-RETURN-CODE
               STOP RUN
           END-IF.

       2000-SCRIVI-INTESTAZIONE.
           WRITE RPT-RECORD FROM WS-RPT-TITLE
           MOVE WS-DATA-ELAB TO WS-RPT-LINE (1:10)
           WRITE RPT-RECORD FROM WS-RPT-LINE
           WRITE RPT-RECORD FROM WS-RPT-HEADER
           WRITE RPT-RECORD FROM SPACES.

      *================================================================
      * 3000-ELABORA-TUTTI-CONTI
      * Cursor su tutti i conti con saldo positivo.
      * Commit ogni 200 conti per limitare dimensione log DB2.
      *================================================================
       3000-ELABORA-TUTTI-CONTI.
           EXEC SQL OPEN CUR-CONTI-INT END-EXEC
           IF SQLCODE NOT = 0
               DISPLAY "Errore OPEN CUR-CONTI-INT SQLCODE=" SQLCODE
               MOVE 12 TO WS-RETURN-CODE
               GO TO 3000-EXIT
           END-IF

           PERFORM UNTIL EOF-CONTI-INT
               EXEC SQL
                   FETCH CUR-CONTI-INT
                   INTO  :HV-ACCT-ID,
                         :HV-ACCT-TIPO,
                         :HV-ACCT-SALDO,
                         :HV-ACCT-DISP,
                         :HV-ACCT-VALUTA,
                         :HV-ACCT-CUST-ID
               END-EXEC

               EVALUATE SQLCODE
                   WHEN 0
                       PERFORM 3100-CALCOLA-E-ACCREDITA
                   WHEN +100
                       SET EOF-CONTI-INT TO TRUE
                   WHEN OTHER
                       ADD 1 TO WS-TOT-ERR
                       DISPLAY "Errore FETCH SQLCODE=" SQLCODE
                       IF WS-RETURN-CODE < 8
                           MOVE 8 TO WS-RETURN-CODE
                       END-IF
               END-EVALUATE

      * Checkpoint ogni 200 conti
               IF WS-TOT-PROC > 0
               AND FUNCTION MOD(WS-TOT-PROC, 200) = 0
                   EXEC SQL COMMIT END-EXEC
                   DISPLAY "Checkpoint: " WS-TOT-PROC " conti."
               END-IF
           END-PERFORM

           EXEC SQL CLOSE CUR-CONTI-INT END-EXEC
           EXEC SQL COMMIT END-EXEC.

       3000-EXIT. EXIT.

      *================================================================
      * 3100-CALCOLA-E-ACCREDITA
      * 1. Cerca tasso dalla tabella INTEREST_RATES per tipo+fascia
      * 2. Calcola interesse: saldo * tasso * giorni / 365
      * 3. Applica ritenuta 26%
      * 4. UPDATE saldo
      * 5. INSERT TRANSACTIONS tipo=INT
      *================================================================
       3100-CALCOLA-E-ACCREDITA.
      * Leggi tasso dalla tabella tassi (per tipo conto e fascia saldo)
           EXEC SQL
               SELECT TASSO_ANNUO
               INTO   :HV-RATE-TASSO :HV-RATE-IND
               FROM   NEXUSBANK.INTEREST_RATES
               WHERE  TIPO_CONTO  = :HV-ACCT-TIPO
               AND    FASCIA_DA  <= :HV-ACCT-SALDO
               AND    (FASCIA_A  >= :HV-ACCT-SALDO
                      OR FASCIA_A IS NULL)
               AND    DATA_INIZIO <= CURRENT DATE
               AND    (DATA_FINE  >= CURRENT DATE
                      OR DATA_FINE IS NULL)
               FETCH FIRST 1 ROW ONLY
           END-EXEC

           IF SQLCODE NOT = 0 OR HV-RATE-IND = -1
      * Nessun tasso configurato per questo tipo/fascia
               ADD 1 TO WS-TOT-ERR
               GO TO 3100-EXIT
           END-IF

           IF HV-RATE-TASSO = ZEROS
               GO TO 3100-EXIT
           END-IF

      *----------------------------------------------------------------
      * Calcolo interesse (tutti i valori in COMP-3 per precisione):
      *   interesse_lordo = saldo * tasso_annuo * giorni_mese / 365
      *
      * La moltiplicazione per giorni_mese prima della divisione
      * mantiene la precisione decimale (evita errori di troncamento).
      *----------------------------------------------------------------
           COMPUTE WS-SALDO-GIORNI =
               HV-ACCT-SALDO * WS-GIORNI-MESE

           COMPUTE WS-INTERESSE-CALC =
               (WS-SALDO-GIORNI * HV-RATE-TASSO) / WS-GIORNI-ANNO

      * Arrotonda a 2 decimali (metodo bancario: half-up)
           COMPUTE HV-INTERESSE-LORDO =
               FUNCTION INTEGER(WS-INTERESSE-CALC * 100 + 0.5) / 100

           IF HV-INTERESSE-LORDO <= ZEROS
               GO TO 3100-EXIT
           END-IF

      * Ritenuta fiscale 26%
           COMPUTE HV-RITENUTA =
               FUNCTION INTEGER(HV-INTERESSE-LORDO *
                                WS-ALIQ-RITENUTA * 100 + 0.5) / 100

           COMPUTE HV-INTERESSE-NETTO =
               HV-INTERESSE-LORDO - HV-RITENUTA

           IF HV-INTERESSE-NETTO <= ZEROS
               GO TO 3100-EXIT
           END-IF

      * UPDATE saldo con interesse netto
           COMPUTE HV-SALDO-DOPO =
               HV-ACCT-SALDO + HV-INTERESSE-NETTO

           EXEC SQL
               UPDATE NEXUSBANK.ACCOUNTS
               SET    SALDO              = SALDO + :HV-INTERESSE-NETTO,
                      SALDO_DISPONIBILE  = SALDO_DISPONIBILE
                                         + :HV-INTERESSE-NETTO,
                      DATA_ULT_MOVIMENTO = CURRENT DATE,
                      DATA_MODIFICA      = CURRENT TIMESTAMP
               WHERE CURRENT OF CUR-CONTI-INT
           END-EXEC

           IF SQLCODE NOT = 0
               ADD 1 TO WS-TOT-ERR
               DISPLAY "Errore UPDATE conto "
                       HV-ACCT-ID " SQLCODE=" SQLCODE
               GO TO 3100-EXIT
           END-IF

      * INSERT movimento interessi
           EXEC SQL
               INSERT INTO NEXUSBANK.TRANSACTIONS
                   (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                    SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                    DATA_CONTABILE, DATA_VALUTA,
                    CANALE, STATO_TRAN)
               VALUES
                   (:HV-ACCT-ID, 'INT', :HV-INTERESSE-NETTO, 'A',
                    :HV-SALDO-DOPO,
                    'INT001',
                    'Interessi mese ' || :WS-MESE-ELAB ||
                    ' (lordi ' || CHAR(:HV-INTERESSE-LORDO) ||
                    ' ritenuta ' || CHAR(:HV-RITENUTA) || ')',
                    CURRENT DATE, CURRENT DATE,
                    'CBTC', 'OK')
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK TO SAVEPOINT SP_CONTO END-EXEC
               ADD 1 TO WS-TOT-ERR
               GO TO 3100-EXIT
           END-IF

      * Accumula totali per report
           ADD HV-INTERESSE-LORDO TO WS-TOT-INTEREST
           ADD HV-RITENUTA        TO WS-TOT-RITENUTA
           ADD HV-INTERESSE-NETTO TO WS-TOT-NETTO
           ADD 1                  TO WS-TOT-PROC

      * Riga report
           MOVE HV-ACCT-ID        TO WS-RPT-ACCT
           MOVE HV-ACCT-TIPO      TO WS-RPT-TIPO
           MOVE HV-ACCT-SALDO     TO WS-RPT-SALDO
           MOVE HV-RATE-TASSO     TO WS-RPT-TASSO
           MOVE HV-INTERESSE-LORDO TO WS-RPT-LORDO
           MOVE HV-RITENUTA        TO WS-RPT-RIT
           MOVE HV-INTERESSE-NETTO TO WS-RPT-NETTO
           WRITE RPT-RECORD FROM WS-RPT-LINE.

       3100-EXIT. EXIT.

      *================================================================
      * 4000-SCRIVI-TOTALI
      *================================================================
       4000-SCRIVI-TOTALI.
           WRITE RPT-RECORD FROM SPACES
           WRITE RPT-RECORD FROM WS-RPT-TITLE
           MOVE WS-TOT-PROC      TO WS-RPT-ACCT
           MOVE 'TOTL'           TO WS-RPT-TIPO
           MOVE WS-TOT-INTEREST  TO WS-RPT-LORDO
           MOVE WS-TOT-RITENUTA  TO WS-RPT-RIT
           MOVE WS-TOT-NETTO     TO WS-RPT-NETTO
           WRITE RPT-RECORD FROM WS-RPT-LINE
           DISPLAY "=== NINT-CALC COMPLETATO ==="
           DISPLAY "Conti elaborati  : " WS-TOT-PROC
           DISPLAY "Conti in errore  : " WS-TOT-ERR
           DISPLAY "Interessi lordi  : " WS-TOT-INTEREST
           DISPLAY "Ritenute fiscali : " WS-TOT-RITENUTA
           DISPLAY "Interessi netti  : " WS-TOT-NETTO.

      *================================================================
      * 5000-CHIUDI-E-AUDIT
      *================================================================
       5000-CHIUDI-E-AUDIT.
           CLOSE INTEREST-REPORT

           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID, OPERATORE_USERID, TRANSID_CICS,
                    TIPO_OPERAZIONE, RETURN_CODE)
               VALUES
                   (0, 'BATCH   ', 'INTC',
                    'CALCOLO INTERESSI MENSILI', :WS-RETURN-CODE)
           END-EXEC
           EXEC SQL COMMIT END-EXEC.
