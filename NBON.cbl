      *================================================================
      * NBON.CBL — NexusBank Bonifico Bancario
      * TRANSID: NBON
      * Funzione: esegue un bonifico tra conti con garanzie ACID.
      *
      * Flusso pseudo-conversational:
      *   Passo 1 (CA='00'): invia mappa vuota al terminale
      *   Passo 2 (CA='01'): riceve dati, valida, chiede conferma
      *   Passo 3 (CA='02'): riceve conferma, esegue operazione DB2
      *
      * Operazioni DB2 nella stessa Unit of Work:
      *   1. SELECT ... FOR UPDATE sul conto ordinante (lock)
      *   2. Verifica saldo disponibile
      *   3. UPDATE saldo conto ordinante (addebito)
      *   4. UPDATE saldo conto beneficiario (se interno)
      *   5. INSERT TRANSACTIONS (riga addebito)
      *   6. INSERT TRANSACTIONS (riga accredito)
      *   7. INSERT AUDIT_LOG
      *   8. EXEC CICS SYNCPOINT (COMMIT)
      *
      * Standard: tutti gli importi in COMP-3 (packed decimal)
      * Limite: operatore con ruolo CASS max 5000.00 EUR per operaz.
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NBON.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-05.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

      *----------------------------------------------------------------
      * Include SQLCA e host variables
      *----------------------------------------------------------------
           EXEC SQL INCLUDE SQLCA END-EXEC.

      * Host variables — conto ordinante
       01 HV-ACCT-ORD.
          05 HV-ACCT-ID-ORD      PIC S9(12)    COMP-3.
          05 HV-IBAN-ORD         PIC X(27).
          05 HV-SALDO-ORD        PIC S9(13)V99 COMP-3.
          05 HV-SALDO-DISP-ORD   PIC S9(13)V99 COMP-3.
          05 HV-SALDO-BLK-ORD    PIC S9(13)V99 COMP-3.
          05 HV-FIDO-ORD         PIC S9(13)V99 COMP-3.
          05 HV-STATO-ORD        PIC X(02).
          05 HV-VALUTA-ORD       PIC X(03).
          05 HV-SALDO-ORD-IND    PIC S9(4)     COMP.

      * Host variables — conto beneficiario (se interno)
       01 HV-ACCT-BEN.
          05 HV-ACCT-ID-BEN      PIC S9(12)    COMP-3.
          05 HV-SALDO-BEN        PIC S9(13)V99 COMP-3.
          05 HV-STATO-BEN        PIC X(02).
          05 HV-ACCT-BEN-IND     PIC S9(4)     COMP.

      * Host variables — inserimento transazioni
       01 HV-TRAN-INSERT.
          05 HV-TRAN-ACCT-ID     PIC S9(12)    COMP-3.
          05 HV-TRAN-TIPO        PIC X(03).
          05 HV-TRAN-IMPORTO     PIC S9(13)V99 COMP-3.
          05 HV-TRAN-SEGNO       PIC X(01).
          05 HV-TRAN-SALDO-POST  PIC S9(13)V99 COMP-3.
          05 HV-TRAN-CAUSALE     PIC X(06).
          05 HV-TRAN-DESCRIZ     PIC X(100).
          05 HV-TRAN-CANALE      PIC X(04).
          05 HV-TRAN-CONTROP-ID  PIC S9(12)    COMP-3.
          05 HV-TRAN-IBAN-CTR    PIC X(27).
          05 HV-TRAN-OPR-ID      PIC S9(8)     COMP-3.
          05 HV-TRAN-RIF         PIC X(35).

      * Host variables audit
       01 HV-AUDIT.
          05 HV-AUD-OPR-ID       PIC S9(8)     COMP-3.
          05 HV-AUD-USERID       PIC X(08).
          05 HV-AUD-TRANSID      PIC X(04).
          05 HV-AUD-TIPO         PIC X(30).
          05 HV-AUD-TABELLA      PIC X(30).
          05 HV-AUD-RECORD-ID    PIC S9(18)    COMP-3.
          05 HV-AUD-BEFORE       PIC X(100).
          05 HV-AUD-AFTER        PIC X(100).
          05 HV-AUD-RC           PIC S9(4)     COMP.
          05 HV-AUD-TERMINAL     PIC X(08).

      * Variabili CICS
       01 WS-RESP                PIC S9(8)     COMP.
       01 WS-RESP2               PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN        PIC S9(4)     COMP.

      * Variabili di lavoro
       01 WS-IMPORTO-DISPLAY     PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-SALDO-DISPLAY       PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-SALDO-DOPO          PIC S9(13)V99 COMP-3.
       01 WS-SALDO-BEN-DOPO      PIC S9(13)V99 COMP-3.
       01 WS-IMPORTO-WORK        PIC S9(13)V99 COMP-3.
       01 WS-BONIFICO-INTERNO    PIC X(01).
          88 E-BONIFICO-INTERNO       VALUE 'Y'.
          88 E-BONIFICO-ESTERNO       VALUE 'N'.
       01 WS-ERRORE-MSG          PIC X(79).
       01 WS-LIMITE-CASSIERE     PIC S9(13)V99 COMP-3 VALUE 5000.00.
       01 WS-LIMITE-RESP         PIC S9(13)V99 COMP-3 VALUE 50000.00.

      * Struttura COMMAREA
       COPY NXCOMM.

      *----------------------------------------------------------------
      * Declare Cursor estratto — non usato in NBON, qui per completezza
      *----------------------------------------------------------------

       PROCEDURE DIVISION.

      *================================================================
      * 0000-MAIN — Entry point, dispatcher principale
      *================================================================
       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN

           IF EIBCALEN = ZERO
               MOVE LOW-VALUES         TO NX-COMMAREA
               MOVE 'NBON'             TO CA-TRANSID
               MOVE 'CWEB'             TO CA-CANALE
               SET CA-PRIMA-CHIAMATA   TO TRUE
               PERFORM 1000-INVIA-MAPPA-INIZIALE
           ELSE
               MOVE DFHCOMMAREA        TO NX-COMMAREA
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-INVIA-MAPPA-INIZIALE
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-RICEVI-E-VALIDA
                   WHEN CA-CONFERMA-RICH
                       PERFORM 3000-ESEGUI-BONIFICO
                   WHEN OTHER
                       MOVE 'Sessione non valida. Ripetere.'
                           TO WS-ERRORE-MSG
                       PERFORM 9100-INVIA-ERRORE-E-TERMINA
               END-EVALUATE
           END-IF
           STOP RUN.

      *================================================================
      * 1000-INVIA-MAPPA-INIZIALE
      * Invia la schermata bonifico vuota al terminale 3270.
      * La mappa NBONMAP contiene:
      *   NBONORD  — IBAN ordinante (input, protetto dopo conferma)
      *   NBONBEN  — IBAN beneficiario (input)
      *   NBONNOME — Nome beneficiario (input)
      *   NBONIMP  — Importo (input, numerico)
      *   NBONCAU  — Causale ABI (input, 6 chars)
      *   NBONDESC — Descrizione libera (input)
      *   NBONMSG  — Area messaggi (output)
      *================================================================
       1000-INVIA-MAPPA-INIZIALE.
           EXEC CICS SEND MAP('NBONMAP ')
                          MAPSET('NBONSET ')
                          ERASE
                          FREEKB
                          RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 9200-ABEND-CICS
           END-IF

           SET CA-ATTESA-INPUT   TO TRUE
           EXEC CICS RETURN TRANSID('NBON')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-RICEVI-E-VALIDA
      * Riceve dati dalla mappa, valida tutti i campi,
      * mostra schermata di conferma con saldo risultante.
      *================================================================
       2000-RICEVI-E-VALIDA.
      * Controlla tasto premuto
           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS XCTL PROGRAM('NMNU    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHCLEAR
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC
               WHEN DFHENTER
                   CONTINUE
               WHEN OTHER
                   MOVE 'Usare INVIO per confermare, PF3 per uscire.'
                       TO WS-ERRORE-MSG
                   PERFORM 9300-REINVIA-CON-ERRORE
                   GO TO 2000-EXIT
           END-EVALUATE

      * Ricevi mappa
           EXEC CICS RECEIVE MAP('NBONMAP ')
                              MAPSET('NBONSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 9200-ABEND-CICS
           END-IF

      * Valida IBAN ordinante
           IF NBONORD = SPACES OR LOW-VALUES
               MOVE 'Inserire IBAN del conto ordinante.'
                   TO WS-ERRORE-MSG
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 2000-EXIT
           END-IF
           MOVE NBONORD TO CA-IBAN

      * Valida IBAN beneficiario
           IF NBONBEN = SPACES OR LOW-VALUES
               MOVE 'Inserire IBAN del beneficiario.'
                   TO WS-ERRORE-MSG
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 2000-EXIT
           END-IF
           MOVE NBONBEN TO CA-IBAN-CONTROP

      * IBAN ordinante = beneficiario?
           IF CA-IBAN = CA-IBAN-CONTROP
               MOVE 'IBAN ordinante e beneficiario non possono coincidere.'
                   TO WS-ERRORE-MSG
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Valida importo
           IF NBONIMP = ZEROS OR NBONIMP = SPACES
               MOVE 'Inserire importo del bonifico.'
                   TO WS-ERRORE-MSG
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 2000-EXIT
           END-IF
           MOVE NBONIMP  TO WS-IMPORTO-WORK
           MOVE WS-IMPORTO-WORK TO CA-IMPORTO

           IF CA-IMPORTO <= ZERO
               MOVE 'Importo deve essere maggiore di zero.'
                   TO WS-ERRORE-MSG
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Controlla limite per ruolo operatore
           EVALUATE TRUE
               WHEN OPR-CASSIERE
                   IF CA-IMPORTO > WS-LIMITE-CASSIERE
                       MOVE 'Importo supera limite autorizzato (EUR 5.000).'
                           TO WS-ERRORE-MSG
                       PERFORM 9300-REINVIA-CON-ERRORE
                       GO TO 2000-EXIT
                   END-IF
               WHEN OPR-RESPONSABILE
                   IF CA-IMPORTO > WS-LIMITE-RESP
                       MOVE 'Importo supera limite responsabile (EUR 50.000).'
                           TO WS-ERRORE-MSG
                       PERFORM 9300-REINVIA-CON-ERRORE
                       GO TO 2000-EXIT
                   END-IF
           END-EVALUATE

      * Valida causale
           IF NBONCAU = SPACES
               MOVE 'BONFAM' TO CA-CAUSALE
           ELSE
               MOVE NBONCAU TO CA-CAUSALE
           END-IF
           MOVE NBONDESC TO CA-DESCRIZIONE

      * Leggi conto ordinante da DB2 per verifica saldo
           PERFORM 4000-LEGGI-CONTO-ORDINANTE
           IF CA-ERRORE OR CA-NOT-FOUND OR CA-ACCT-BLOCCATO
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Calcola saldo dopo operazione e mostra conferma
           COMPUTE WS-SALDO-DOPO =
               HV-SALDO-DISP-ORD - CA-IMPORTO

           IF WS-SALDO-DOPO < (HV-FIDO-ORD * -1)
               MOVE 'Saldo disponibile insufficiente per questo bonifico.'
                   TO WS-ERRORE-MSG
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Popola mappa conferma
           MOVE CA-IMPORTO      TO WS-IMPORTO-DISPLAY
           MOVE HV-SALDO-DISP-ORD TO WS-SALDO-DISPLAY
           MOVE WS-IMPORTO-DISPLAY TO NBONIMP
           MOVE WS-SALDO-DISPLAY   TO NBONSALD
           MOVE 'Confermare con INVIO, annullare con PF3.'
               TO NBONMSG

           EXEC CICS SEND MAP('NBONMAP ')
                          MAPSET('NBONSET ')
                          DATAONLY
                          FREEKB
           END-EXEC

           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NBON')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-ESEGUI-BONIFICO
      * Cuore del programma. Tutti gli UPDATE/INSERT avvengono
      * nella stessa Unit of Work DB2.
      * Il SYNCPOINT finale conferma tutto o nulla (ACID).
      *================================================================
       3000-ESEGUI-BONIFICO.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-INIZIALE
                   GO TO 3000-EXIT
               WHEN DFHENTER
                   CONTINUE
               WHEN OTHER
                   MOVE 'Usare INVIO per confermare.'
                       TO WS-ERRORE-MSG
                   PERFORM 9300-REINVIA-CON-ERRORE
                   GO TO 3000-EXIT
           END-EVALUATE

      *----------------------------------------------------------------
      * Passo 1: Rileggi conto ordinante FOR UPDATE (lock pessimistico)
      * Il FOR UPDATE acquisisce un lock esclusivo sulla riga.
      * Impedisce che un altro task modifichi il saldo tra la
      * lettura e l'aggiornamento — race condition critica in banca.
      *----------------------------------------------------------------
           MOVE CA-IBAN TO HV-IBAN-ORD
           EXEC SQL
               SELECT ACCOUNT_ID,
                      SALDO_DISPONIBILE,
                      SALDO_BLOCCATO,
                      FIDO,
                      STATO_CONTO,
                      VALUTA
               INTO   :HV-ACCT-ID-ORD,
                      :HV-SALDO-DISP-ORD,
                      :HV-SALDO-BLK-ORD,
                      :HV-FIDO-ORD,
                      :HV-STATO-ORD,
                      :HV-VALUTA-ORD
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  IBAN        = :HV-IBAN-ORD
               AND    STATO_CONTO = 'AT'
               FOR UPDATE OF SALDO, SALDO_DISPONIBILE
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0    CONTINUE
               WHEN +100
                   MOVE 'Conto ordinante non trovato o non attivo.'
                       TO WS-ERRORE-MSG
                   SET CA-NOT-FOUND TO TRUE
                   PERFORM 9300-REINVIA-CON-ERRORE
                   GO TO 3000-EXIT
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   GO TO 3000-EXIT
           END-EVALUATE

      * Ri-verifica saldo con lock acquisito
           COMPUTE WS-SALDO-DOPO =
               HV-SALDO-DISP-ORD - CA-IMPORTO
           IF WS-SALDO-DOPO < (HV-FIDO-ORD * -1)
               MOVE 'Saldo insufficiente. Operazione annullata.'
                   TO WS-ERRORE-MSG
               SET CA-SALDO-INS TO TRUE
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 3000-EXIT
           END-IF

      *----------------------------------------------------------------
      * Passo 2: Verifica se conto beneficiario è interno a NexusBank
      *----------------------------------------------------------------
           MOVE CA-IBAN-CONTROP TO HV-IBAN-ORD
           EXEC SQL
               SELECT ACCOUNT_ID, SALDO, STATO_CONTO
               INTO   :HV-ACCT-ID-BEN :HV-ACCT-BEN-IND,
                      :HV-SALDO-BEN   :HV-ACCT-BEN-IND,
                      :HV-STATO-BEN   :HV-ACCT-BEN-IND
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  IBAN = :HV-IBAN-ORD
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0    SET E-BONIFICO-INTERNO TO TRUE
               WHEN +100 SET E-BONIFICO-ESTERNO TO TRUE
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   GO TO 3000-EXIT
           END-EVALUATE

      *----------------------------------------------------------------
      * Passo 3: UPDATE conto ordinante — addebito
      *----------------------------------------------------------------
           COMPUTE WS-SALDO-DOPO =
               HV-SALDO-DISP-ORD - CA-IMPORTO

           EXEC SQL
               UPDATE NEXUSBANK.ACCOUNTS
               SET    SALDO              = SALDO - :CA-IMPORTO,
                      SALDO_DISPONIBILE  = SALDO_DISPONIBILE - :CA-IMPORTO,
                      DATA_ULT_MOVIMENTO = CURRENT DATE,
                      DATA_MODIFICA      = CURRENT TIMESTAMP
               WHERE  ACCOUNT_ID = :HV-ACCT-ID-ORD
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 3000-EXIT
           END-IF

      *----------------------------------------------------------------
      * Passo 4: UPDATE conto beneficiario (solo se interno)
      *----------------------------------------------------------------
           IF E-BONIFICO-INTERNO
               IF HV-STATO-BEN NOT = 'AT'
                   EXEC SQL ROLLBACK END-EXEC
                   MOVE 'Conto beneficiario bloccato. Operazione annullata.'
                       TO WS-ERRORE-MSG
                   PERFORM 9300-REINVIA-CON-ERRORE
                   GO TO 3000-EXIT
               END-IF
               COMPUTE WS-SALDO-BEN-DOPO =
                   HV-SALDO-BEN + CA-IMPORTO
               EXEC SQL
                   UPDATE NEXUSBANK.ACCOUNTS
                   SET    SALDO              = SALDO + :CA-IMPORTO,
                          SALDO_DISPONIBILE  = SALDO_DISPONIBILE + :CA-IMPORTO,
                          DATA_ULT_MOVIMENTO = CURRENT DATE,
                          DATA_MODIFICA      = CURRENT TIMESTAMP
                   WHERE  ACCOUNT_ID = :HV-ACCT-ID-BEN
               END-EXEC
               IF SQLCODE NOT = 0
                   EXEC SQL ROLLBACK END-EXEC
                   PERFORM 9400-ERRORE-DB2
                   GO TO 3000-EXIT
               END-IF
           END-IF

      *----------------------------------------------------------------
      * Passo 5: INSERT TRANSACTIONS riga addebito (ordinante)
      *----------------------------------------------------------------
           MOVE HV-ACCT-ID-ORD    TO HV-TRAN-ACCT-ID
           MOVE 'BON'             TO HV-TRAN-TIPO
           MOVE CA-IMPORTO        TO HV-TRAN-IMPORTO
           MOVE 'D'               TO HV-TRAN-SEGNO
           MOVE WS-SALDO-DOPO     TO HV-TRAN-SALDO-POST
           MOVE CA-CAUSALE        TO HV-TRAN-CAUSALE
           MOVE CA-DESCRIZIONE    TO HV-TRAN-DESCRIZ
           MOVE '3270'            TO HV-TRAN-CANALE
           MOVE CA-OPR-ID         TO HV-TRAN-OPR-ID
           MOVE CA-IBAN-CONTROP   TO HV-TRAN-IBAN-CTR
           IF E-BONIFICO-INTERNO
               MOVE HV-ACCT-ID-BEN TO HV-TRAN-CONTROP-ID
           ELSE
               MOVE ZEROS          TO HV-TRAN-CONTROP-ID
           END-IF

           EXEC SQL
               INSERT INTO NEXUSBANK.TRANSACTIONS
                   (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                    SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                    DATA_CONTABILE, DATA_VALUTA,
                    OPERATORE_ID, CANALE,
                    ACCOUNT_ID_CONTROP, IBAN_CONTROPARTE, STATO_TRAN)
               VALUES
                   (:HV-TRAN-ACCT-ID, :HV-TRAN-TIPO, :HV-TRAN-IMPORTO,
                    :HV-TRAN-SEGNO, :HV-TRAN-SALDO-POST,
                    :HV-TRAN-CAUSALE, :HV-TRAN-DESCRIZ,
                    CURRENT DATE, CURRENT DATE + 1 DAY,
                    :HV-TRAN-OPR-ID, :HV-TRAN-CANALE,
                    :HV-TRAN-CONTROP-ID, :HV-TRAN-IBAN-CTR, 'OK')
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 3000-EXIT
           END-IF

      * Salva TRANSACTION_ID generato per AUDIT
           MOVE SQLCODE TO HV-AUD-RC

      *----------------------------------------------------------------
      * Passo 6: INSERT TRANSACTIONS riga accredito (beneficiario interno)
      *----------------------------------------------------------------
           IF E-BONIFICO-INTERNO
               MOVE HV-ACCT-ID-BEN  TO HV-TRAN-ACCT-ID
               MOVE 'BIN'           TO HV-TRAN-TIPO
               MOVE 'A'             TO HV-TRAN-SEGNO
               MOVE WS-SALDO-BEN-DOPO TO HV-TRAN-SALDO-POST
               MOVE HV-ACCT-ID-ORD  TO HV-TRAN-CONTROP-ID
               MOVE CA-IBAN         TO HV-TRAN-IBAN-CTR

               EXEC SQL
                   INSERT INTO NEXUSBANK.TRANSACTIONS
                       (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                        SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                        DATA_CONTABILE, DATA_VALUTA,
                        OPERATORE_ID, CANALE,
                        ACCOUNT_ID_CONTROP, IBAN_CONTROPARTE, STATO_TRAN)
                   VALUES
                       (:HV-TRAN-ACCT-ID, :HV-TRAN-TIPO, :HV-TRAN-IMPORTO,
                        :HV-TRAN-SEGNO, :HV-TRAN-SALDO-POST,
                        :HV-TRAN-CAUSALE, :HV-TRAN-DESCRIZ,
                        CURRENT DATE, CURRENT DATE,
                        :HV-TRAN-OPR-ID, :HV-TRAN-CANALE,
                        :HV-TRAN-CONTROP-ID, :HV-TRAN-IBAN-CTR, 'OK')
               END-EXEC

               IF SQLCODE NOT = 0
                   EXEC SQL ROLLBACK END-EXEC
                   PERFORM 9400-ERRORE-DB2
                   GO TO 3000-EXIT
               END-IF
           END-IF

      *----------------------------------------------------------------
      * Passo 7: INSERT AUDIT_LOG
      *----------------------------------------------------------------
           MOVE CA-OPR-ID         TO HV-AUD-OPR-ID
           MOVE CA-OPR-USERID     TO HV-AUD-USERID
           MOVE 'NBON'            TO HV-AUD-TRANSID
           MOVE 'BONIFICO'        TO HV-AUD-TIPO
           MOVE 'ACCOUNTS'        TO HV-AUD-TABELLA
           MOVE HV-ACCT-ID-ORD   TO HV-AUD-RECORD-ID
           MOVE EIBTRMID          TO HV-AUD-TERMINAL
           MOVE 0                 TO HV-AUD-RC

           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID, OPERATORE_USERID, TRANSID_CICS,
                    TIPO_OPERAZIONE, TABELLA_TARGET, RECORD_ID,
                    AFTER_VALUE, RETURN_CODE, TERMINAL_ID)
               VALUES
                   (:HV-AUD-OPR-ID, :HV-AUD-USERID, :HV-AUD-TRANSID,
                    :HV-AUD-TIPO, :HV-AUD-TABELLA, :HV-AUD-RECORD-ID,
                    :CA-IBAN-CONTROP, :HV-AUD-RC, :HV-AUD-TERMINAL)
           END-EXEC

      *----------------------------------------------------------------
      * Passo 8: SYNCPOINT — commit di tutto in una UoW
      * Se questo fallisce, DB2 annulla automaticamente tutto.
      * Non esiste uno stato intermedio: o tutto, o niente.
      *----------------------------------------------------------------
           EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Errore sistema. Operazione annullata. Riprovare.'
                   TO WS-ERRORE-MSG
               PERFORM 9300-REINVIA-CON-ERRORE
               GO TO 3000-EXIT
           END-IF

      * Successo — mostra conferma all'operatore
           MOVE CA-IMPORTO TO WS-IMPORTO-DISPLAY
           STRING 'Bonifico di EUR ' DELIMITED SIZE
                  WS-IMPORTO-DISPLAY DELIMITED SIZE
                  ' eseguito con successo.' DELIMITED SIZE
               INTO NBONMSG

           EXEC CICS SEND MAP('NBONMAP ')
                          MAPSET('NBONSET ')
                          DATAONLY
                          FREEKB
           END-EXEC

           SET CA-OPERAZ-COMPLETA TO TRUE
           EXEC CICS RETURN TRANSID('NMNU')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       3000-EXIT. EXIT.

      *================================================================
      * 4000-LEGGI-CONTO-ORDINANTE
      * Lettura saldo per mostrare anteprima. Senza FOR UPDATE
      * (il lock viene acquisito solo in 3000 al momento reale).
      *================================================================
       4000-LEGGI-CONTO-ORDINANTE.
           MOVE CA-IBAN TO HV-IBAN-ORD
           EXEC SQL
               SELECT ACCOUNT_ID,
                      SALDO_DISPONIBILE,
                      SALDO_BLOCCATO,
                      FIDO,
                      STATO_CONTO
               INTO   :HV-ACCT-ID-ORD,
                      :HV-SALDO-DISP-ORD,
                      :HV-SALDO-BLK-ORD  :HV-SALDO-ORD-IND,
                      :HV-FIDO-ORD,
                      :HV-STATO-ORD
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  IBAN = :HV-IBAN-ORD
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   IF HV-STATO-ORD NOT = 'AT'
                       MOVE 'Conto ordinante bloccato o non attivo.'
                           TO WS-ERRORE-MSG
                       SET CA-ACCT-BLOCCATO TO TRUE
                   ELSE
                       SET CA-OK TO TRUE
                   END-IF
               WHEN +100
                   MOVE 'IBAN ordinante non trovato.'
                       TO WS-ERRORE-MSG
                   SET CA-NOT-FOUND TO TRUE
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   SET CA-ERRORE TO TRUE
           END-EVALUATE.

      *================================================================
      * 9000-PARAGRAFI DI SERVIZIO
      *================================================================
       9100-INVIA-ERRORE-E-TERMINA.
           MOVE WS-ERRORE-MSG TO NBONMSG
           EXEC CICS SEND MAP('NBONMAP ')
                          MAPSET('NBONSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           EXEC CICS RETURN END-EXEC.

       9200-ABEND-CICS.
           EXEC CICS DUMP DUMPCODE('NBON')
                          FROM(WS-RESP) LENGTH(4)
           END-EXEC
           EXEC CICS ABEND ABCODE('NBER') END-EXEC.

       9300-REINVIA-CON-ERRORE.
           MOVE WS-ERRORE-MSG TO NBONMSG
           EXEC CICS SEND MAP('NBONMAP ')
                          MAPSET('NBONSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NBON')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE SQLERRM TO WS-ERRORE-MSG
           MOVE 'Errore database. Contattare supporto tecnico.'
               TO WS-ERRORE-MSG
           PERFORM 9300-REINVIA-CON-ERRORE.

       9999-FINE.
           EXEC CICS RETURN END-EXEC.
