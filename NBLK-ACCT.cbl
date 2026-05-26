      *================================================================
      * NBLK-ACCT.CBL — NexusBank Blocco / Sblocco Conto
      * TRANSID: NBLK
      * Autorizzazione minima: RESP
      * Autorizzazione PG (pignoramento): DIR
      *
      * Operazioni supportate:
      *   BL = Blocca conto (AT|SO -> BL)
      *   SB = Sblocca conto (BL|SO -> AT)
      *   SO = Sospendi conto (AT -> SO) — limitazione parziale
      *   PG = Pignoramento (AT|BL -> PG) — solo DIR, rif. legale obbl.
      *
      * Transizioni di stato consentite:
      *   AT -> BL, AT -> SO, AT -> PG (DIR)
      *   BL -> AT (SB), BL -> PG (DIR)
      *   SO -> AT (SB)
      *   PG -> AT (solo DIR, con rif. legale cessazione pignoramento)
      *   CH = stato cessato: nessuna transizione ammessa
      *
      * Flusso pseudo-conversational (3 passi):
      *   Passo 1 (CA='00'): Input IBAN
      *   Passo 2 (CA='01'): Visualizza stato attuale, scelta operaz.
      *   Passo 3 (CA='02'): Conferma — esegue UPDATE + HOLD + AUDIT
      *
      * Effetti su ACCOUNTS:
      *   - UPDATE ACCOUNTS.STATO_CONTO
      *   - Se BL/PG: UPDATE ACCOUNTS.SALDO_DISPONIBILE = 0
      *     (il saldo contabile non cambia — i soldi ci sono ancora)
      *   - Se SB: ripristina SALDO_DISPONIBILE = SALDO - SALDO_BLOCCATO
      *
      * Effetti su HOLDS:
      *   - Se BL: INSERT HOLDS con MOTIVO='BLOC' e importo = saldo disp.
      *   - Se SB: UPDATE HOLDS stato='CH' per hold tipo BLOC attivi
      *
      * Ogni operazione produce INSERT NEXUSBANK.AUDIT_LOG con
      * before/after STATO_CONTO e motivazione.
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NBLK-ACCT.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-07.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

           EXEC SQL INCLUDE SQLCA END-EXEC.

      *----------------------------------------------------------------
      * Host variables — conto corrente
      *----------------------------------------------------------------
       01 HV-ACCT.
          05 HV-ACCT-ID            PIC S9(12)    COMP-3.
          05 HV-ACCT-IBAN          PIC X(27).
          05 HV-ACCT-SALDO         PIC S9(13)V99 COMP-3.
          05 HV-ACCT-SALDO-IND     PIC S9(4)     COMP.
          05 HV-ACCT-DISP          PIC S9(13)V99 COMP-3.
          05 HV-ACCT-BLK           PIC S9(13)V99 COMP-3.
          05 HV-ACCT-STATO         PIC X(02).
          05 HV-ACCT-STATO-OLD     PIC X(02).
          05 HV-ACCT-CUST-ID       PIC S9(10)    COMP-3.
          05 HV-ACCT-NOME          PIC X(72).

      * Saldo disponibile dopo operazione
       01 HV-DISP-NUOVO            PIC S9(13)V99 COMP-3.

      * Hold
       01 HV-HOLD-TOT              PIC S9(13)V99 COMP-3.
       01 HV-HOLD-IND              PIC S9(4)     COMP.

      * Input operazione
       01 HV-IBAN-SEARCH           PIC X(27).
       01 HV-OPERAZIONE            PIC X(02).
       01 HV-MOTIVAZIONE           PIC X(60).
       01 HV-RIF-LEGALE            PIC X(35).

      * Audit
       01 HV-AUD-OPR-ID            PIC S9(8)     COMP-3.
       01 HV-AUD-USERID            PIC X(08).
       01 HV-AUD-BEFORE            PIC X(100).
       01 HV-AUD-AFTER             PIC X(100).
       01 HV-AUD-ACCT-ID           PIC S9(18)    COMP-3.

       COPY NXCOMM.

       01 WS-RESP                  PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN          PIC S9(4)     COMP.
       01 WS-MSG                   PIC X(79).
       01 WS-SALDO-DSP             PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-DISP-DSP              PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-HOLD-DSP              PIC ZZZ.ZZZ.ZZZ,99.

      * Matrice transizioni stato consentite (semplificata)
       01 WS-TRANSIZ-OK            PIC X VALUE 'N'.
          88 TRANSIZIONE-VALIDA         VALUE 'Y'.
          88 TRANSIZIONE-NEGATA         VALUE 'N'.

       PROCEDURE DIVISION.

      *================================================================
      * 0000-MAIN — dispatcher principale
      *================================================================
       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN

           IF EIBCALEN = ZERO
               MOVE LOW-VALUES         TO NX-COMMAREA
               MOVE 'NBLK'             TO CA-TRANSID
               SET CA-PRIMA-CHIAMATA   TO TRUE
               PERFORM 0100-VERIFICA-AUTORIZZAZIONE
               PERFORM 1000-INVIA-MAPPA-VUOTA
           ELSE
               MOVE DFHCOMMAREA TO NX-COMMAREA
               PERFORM 0100-VERIFICA-AUTORIZZAZIONE
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-INVIA-MAPPA-VUOTA
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-CERCA-E-MOSTRA-CONTO
                   WHEN CA-CONFERMA-RICH
                       PERFORM 3000-VALIDA-OPERAZIONE
                   WHEN CA-OPERAZ-COMPLETA
                       PERFORM 4000-ESEGUI-BLOCCO-SBLOCCO
                   WHEN OTHER
                       SET CA-PRIMA-CHIAMATA TO TRUE
                       PERFORM 1000-INVIA-MAPPA-VUOTA
               END-EVALUATE
           END-IF
           STOP RUN.

       0100-VERIFICA-AUTORIZZAZIONE.
           IF OPR-CASSIERE
               MOVE 'Funzione non autorizzata — ruolo CASSIERE.'
                   TO WS-MSG
               EXEC CICS SEND TEXT FROM(WS-MSG)
                                   LENGTH(LENGTH OF WS-MSG)
                                   ERASE FREEKB
               END-EXEC
               EXEC CICS RETURN END-EXEC
           END-IF.

      *================================================================
      * 1000-INVIA-MAPPA-VUOTA
      *================================================================
       1000-INVIA-MAPPA-VUOTA.
           MOVE CA-OPR-USERID TO NBLKOPR
           MOVE CA-OPR-FILIALE TO NBLKFIL

           EXEC CICS SEND MAP('NBLKMAP ')
                          MAPSET('NBLKSET ')
                          MAPONLY ERASE FREEKB
                          RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND ABCODE('NBLA') END-EXEC
           END-IF

           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NBLK')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-CERCA-E-MOSTRA-CONTO
      * Riceve IBAN, carica dati da DB2, mostra situazione attuale.
      *================================================================
       2000-CERCA-E-MOSTRA-CONTO.
           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS XCTL PROGRAM('NMNU    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHCLEAR
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=cerca  PF3=menu.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NBLKMAP ')
                              MAPSET('NBLKSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF NBLKIBAN = SPACES OR LOW-VALUES
               MOVE 'Inserire IBAN del conto.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

           MOVE NBLKIBAN TO HV-IBAN-SEARCH

      *----------------------------------------------------------------
      * Lettura conto con JOIN su CUSTOMERS per nome intestatario
      *----------------------------------------------------------------
           EXEC SQL
               SELECT A.ACCOUNT_ID,
                      A.IBAN,
                      A.SALDO,
                      A.SALDO_DISPONIBILE,
                      A.SALDO_BLOCCATO,
                      A.STATO_CONTO,
                      A.CUSTOMER_ID,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE)
               INTO   :HV-ACCT-ID,
                      :HV-ACCT-IBAN,
                      :HV-ACCT-SALDO   :HV-ACCT-SALDO-IND,
                      :HV-ACCT-DISP,
                      :HV-ACCT-BLK,
                      :HV-ACCT-STATO,
                      :HV-ACCT-CUST-ID,
                      :HV-ACCT-NOME
               FROM   NEXUSBANK.ACCOUNTS  A
               JOIN   NEXUSBANK.CUSTOMERS C
                   ON A.CUSTOMER_ID = C.CUSTOMER_ID
               WHERE  A.IBAN = :HV-IBAN-SEARCH
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0   CONTINUE
               WHEN +100
                   MOVE 'IBAN non trovato.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   GO TO 2000-EXIT
           END-EVALUATE

           IF HV-ACCT-STATO = 'CH'
               MOVE 'Conto cessato — nessuna operazione consentita.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Leggi hold totali attivi
           EXEC SQL
               SELECT COALESCE(SUM(IMPORTO_BLOCCATO), 0)
               INTO   :HV-HOLD-TOT :HV-HOLD-IND
               FROM   NEXUSBANK.HOLDS
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
               AND    STATO      = 'AT'
           END-EXEC

      * Popola mappa con situazione attuale
           MOVE HV-ACCT-NOME   TO NBLKNOME
           MOVE HV-ACCT-STATO  TO NBLKSTAT
           MOVE HV-ACCT-SALDO  TO WS-SALDO-DSP
           MOVE HV-ACCT-DISP   TO WS-DISP-DSP
           MOVE WS-SALDO-DSP   TO NBLKSALD
           MOVE WS-DISP-DSP    TO NBLKDISP

           IF HV-HOLD-IND = -1
               MOVE ZEROS TO WS-HOLD-DSP
           ELSE
               MOVE HV-HOLD-TOT TO WS-HOLD-DSP
           END-IF
           MOVE WS-HOLD-DSP    TO NBLKHLDK
           MOVE CA-OPR-USERID  TO NBLKOPR
           MOVE CA-OPR-FILIALE TO NBLKFIL

           STRING 'Stato attuale: ' HV-ACCT-STATO DELIMITED SIZE
                  ' — Scegliere operazione e premere INVIO.'
                  DELIMITED SIZE
               INTO NBLKMSG

           EXEC CICS SEND MAP('NBLKMAP ')
                          MAPSET('NBLKSET ')
                          DATAONLY FREEKB
                          RESP(WS-RESP)
           END-EXEC

           MOVE HV-ACCT-ID   TO CA-ACCT-ID
           MOVE HV-ACCT-IBAN TO CA-IBAN
           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NBLK')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-VALIDA-OPERAZIONE
      * Riceve operazione e motivazione, valida la transizione di
      * stato, controlla autorizzazioni specifiche, chiede conferma.
      *================================================================
       3000-VALIDA-OPERAZIONE.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-VUOTA
                   GO TO 3000-EXIT
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=conferma  PF3=annulla.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 3000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NBLKMAP ')
                              MAPSET('NBLKSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF NBLKOPER = SPACES OR LOW-VALUES
               MOVE 'Indicare operazione: BL SB SO PG.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

           MOVE NBLKOPER TO HV-OPERAZIONE
           MOVE NBLKMOTV TO HV-MOTIVAZIONE
           MOVE NBLKRLEG TO HV-RIF-LEGALE

      *----------------------------------------------------------------
      * Ri-legge stato corrente da DB2 per rilevare modifiche
      * avvenute tra il passo 2 e questo passo
      *----------------------------------------------------------------
           MOVE CA-ACCT-ID TO HV-ACCT-ID
           EXEC SQL
               SELECT STATO_CONTO,
                      SALDO,
                      SALDO_DISPONIBILE,
                      SALDO_BLOCCATO
               INTO   :HV-ACCT-STATO,
                      :HV-ACCT-SALDO :HV-ACCT-SALDO-IND,
                      :HV-ACCT-DISP,
                      :HV-ACCT-BLK
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
           END-EXEC

           IF SQLCODE NOT = 0
               PERFORM 9400-ERRORE-DB2
               GO TO 3000-EXIT
           END-IF

           MOVE HV-ACCT-STATO TO HV-ACCT-STATO-OLD

      *----------------------------------------------------------------
      * Valida matrice transizioni
      * Solo le combinazioni (stato_attuale, operazione) elencate
      * qui sono consentite — tutto il resto è un errore.
      *----------------------------------------------------------------
           SET TRANSIZIONE-NEGATA TO TRUE

           EVALUATE TRUE
               WHEN HV-OPERAZIONE = 'BL' AND
                    (HV-ACCT-STATO = 'AT' OR HV-ACCT-STATO = 'SO')
                   SET TRANSIZIONE-VALIDA TO TRUE

               WHEN HV-OPERAZIONE = 'SB' AND
                    (HV-ACCT-STATO = 'BL' OR HV-ACCT-STATO = 'SO')
                   SET TRANSIZIONE-VALIDA TO TRUE

               WHEN HV-OPERAZIONE = 'SO' AND HV-ACCT-STATO = 'AT'
                   SET TRANSIZIONE-VALIDA TO TRUE

               WHEN HV-OPERAZIONE = 'PG' AND
                    (HV-ACCT-STATO = 'AT' OR HV-ACCT-STATO = 'BL')
                   IF OPR-DIRETTORE
                       SET TRANSIZIONE-VALIDA TO TRUE
                   ELSE
                       MOVE 'Pignoramento richiede ruolo DIRETTORE.'
                           TO WS-MSG
                       PERFORM 9300-REINVIA-ERRORE
                       GO TO 3000-EXIT
                   END-IF
           END-EVALUATE

           IF TRANSIZIONE-NEGATA
               STRING 'Transizione non valida: '
                      HV-ACCT-STATO ' -> ' HV-OPERAZIONE
                      ' non consentita.'
                  DELIMITED SIZE INTO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

      * Pignoramento: riferimento legale obbligatorio
           IF HV-OPERAZIONE = 'PG' AND
              (HV-RIF-LEGALE = SPACES OR HV-RIF-LEGALE = LOW-VALUES)
               MOVE 'Riferimento legale obbligatorio per pignoramento.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

      * Mostra conferma con riepilogo operazione
           STRING 'Confermare: STATO ' HV-ACCT-STATO ' -> '
                  HV-OPERAZIONE ' — INVIO=esegui PF3=annulla'
               DELIMITED SIZE INTO NBLKMSG

           EXEC CICS SEND MAP('NBLKMAP ')
                          MAPSET('NBLKSET ')
                          DATAONLY FREEKB
           END-EXEC

      * Salva dati operazione in COMMAREA per passo finale
           MOVE HV-OPERAZIONE  TO CA-CAUSALE
           MOVE HV-MOTIVAZIONE TO CA-DESCRIZIONE
           MOVE HV-RIF-LEGALE  TO CA-IBAN-CONTROP (1:35)

           SET CA-OPERAZ-COMPLETA TO TRUE
           EXEC CICS RETURN TRANSID('NBLK')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       3000-EXIT. EXIT.

      *================================================================
      * 4000-ESEGUI-BLOCCO-SBLOCCO
      * Passo finale: lock FOR UPDATE, UPDATE ACCOUNTS,
      * gestione HOLDS, INSERT AUDIT, SYNCPOINT.
      *================================================================
       4000-ESEGUI-BLOCCO-SBLOCCO.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-VUOTA
                   GO TO 4000-EXIT
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=conferma  PF3=annulla.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 4000-EXIT
           END-EVALUATE

           MOVE CA-ACCT-ID  TO HV-ACCT-ID
           MOVE CA-CAUSALE  TO HV-OPERAZIONE
           MOVE CA-OPR-ID   TO HV-AUD-OPR-ID
           MOVE CA-OPR-USERID TO HV-AUD-USERID
           MOVE HV-ACCT-ID  TO HV-AUD-ACCT-ID

      *----------------------------------------------------------------
      * Lock esclusivo SELECT FOR UPDATE
      *----------------------------------------------------------------
           EXEC SQL
               SELECT STATO_CONTO,
                      SALDO,
                      SALDO_DISPONIBILE,
                      SALDO_BLOCCATO
               INTO   :HV-ACCT-STATO,
                      :HV-ACCT-SALDO :HV-ACCT-SALDO-IND,
                      :HV-ACCT-DISP,
                      :HV-ACCT-BLK
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
               FOR UPDATE OF STATO_CONTO,
                             SALDO_DISPONIBILE,
                             SALDO_BLOCCATO,
                             DATA_MODIFICA
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 4000-EXIT
           END-IF

           MOVE HV-ACCT-STATO TO HV-ACCT-STATO-OLD

      * Before value per audit
           STRING 'STATO=' HV-ACCT-STATO
                  ' DISP=' HV-ACCT-DISP
                  ' BLK='  HV-ACCT-BLK
               DELIMITED SIZE INTO HV-AUD-BEFORE

      *----------------------------------------------------------------
      * Determina nuovo stato e nuovo saldo disponibile
      *----------------------------------------------------------------
           EVALUATE HV-OPERAZIONE
               WHEN 'BL'
                   MOVE 'BL'     TO HV-ACCT-STATO
      * Blocco: saldo disponibile = 0 (fondi bloccati ma presenti)
                   MOVE ZEROS    TO HV-DISP-NUOVO

               WHEN 'SB'
                   MOVE 'AT'     TO HV-ACCT-STATO
      * Sblocco: saldo disponibile = saldo - blocchi HOLDS residui
                   COMPUTE HV-DISP-NUOVO =
                       HV-ACCT-SALDO - HV-ACCT-BLK

               WHEN 'SO'
                   MOVE 'SO'     TO HV-ACCT-STATO
      * Sospensione: saldo disponibile invariato (operazioni parziali)
                   MOVE HV-ACCT-DISP TO HV-DISP-NUOVO

               WHEN 'PG'
                   MOVE 'PG'     TO HV-ACCT-STATO
      * Pignoramento: saldo disponibile = 0
                   MOVE ZEROS    TO HV-DISP-NUOVO
           END-EVALUATE

      *----------------------------------------------------------------
      * UPDATE ACCOUNTS: stato e saldo disponibile
      *----------------------------------------------------------------
           EXEC SQL
               UPDATE NEXUSBANK.ACCOUNTS
               SET    STATO_CONTO        = :HV-ACCT-STATO,
                      SALDO_DISPONIBILE  = :HV-DISP-NUOVO,
                      DATA_MODIFICA      = CURRENT TIMESTAMP
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 4000-EXIT
           END-IF

      *----------------------------------------------------------------
      * Gestione HOLDS
      * BL/PG: INSERT hold tipo BLOC/PIGR per documentare il blocco
      * SB:    UPDATE hold tipo BLOC -> stato='CH' (chiuso)
      *----------------------------------------------------------------
           EVALUATE HV-OPERAZIONE
               WHEN 'BL'
                   MOVE HV-ACCT-DISP TO HV-HOLD-TOT
                   EXEC SQL
                       INSERT INTO NEXUSBANK.HOLDS
                           (ACCOUNT_ID, IMPORTO_BLOCCATO, MOTIVO,
                            DESCRIZIONE, DATA_INIZIO, STATO,
                            OPERATORE_ID)
                       VALUES
                           (:HV-ACCT-ID, :HV-HOLD-TOT, 'BLOC',
                            :CA-DESCRIZIONE, CURRENT DATE, 'AT',
                            :HV-AUD-OPR-ID)
                   END-EXEC
                   IF SQLCODE NOT = 0
                       EXEC SQL ROLLBACK END-EXEC
                       PERFORM 9400-ERRORE-DB2
                       GO TO 4000-EXIT
                   END-IF

               WHEN 'PG'
                   MOVE HV-ACCT-DISP TO HV-HOLD-TOT
                   EXEC SQL
                       INSERT INTO NEXUSBANK.HOLDS
                           (ACCOUNT_ID, IMPORTO_BLOCCATO, MOTIVO,
                            DESCRIZIONE, DATA_INIZIO, STATO,
                            OPERATORE_ID)
                       VALUES
                           (:HV-ACCT-ID, :HV-HOLD-TOT, 'PIGR',
                            :CA-IBAN-CONTROP, CURRENT DATE, 'AT',
                            :HV-AUD-OPR-ID)
                   END-EXEC
                   IF SQLCODE NOT = 0
                       EXEC SQL ROLLBACK END-EXEC
                       PERFORM 9400-ERRORE-DB2
                       GO TO 4000-EXIT
                   END-IF

               WHEN 'SB'
      * Chiude tutti i hold tipo BLOC attivi su questo conto
                   EXEC SQL
                       UPDATE NEXUSBANK.HOLDS
                       SET    STATO       = 'CH',
                              DATA_SCADENZA = CURRENT DATE
                       WHERE  ACCOUNT_ID = :HV-ACCT-ID
                       AND    MOTIVO     = 'BLOC'
                       AND    STATO      = 'AT'
                   END-EXEC
           END-EVALUATE

      * After value per audit
           STRING 'STATO=' HV-ACCT-STATO
                  ' DISP=' HV-DISP-NUOVO
                  ' MOTIVO=' CA-CAUSALE
                  ' NOTE=' CA-DESCRIZIONE
               DELIMITED SIZE INTO HV-AUD-AFTER

      *----------------------------------------------------------------
      * INSERT AUDIT_LOG
      *----------------------------------------------------------------
           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID,
                    OPERATORE_USERID,
                    TRANSID_CICS,
                    TIPO_OPERAZIONE,
                    TABELLA_TARGET,
                    RECORD_ID,
                    BEFORE_VALUE,
                    AFTER_VALUE,
                    RETURN_CODE,
                    TERMINAL_ID)
               VALUES
                   (:HV-AUD-OPR-ID,
                    :HV-AUD-USERID,
                    'NBLK',
                    'BLOCCO/SBLOCCO CONTO',
                    'ACCOUNTS',
                    :HV-AUD-ACCT-ID,
                    :HV-AUD-BEFORE,
                    :HV-AUD-AFTER,
                    0,
                    :EIBTRMID)
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 4000-EXIT
           END-IF

      * INSERT transazione di sistema per tracciabilità movimenti
           EXEC SQL
               INSERT INTO NEXUSBANK.TRANSACTIONS
                   (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                    SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                    DATA_CONTABILE, DATA_VALUTA,
                    OPERATORE_ID, CANALE, STATO_TRAN)
               VALUES
                   (:HV-ACCT-ID,
                    CASE :HV-OPERAZIONE
                        WHEN 'BL' THEN 'BLK'
                        WHEN 'PG' THEN 'BLK'
                        WHEN 'SB' THEN 'UBK'
                        ELSE 'BLK'
                    END,
                    0.00, 'D',
                    :HV-ACCT-SALDO,
                    :HV-OPERAZIONE,
                    :CA-DESCRIZIONE,
                    CURRENT DATE, CURRENT DATE,
                    :HV-AUD-OPR-ID, '3270', 'OK')
           END-EXEC

      *----------------------------------------------------------------
      * SYNCPOINT — commit di tutto in una sola UoW:
      *   UPDATE ACCOUNTS + INSERT/UPDATE HOLDS + INSERT AUDIT
      *   + INSERT TRANSACTIONS
      *----------------------------------------------------------------
           EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Errore sistema. Operazione annullata. Riprovare.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 4000-EXIT
           END-IF

      * Successo — mostra conferma
           STRING 'Conto ' CA-IBAN ' -> stato '
                  HV-ACCT-STATO ' aggiornato con successo.'
               DELIMITED SIZE INTO NBLKMSG

           EXEC CICS SEND MAP('NBLKMAP ')
                          MAPSET('NBLKSET ')
                          DATAONLY FREEKB
           END-EXEC

           EXEC CICS RETURN TRANSID('NMNU')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       4000-EXIT. EXIT.

      *================================================================
      * PARAGRAFI DI SERVIZIO
      *================================================================
       9300-REINVIA-ERRORE.
           MOVE WS-MSG TO NBLKMSG
           EXEC CICS SEND MAP('NBLKMAP ')
                          MAPSET('NBLKSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           EXEC CICS RETURN TRANSID('NBLK')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE 'Errore database. Contattare supporto tecnico.'
               TO WS-MSG
           SET CA-ERRORE TO TRUE
           PERFORM 9300-REINVIA-ERRORE.
