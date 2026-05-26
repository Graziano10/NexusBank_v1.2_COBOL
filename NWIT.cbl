      *================================================================
      * NWIT.CBL — NexusBank Prelievo (Withdrawal)
      * TRANSID: NWIT
      * Funzione: addebita un importo su conto corrente.
      *
      * Regole di business:
      *   - Controlla saldo disponibile + fido concesso
      *   - Verifica stato conto (AT obbligatorio)
      *   - Limite prelievo singolo per ruolo operatore
      *   - Lock FOR UPDATE prima dell'addebito (no race condition)
      *   - Saldo disponibile = saldo - blocchi attivi (HOLDS)
      *
      * Logica DB2 (unica UoW):
      *   1. SELECT ... FOR UPDATE (lock pessimistico)
      *   2. Verifica saldo disponibile vs (importo + fido)
      *   3. UPDATE ACCOUNTS
      *   4. INSERT TRANSACTIONS (tipo=WIT, segno=D)
      *   5. INSERT AUDIT_LOG
      *   6. SYNCPOINT
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NWIT.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-05.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

           EXEC SQL INCLUDE SQLCA END-EXEC.

       01 HV-ACCT-ID              PIC S9(12)    COMP-3.
       01 HV-IBAN                 PIC X(27).
       01 HV-SALDO                PIC S9(13)V99 COMP-3.
       01 HV-SALDO-IND            PIC S9(4)     COMP.
       01 HV-SALDO-DISP           PIC S9(13)V99 COMP-3.
       01 HV-FIDO                 PIC S9(13)V99 COMP-3.
       01 HV-STATO                PIC X(02).
       01 HV-VALUTA               PIC X(03).
       01 HV-CUST-NOME            PIC X(72).
       01 HV-IMPORTO              PIC S9(13)V99 COMP-3.
       01 HV-SALDO-DOPO           PIC S9(13)V99 COMP-3.
       01 HV-CAUSALE              PIC X(06).
       01 HV-DESCRIZ              PIC X(100).
       01 HV-OPR-ID               PIC S9(8)     COMP-3.

      * Calcolo disponibilità reale: saldo + fido
       01 WS-DISPONIBILITA-REALE  PIC S9(13)V99 COMP-3.
       01 WS-RESP                 PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN         PIC S9(4)     COMP.
       01 WS-MSG                  PIC X(79).
       01 WS-IMP-DSP              PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-SALDO-DSP            PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-DISP-DSP             PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-SALDO-DOPO-DSP       PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-LIM-CASS             PIC S9(13)V99 COMP-3 VALUE 2500.00.
       01 WS-LIM-RESP             PIC S9(13)V99 COMP-3 VALUE 20000.00.

       COPY NXCOMM.

       PROCEDURE DIVISION.

       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN
           IF EIBCALEN = ZERO
               MOVE LOW-VALUES       TO NX-COMMAREA
               MOVE 'NWIT'           TO CA-TRANSID
               SET CA-PRIMA-CHIAMATA TO TRUE
               PERFORM 1000-INVIA-MAPPA-VUOTA
           ELSE
               MOVE DFHCOMMAREA TO NX-COMMAREA
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-INVIA-MAPPA-VUOTA
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-VALIDA-INPUT
                   WHEN CA-CONFERMA-RICH
                       PERFORM 3000-ESEGUI-PRELIEVO
                   WHEN OTHER
                       SET CA-PRIMA-CHIAMATA TO TRUE
                       PERFORM 1000-INVIA-MAPPA-VUOTA
               END-EVALUATE
           END-IF
           STOP RUN.

       1000-INVIA-MAPPA-VUOTA.
           EXEC CICS SEND MAP('NWITMAP ')
                          MAPSET('NWITSET ')
                          MAPONLY ERASE FREEKB
                          RESP(WS-RESP)
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NWIT')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-VALIDA-INPUT.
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
                   MOVE 'INVIO=continua PF3=uscita.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NWITMAP ')
                              MAPSET('NWITSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF NWITIBAN = SPACES OR LOW-VALUES
               MOVE 'Inserire IBAN del conto.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF
           MOVE NWITIBAN TO HV-IBAN

           IF NWITIMP = ZEROS
               MOVE 'Inserire importo del prelievo.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF
           MOVE NWITIMP TO HV-IMPORTO

           IF HV-IMPORTO <= ZERO
               MOVE 'Importo deve essere maggiore di zero.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Controlla limite per ruolo
           EVALUATE TRUE
               WHEN OPR-CASSIERE
                   IF HV-IMPORTO > WS-LIM-CASS
                       MOVE 'Importo supera limite cassiere (EUR 2.500).'
                           TO WS-MSG
                       PERFORM 9300-REINVIA-ERRORE
                       GO TO 2000-EXIT
                   END-IF
               WHEN OPR-RESPONSABILE
                   IF HV-IMPORTO > WS-LIM-RESP
                       MOVE 'Importo supera limite responsabile (EUR 20.000).'
                           TO WS-MSG
                       PERFORM 9300-REINVIA-ERRORE
                       GO TO 2000-EXIT
                   END-IF
           END-EVALUATE

           IF NWITCAU = SPACES
               MOVE 'PRELIN' TO HV-CAUSALE
           ELSE
               MOVE NWITCAU TO HV-CAUSALE
           END-IF
           MOVE NWITDESC TO HV-DESCRIZ

      * Leggi conto per anteprima (senza lock — lo acquisiremo in 3000)
           EXEC SQL
               SELECT A.ACCOUNT_ID,
                      A.SALDO,
                      A.SALDO_DISPONIBILE,
                      A.FIDO,
                      A.STATO_CONTO,
                      A.VALUTA,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE)
               INTO   :HV-ACCT-ID,
                      :HV-SALDO :HV-SALDO-IND,
                      :HV-SALDO-DISP,
                      :HV-FIDO,
                      :HV-STATO,
                      :HV-VALUTA,
                      :HV-CUST-NOME
               FROM   NEXUSBANK.ACCOUNTS A
               JOIN   NEXUSBANK.CUSTOMERS C
                   ON A.CUSTOMER_ID = C.CUSTOMER_ID
               WHERE  A.IBAN = :HV-IBAN
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0    CONTINUE
               WHEN +100
                   MOVE 'IBAN non trovato.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   GO TO 2000-EXIT
           END-EVALUATE

           IF HV-STATO NOT = 'AT'
               MOVE 'Conto non attivo. Prelievo non consentito.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Calcola disponibilità reale (saldo disponibile + fido)
           COMPUTE WS-DISPONIBILITA-REALE = HV-SALDO-DISP + HV-FIDO

           IF HV-IMPORTO > WS-DISPONIBILITA-REALE
               MOVE 'Saldo disponibile insufficiente per questo prelievo.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

           COMPUTE HV-SALDO-DOPO = HV-SALDO - HV-IMPORTO

           MOVE HV-IMPORTO    TO WS-IMP-DSP
           MOVE HV-SALDO      TO WS-SALDO-DSP
           MOVE HV-SALDO-DISP TO WS-DISP-DSP
           MOVE HV-SALDO-DOPO TO WS-SALDO-DOPO-DSP

           MOVE WS-IMP-DSP       TO NWITIMP
           MOVE WS-SALDO-DSP     TO NWITSALD
           MOVE WS-DISP-DSP      TO NWITDISP
           MOVE WS-SALDO-DOPO-DSP TO NWITDOPO
           MOVE HV-CUST-NOME     TO NWITNOME
           MOVE 'Confermare con INVIO. PF3 per annullare.'
               TO NWITMSG

           EXEC CICS SEND MAP('NWITMAP ')
                          MAPSET('NWITSET ')
                          DATAONLY FREEKB
           END-EXEC

           MOVE HV-IMPORTO TO CA-IMPORTO
           MOVE HV-CAUSALE TO CA-CAUSALE
           MOVE HV-DESCRIZ TO CA-DESCRIZIONE
           MOVE HV-IBAN    TO CA-IBAN
           MOVE HV-ACCT-ID TO CA-ACCT-ID
           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NWIT')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-ESEGUI-PRELIEVO — con lock FOR UPDATE
      *================================================================
       3000-ESEGUI-PRELIEVO.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-VUOTA
                   GO TO 3000-EXIT
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=conferma PF3=annulla.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 3000-EXIT
           END-EVALUATE

           MOVE CA-ACCT-ID TO HV-ACCT-ID
           MOVE CA-IMPORTO TO HV-IMPORTO
           MOVE CA-OPR-ID  TO HV-OPR-ID

      * Lock esclusivo — rileggi con FOR UPDATE
           EXEC SQL
               SELECT SALDO_DISPONIBILE, FIDO, STATO_CONTO
               INTO   :HV-SALDO-DISP,
                      :HV-FIDO,
                      :HV-STATO
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
               FOR UPDATE OF SALDO, SALDO_DISPONIBILE
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 3000-EXIT
           END-IF

           IF HV-STATO NOT = 'AT'
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Conto bloccato nel frattempo. Operazione annullata.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

           COMPUTE WS-DISPONIBILITA-REALE = HV-SALDO-DISP + HV-FIDO
           IF HV-IMPORTO > WS-DISPONIBILITA-REALE
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Saldo insufficiente. Operazione annullata.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

           EXEC SQL
               UPDATE NEXUSBANK.ACCOUNTS
               SET    SALDO             = SALDO - :HV-IMPORTO,
                      SALDO_DISPONIBILE = SALDO_DISPONIBILE - :HV-IMPORTO,
                      DATA_ULT_MOVIMENTO = CURRENT DATE,
                      DATA_MODIFICA      = CURRENT TIMESTAMP
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 3000-EXIT
           END-IF

           EXEC SQL
               SELECT SALDO INTO :HV-SALDO-DOPO
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
           END-EXEC

           MOVE CA-CAUSALE     TO HV-CAUSALE
           MOVE CA-DESCRIZIONE TO HV-DESCRIZ

           EXEC SQL
               INSERT INTO NEXUSBANK.TRANSACTIONS
                   (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                    SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                    DATA_CONTABILE, DATA_VALUTA,
                    OPERATORE_ID, CANALE, STATO_TRAN)
               VALUES
                   (:HV-ACCT-ID, 'WIT', :HV-IMPORTO, 'D',
                    :HV-SALDO-DOPO,
                    :HV-CAUSALE, :HV-DESCRIZ,
                    CURRENT DATE, CURRENT DATE,
                    :HV-OPR-ID, '3270', 'OK')
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 3000-EXIT
           END-IF

           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID, OPERATORE_USERID, TRANSID_CICS,
                    TIPO_OPERAZIONE, TABELLA_TARGET, RECORD_ID,
                    RETURN_CODE, TERMINAL_ID)
               VALUES
                   (:HV-OPR-ID, :CA-OPR-USERID, 'NWIT',
                    'PRELIEVO', 'ACCOUNTS', :HV-ACCT-ID,
                    0, :EIBTRMID)
           END-EXEC

           EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Errore sistema. Operazione annullata.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

           MOVE CA-IMPORTO TO WS-IMP-DSP
           STRING 'Prelievo di EUR ' DELIMITED SIZE
                  WS-IMP-DSP DELIMITED SIZE
                  ' eseguito con successo.' DELIMITED SIZE
               INTO NWITMSG

           EXEC CICS SEND MAP('NWITMAP ')
                          MAPSET('NWITSET ')
                          DATAONLY FREEKB
           END-EXEC

           EXEC CICS RETURN TRANSID('NMNU')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       3000-EXIT. EXIT.

       9300-REINVIA-ERRORE.
           MOVE WS-MSG TO NWITMSG
           EXEC CICS SEND MAP('NWITMAP ')
                          MAPSET('NWITSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NWIT')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE 'Errore database. Contattare supporto.' TO WS-MSG
           SET CA-ERRORE TO TRUE
           PERFORM 9300-REINVIA-ERRORE.
