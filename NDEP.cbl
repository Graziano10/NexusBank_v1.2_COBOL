      *================================================================
      * NDEP.CBL — NexusBank Deposito
      * TRANSID: NDEP
      * Funzione: accredita un importo su conto corrente.
      *
      * Logica DB2 nella stessa Unit of Work:
      *   1. SELECT conto (verifica stato attivo)
      *   2. UPDATE ACCOUNTS (saldo + saldo_disponibile)
      *   3. INSERT TRANSACTIONS (tipo=DEP, segno=A)
      *   4. INSERT AUDIT_LOG
      *   5. EXEC CICS SYNCPOINT
      *
      * Limite deposito contante sportello: EUR 999.999,99
      * Importi >= EUR 10.000: flag AML obbligatorio (D.Lgs 231/2007)
      * Flusso: 3 passi (mappa vuota → dati → conferma → esecuzione)
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NDEP.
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
       01 HV-SALDO                PIC S9(13)V99 COMP-3.
       01 HV-SALDO-IND            PIC S9(4)     COMP.
       01 HV-SALDO-DISP           PIC S9(13)V99 COMP-3.
       01 HV-STATO                PIC X(02).
       01 HV-VALUTA               PIC X(03).
       01 HV-CUST-NOME            PIC X(72).
       01 HV-IMPORTO              PIC S9(13)V99 COMP-3.
       01 HV-SALDO-DOPO           PIC S9(13)V99 COMP-3.
       01 HV-CAUSALE              PIC X(06).
       01 HV-DESCRIZ              PIC X(100).
       01 HV-OPR-ID               PIC S9(8)     COMP-3.
       01 HV-IBAN                 PIC X(27).

       01 WS-RESP                 PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN         PIC S9(4)     COMP.
       01 WS-MSG                  PIC X(79).
       01 WS-IMP-DSP              PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-SALDO-DSP            PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-SALDO-DOPO-DSP       PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-SOGLIA-AML           PIC S9(13)V99 COMP-3 VALUE 10000.00.
       01 WS-LIMITE-MAX           PIC S9(13)V99 COMP-3 VALUE 999999.99.
       01 WS-AML-FLAG             PIC X(01) VALUE 'N'.
          88 OPERAZ-AML-RICHIESTA      VALUE 'Y'.

       COPY NXCOMM.

       PROCEDURE DIVISION.

       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN
           IF EIBCALEN = ZERO
               MOVE LOW-VALUES       TO NX-COMMAREA
               MOVE 'NDEP'           TO CA-TRANSID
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
                       PERFORM 3000-ESEGUI-DEPOSITO
                   WHEN OTHER
                       SET CA-PRIMA-CHIAMATA TO TRUE
                       PERFORM 1000-INVIA-MAPPA-VUOTA
               END-EVALUATE
           END-IF
           STOP RUN.

       1000-INVIA-MAPPA-VUOTA.
           EXEC CICS SEND MAP('NDEPMAP ')
                          MAPSET('NDEPSET ')
                          MAPONLY ERASE FREEKB
                          RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND ABCODE('NDPA') END-EXEC
           END-IF
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NDEP')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-VALIDA-INPUT
      *================================================================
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
               WHEN DFHENTER
                   CONTINUE
               WHEN OTHER
                   MOVE 'Usare INVIO per continuare o PF3 per uscire.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NDEPMAP ')
                              MAPSET('NDEPSET ')
                              RESP(WS-RESP)
           END-EXEC

      * Valida IBAN
           IF NDEPIBAN = SPACES OR LOW-VALUES
               MOVE 'Inserire IBAN del conto.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Valida importo
           IF NDEPIMP = ZEROS
               MOVE 'Inserire importo del deposito.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF
           MOVE NDEPIMP TO HV-IMPORTO

           IF HV-IMPORTO <= ZERO
               MOVE 'Importo deve essere maggiore di zero.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

           IF HV-IMPORTO > WS-LIMITE-MAX
               MOVE 'Importo supera limite per singolo deposito.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Flag AML: importi >= 10.000 EUR richiedono segnalazione
           IF HV-IMPORTO >= WS-SOGLIA-AML
               SET OPERAZ-AML-RICHIESTA TO TRUE
           END-IF

           IF NDEPCAU = SPACES
               MOVE 'DEPCON' TO HV-CAUSALE
           ELSE
               MOVE NDEPCAU TO HV-CAUSALE
           END-IF
           MOVE NDEPDESC TO HV-DESCRIZ
           MOVE NDEPIBAN TO HV-IBAN

      * Leggi conto per verifica e anteprima
           PERFORM 4000-LEGGI-CONTO
           IF NOT CA-OK
               GO TO 2000-EXIT
           END-IF

      * Calcola saldo risultante e chiedi conferma
           COMPUTE HV-SALDO-DOPO = HV-SALDO + HV-IMPORTO

           MOVE HV-IMPORTO    TO WS-IMP-DSP
           MOVE HV-SALDO      TO WS-SALDO-DSP
           MOVE HV-SALDO-DOPO TO WS-SALDO-DOPO-DSP

           MOVE WS-IMP-DSP       TO NDEPIMP
           MOVE WS-SALDO-DSP     TO NDEPSALD
           MOVE WS-SALDO-DOPO-DSP TO NDEPDOPO
           MOVE HV-CUST-NOME     TO NDEPNOME

           IF OPERAZ-AML-RICHIESTA
               MOVE '*** ATTENZIONE: importo >= EUR 10.000. Segnalazione AML obbligatoria. ***'
                   TO NDEPMSG
           ELSE
               MOVE 'Confermare con INVIO, annullare con PF3.'
                   TO NDEPMSG
           END-IF

           EXEC CICS SEND MAP('NDEPMAP ')
                          MAPSET('NDEPSET ')
                          DATAONLY FREEKB
           END-EXEC

           MOVE HV-IMPORTO TO CA-IMPORTO
           MOVE HV-CAUSALE TO CA-CAUSALE
           MOVE HV-DESCRIZ TO CA-DESCRIZIONE
           MOVE HV-IBAN    TO CA-IBAN
           MOVE HV-ACCT-ID TO CA-ACCT-ID
           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NDEP')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-ESEGUI-DEPOSITO
      *================================================================
       3000-ESEGUI-DEPOSITO.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-VUOTA
                   GO TO 3000-EXIT
               WHEN DFHENTER
                   CONTINUE
               WHEN OTHER
                   MOVE 'Usare INVIO per confermare o PF3 per annullare.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 3000-EXIT
           END-EVALUATE

           MOVE CA-ACCT-ID    TO HV-ACCT-ID
           MOVE CA-IMPORTO    TO HV-IMPORTO
           MOVE CA-OPR-ID     TO HV-OPR-ID

      *----------------------------------------------------------------
      * FIX: acquisizione lock esclusivo con SELECT FOR UPDATE
      * prima di modificare il saldo.
      *
      * Motivazione: senza FOR UPDATE, due depositi simultanei sullo
      * stesso conto eseguono entrambi SELECT (leggono lo stesso saldo
      * corrente), poi entrambi eseguono UPDATE con SALDO + importo.
      * Il secondo UPDATE sovrascrive il primo: uno dei due depositi
      * viene perso silenziosamente. Con FOR UPDATE il secondo task
      * si mette in attesa fino al SYNCPOINT del primo, garantendo
      * la serializzazione e la correttezza del saldo finale.
      *
      * Nota: il deposito non verifica il saldo disponibile (è un
      * accredito, non un addebito) ma verifica comunque lo stato
      * del conto al momento del lock per evitare accrediti su conti
      * che potrebbero essere stati bloccati tra la visualizzazione
      * dell'anteprima e la conferma dell'operatore.
      *----------------------------------------------------------------
           EXEC SQL
               SELECT SALDO,
                      SALDO_DISPONIBILE,
                      STATO_CONTO
               INTO   :HV-SALDO,
                      :HV-SALDO-DISP,
                      :HV-STATO
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  ACCOUNT_ID = :HV-ACCT-ID
               FOR UPDATE OF SALDO, SALDO_DISPONIBILE
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   CONTINUE
               WHEN +100
                   EXEC SQL ROLLBACK END-EXEC
                   MOVE 'Conto non trovato. Operazione annullata.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 3000-EXIT
               WHEN OTHER
                   EXEC SQL ROLLBACK END-EXEC
                   PERFORM 9400-ERRORE-DB2
                   GO TO 3000-EXIT
           END-EVALUATE

      * Ri-verifica stato conto con lock acquisito
      * (potrebbe essere cambiato tra l'anteprima e la conferma)
           IF HV-STATO NOT = 'AT'
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Conto bloccato nel frattempo. Operazione annullata.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

      * UPDATE saldo — ora sicuro: lock acquisito, stato verificato
           EXEC SQL
               UPDATE NEXUSBANK.ACCOUNTS
               SET    SALDO              = SALDO + :HV-IMPORTO,
                      SALDO_DISPONIBILE  = SALDO_DISPONIBILE + :HV-IMPORTO,
                      DATA_ULT_MOVIMENTO = CURRENT DATE,
                      DATA_MODIFICA      = CURRENT TIMESTAMP
               WHERE  ACCOUNT_ID  = :HV-ACCT-ID
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 3000-EXIT
           END-IF

      * Calcola saldo post-operazione per il record transazione
           COMPUTE HV-SALDO-DOPO = HV-SALDO + HV-IMPORTO

      * INSERT movimento
           MOVE CA-CAUSALE     TO HV-CAUSALE
           MOVE CA-DESCRIZIONE TO HV-DESCRIZ

           EXEC SQL
               INSERT INTO NEXUSBANK.TRANSACTIONS
                   (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
                    SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
                    DATA_CONTABILE, DATA_VALUTA,
                    OPERATORE_ID, CANALE, STATO_TRAN)
               VALUES
                   (:HV-ACCT-ID, 'DEP', :HV-IMPORTO, 'A',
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

      * INSERT AUDIT
           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID, OPERATORE_USERID, TRANSID_CICS,
                    TIPO_OPERAZIONE, TABELLA_TARGET, RECORD_ID,
                    RETURN_CODE, TERMINAL_ID)
               VALUES
                   (:HV-OPR-ID, :CA-OPR-USERID, 'NDEP',
                    'DEPOSITO', 'ACCOUNTS', :HV-ACCT-ID,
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
           STRING 'Deposito di EUR ' DELIMITED SIZE
                  WS-IMP-DSP DELIMITED SIZE
                  ' registrato con successo.' DELIMITED SIZE
               INTO NDEPMSG

           EXEC CICS SEND MAP('NDEPMAP ')
                          MAPSET('NDEPSET ')
                          DATAONLY FREEKB
           END-EXEC

           EXEC CICS RETURN TRANSID('NMNU')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       3000-EXIT. EXIT.

      *================================================================
      * 4000-LEGGI-CONTO
      *================================================================
       4000-LEGGI-CONTO.
           EXEC SQL
               SELECT A.ACCOUNT_ID,
                      A.SALDO,
                      A.SALDO_DISPONIBILE,
                      A.STATO_CONTO,
                      A.VALUTA,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE)
               INTO   :HV-ACCT-ID,
                      :HV-SALDO :HV-SALDO-IND,
                      :HV-SALDO-DISP,
                      :HV-STATO,
                      :HV-VALUTA,
                      :HV-CUST-NOME
               FROM   NEXUSBANK.ACCOUNTS A
               JOIN   NEXUSBANK.CUSTOMERS C
                   ON A.CUSTOMER_ID = C.CUSTOMER_ID
               WHERE  A.IBAN = :HV-IBAN
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   IF HV-STATO NOT = 'AT'
                       MOVE 'Conto non attivo — operazione non consentita.'
                           TO WS-MSG
                       SET CA-ACCT-BLOCCATO TO TRUE
                       PERFORM 9300-REINVIA-ERRORE
                   ELSE
                       SET CA-OK TO TRUE
                   END-IF
               WHEN +100
                   MOVE 'IBAN non trovato.' TO WS-MSG
                   SET CA-NOT-FOUND TO TRUE
                   PERFORM 9300-REINVIA-ERRORE
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
           END-EVALUATE.

       9300-REINVIA-ERRORE.
           MOVE WS-MSG TO NDEPMSG
           EXEC CICS SEND MAP('NDEPMAP ')
                          MAPSET('NDEPSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NDEP')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE 'Errore database. Contattare supporto.' TO WS-MSG
           SET CA-ERRORE TO TRUE
           PERFORM 9300-REINVIA-ERRORE.
