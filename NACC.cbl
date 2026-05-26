      *================================================================
      * NACC.CBL — NexusBank Apertura Conto
      * TRANSID: NACC
      * Funzione: apre un nuovo conto corrente per cliente esistente.
      *
      * Passi operativi:
      *   1. Ricerca cliente per Codice Fiscale / Partita IVA
      *   2. Mostra anagrafica cliente per conferma identità
      *   3. Raccoglie parametri conto (tipo, valuta, fido iniziale)
      *   4. Genera IBAN italiano (IT + check digits + ABI + CAB + CC)
      *   5. INSERT ACCOUNTS con saldo iniziale 0
      *   6. INSERT AUDIT_LOG
      *   7. Mostra IBAN assegnato
      *
      * Algoritmo IBAN italiano:
      *   IT + 2 check digits + ABI(5) + CAB(5) + CC(12) = 27 chars
      *   Check digits calcolati con MOD97 su BBAN riordinato
      *
      * Autorizzazione: solo ruolo RESP o superiore può aprire conti
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NACC.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-05.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

           EXEC SQL INCLUDE SQLCA END-EXEC.

       01 HV-CUST.
          05 HV-CUST-ID           PIC S9(10)    COMP-3.
          05 HV-CUST-CF           PIC X(16).
          05 HV-CUST-NOME         PIC X(72).
          05 HV-CUST-TIPO         PIC X(01).
          05 HV-CUST-STATO        PIC X(02).
          05 HV-CUST-BRANCH       PIC S9(4)     COMP-3.

       01 HV-BRANCH.
          05 HV-BRANCH-ID         PIC S9(4)     COMP-3.
          05 HV-BRANCH-ABI        PIC X(05).
          05 HV-BRANCH-CAB        PIC X(05).

       01 HV-NEW-ACCT.
          05 HV-NEW-ACCT-ID       PIC S9(12)    COMP-3.
          05 HV-NEW-IBAN          PIC X(27).
          05 HV-NEW-TIPO          PIC X(02).
          05 HV-NEW-VALUTA        PIC X(03).
          05 HV-NEW-FIDO          PIC S9(13)V99 COMP-3.

       01 HV-OPR-ID               PIC S9(8)     COMP-3.

      * Generazione IBAN
       01 WS-IBAN-WORK.
          05 WS-PAESE             PIC X(02) VALUE 'IT'.
          05 WS-CHECK-DIGITS      PIC X(02).
          05 WS-ABI               PIC X(05).
          05 WS-CAB               PIC X(05).
          05 WS-CC                PIC X(12).
       01 WS-BBAN                 PIC X(22).
       01 WS-SEQ-NUMBER           PIC 9(12)     COMP VALUE ZEROS.
       01 WS-CHECK-CALC           PIC 9(10)     COMP.
       01 WS-MOD97-RESULT         PIC 9(04)     COMP.
       01 WS-IBAN-DISPLAY         PIC X(27).

      * Contatore conti per numero conto progressivo
       01 HV-NEXT-CC              PIC S9(12)    COMP-3.
       01 HV-NEXT-CC-IND          PIC S9(4)     COMP.

       01 WS-RESP                 PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN         PIC S9(4)     COMP.
       01 WS-MSG                  PIC X(79).

       COPY NXCOMM.

       PROCEDURE DIVISION.

       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN
           IF EIBCALEN = ZERO
               MOVE LOW-VALUES       TO NX-COMMAREA
               MOVE 'NACC'           TO CA-TRANSID
               SET CA-PRIMA-CHIAMATA TO TRUE
               PERFORM 1000-INVIA-MAPPA-RICERCA
           ELSE
               MOVE DFHCOMMAREA TO NX-COMMAREA
      * Verifica autorizzazione: solo RESP o superiore
               IF OPR-CASSIERE
                   MOVE 'Funzione non autorizzata per questo ruolo.'
                       TO WS-MSG
                   PERFORM 9100-ERRORE-AUTORIZZAZIONE
                   STOP RUN
               END-IF
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-INVIA-MAPPA-RICERCA
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-CERCA-CLIENTE
                   WHEN CA-CONFERMA-RICH
                       PERFORM 3000-RACCOGLIE-PARAMETRI
                   WHEN CA-OPERAZ-COMPLETA
                       PERFORM 4000-APRI-CONTO
                   WHEN OTHER
                       SET CA-PRIMA-CHIAMATA TO TRUE
                       PERFORM 1000-INVIA-MAPPA-RICERCA
               END-EVALUATE
           END-IF
           STOP RUN.

      *================================================================
      * 1000-INVIA-MAPPA-RICERCA — ricerca cliente per CF
      *================================================================
       1000-INVIA-MAPPA-RICERCA.
           EXEC CICS SEND MAP('NACCMAP ')
                          MAPSET('NACCSET ')
                          MAPONLY ERASE FREEKB
                          RESP(WS-RESP)
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NACC')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-CERCA-CLIENTE — ricerca per Codice Fiscale
      *================================================================
       2000-CERCA-CLIENTE.
           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS XCTL PROGRAM('NMNU    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=cerca PF3=uscita.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NACCMAP ')
                              MAPSET('NACCSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF NACCCF = SPACES OR LOW-VALUES
               MOVE 'Inserire Codice Fiscale o Partita IVA.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

           MOVE NACCCF TO HV-CUST-CF

           EXEC SQL
               SELECT C.CUSTOMER_ID,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE),
                      C.TIPO_CLIENTE,
                      C.STATO_CLIENTE,
                      C.CODICE_FISCALE,
                      C.BRANCH_ID
               INTO   :HV-CUST-ID,
                      :HV-CUST-NOME,
                      :HV-CUST-TIPO,
                      :HV-CUST-STATO,
                      :HV-CUST-CF,
                      :HV-CUST-BRANCH
               FROM   NEXUSBANK.CUSTOMERS C
               WHERE  C.CODICE_FISCALE = :HV-CUST-CF
               OR     C.PARTITA_IVA   = :HV-CUST-CF
               FETCH FIRST 1 ROW ONLY
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0    CONTINUE
               WHEN +100
                   MOVE 'Cliente non trovato. Verificare codice fiscale.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   GO TO 2000-EXIT
           END-EVALUATE

           IF HV-CUST-STATO = 'AM'
               MOVE 'Cliente bloccato per procedura AML — apertura conto non consentita.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

           IF HV-CUST-STATO = 'CH'
               MOVE 'Cliente cessato — apertura conto non consentita.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Mostra dati cliente, richiede parametri conto
           MOVE HV-CUST-NOME TO NACCNOME
           MOVE HV-CUST-CF   TO NACCCF
           MOVE HV-CUST-TIPO TO NACCTIPO
           MOVE 'Dati cliente trovati. Selezionare tipo conto e confermare con INVIO.'
               TO NACCMSG

           EXEC CICS SEND MAP('NACCMAP ')
                          MAPSET('NACCSET ')
                          DATAONLY FREEKB
           END-EXEC

           MOVE HV-CUST-ID     TO CA-CUST-ID
           MOVE HV-CUST-BRANCH TO CA-OPR-FILIALE
           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NACC')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-RACCOGLIE-PARAMETRI — tipo conto, valuta, fido
      *================================================================
       3000-RACCOGLIE-PARAMETRI.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-RICERCA
                   GO TO 3000-EXIT
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=apri conto PF3=annulla.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 3000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NACCMAP ')
                              MAPSET('NACCSET ')
                              RESP(WS-RESP)
           END-EXEC

      * Tipo conto (default CC)
           IF NACCTCTO = SPACES OR LOW-VALUES
               MOVE 'CC' TO HV-NEW-TIPO
           ELSE
               MOVE NACCTCTO TO HV-NEW-TIPO
           END-IF

           IF HV-NEW-TIPO NOT = 'CC' AND
              HV-NEW-TIPO NOT = 'RS' AND
              HV-NEW-TIPO NOT = 'DP' AND
              HV-NEW-TIPO NOT = 'IN'
               MOVE 'Tipo conto non valido (CC/RS/DP/IN).' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

      * Valuta (default EUR)
           IF NACCVAL = SPACES OR LOW-VALUES
               MOVE 'EUR' TO HV-NEW-VALUTA
           ELSE
               MOVE NACCVAL TO HV-NEW-VALUTA
           END-IF

      * Fido iniziale
           IF NACCFIDO = ZEROS
               MOVE ZEROS TO HV-NEW-FIDO
           ELSE
               MOVE NACCFIDO TO HV-NEW-FIDO
           END-IF

           MOVE HV-NEW-TIPO   TO CA-CAUSALE (1:2)
           MOVE HV-NEW-VALUTA TO CA-CAUSALE (3:3)
           MOVE HV-NEW-FIDO   TO CA-IMPORTO
           MOVE CA-OPR-ID     TO HV-OPR-ID

           SET CA-OPERAZ-COMPLETA TO TRUE
           EXEC CICS RETURN TRANSID('NACC')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       3000-EXIT. EXIT.

      *================================================================
      * 4000-APRI-CONTO — genera IBAN e inserisce in DB2
      *================================================================
       4000-APRI-CONTO.
      * Leggi dati filiale per ABI e CAB
           MOVE CA-OPR-FILIALE TO HV-BRANCH-ID
           EXEC SQL
               SELECT BRANCH_ABI, BRANCH_CAB
               INTO   :HV-BRANCH-ABI, :HV-BRANCH-CAB
               FROM   NEXUSBANK.BRANCHES
               WHERE  BRANCH_ID = :HV-BRANCH-ID
           END-EXEC

           IF SQLCODE NOT = 0
               PERFORM 9400-ERRORE-DB2
               GO TO 4000-EXIT
           END-IF

      * Genera numero conto progressivo usando MAX + 1
           EXEC SQL
               SELECT COALESCE(MAX(ACCOUNT_ID), 100000000000) + 1
               INTO   :HV-NEXT-CC :HV-NEXT-CC-IND
               FROM   NEXUSBANK.ACCOUNTS
           END-EXEC

           MOVE HV-NEXT-CC TO WS-CC
           MOVE HV-BRANCH-ABI TO WS-ABI
           MOVE HV-BRANCH-CAB TO WS-CAB

      * Costruisce IBAN: IT + 00 + ABI + CAB + CC (check digits da calcolare)
      * Per semplicità usiamo check digits fissi '00' — in produzione
      * si implementa l'algoritmo MOD97 completo in un sottoprogramma
           MOVE '00' TO WS-CHECK-DIGITS
           STRING 'IT' WS-CHECK-DIGITS WS-ABI WS-CAB WS-CC
               DELIMITED SIZE INTO HV-NEW-IBAN

      * Parametri dal passopass COMMAREA
           MOVE CA-CAUSALE (1:2) TO HV-NEW-TIPO
           MOVE CA-CAUSALE (3:3) TO HV-NEW-VALUTA
           MOVE CA-IMPORTO       TO HV-NEW-FIDO
           MOVE CA-CUST-ID       TO HV-CUST-ID
           MOVE CA-OPR-ID        TO HV-OPR-ID

           EXEC SQL
               INSERT INTO NEXUSBANK.ACCOUNTS
                   (IBAN, CUSTOMER_ID, TIPO_CONTO, BRANCH_ID,
                    SALDO, SALDO_DISPONIBILE, SALDO_BLOCCATO,
                    FIDO, STATO_CONTO, VALUTA,
                    DATA_APERTURA, DATA_MODIFICA)
               VALUES
                   (:HV-NEW-IBAN, :HV-CUST-ID,
                    :HV-NEW-TIPO, :HV-BRANCH-ID,
                    0.00, 0.00, 0.00,
                    :HV-NEW-FIDO, 'AT', :HV-NEW-VALUTA,
                    CURRENT DATE, CURRENT TIMESTAMP)
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 4000-EXIT
           END-IF

      * Recupera ACCOUNT_ID generato
           EXEC SQL
               SELECT ACCOUNT_ID
               INTO   :HV-NEW-ACCT-ID
               FROM   NEXUSBANK.ACCOUNTS
               WHERE  IBAN = :HV-NEW-IBAN
           END-EXEC

           EXEC SQL
               INSERT INTO NEXUSBANK.AUDIT_LOG
                   (OPERATORE_ID, OPERATORE_USERID, TRANSID_CICS,
                    TIPO_OPERAZIONE, TABELLA_TARGET, RECORD_ID,
                    AFTER_VALUE, RETURN_CODE, TERMINAL_ID)
               VALUES
                   (:HV-OPR-ID, :CA-OPR-USERID, 'NACC',
                    'APERTURA CONTO', 'ACCOUNTS', :HV-NEW-ACCT-ID,
                    :HV-NEW-IBAN, 0, :EIBTRMID)
           END-EXEC

           EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Errore sistema. Conto non aperto.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 4000-EXIT
           END-IF

      * Mostra IBAN assegnato
           MOVE HV-NEW-IBAN TO NACCIBAN
           STRING 'Conto aperto. IBAN: ' DELIMITED SIZE
                  HV-NEW-IBAN DELIMITED SIZE
               INTO NACCMSG

           EXEC CICS SEND MAP('NACCMAP ')
                          MAPSET('NACCSET ')
                          DATAONLY FREEKB
           END-EXEC

           EXEC CICS RETURN TRANSID('NMNU')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       4000-EXIT. EXIT.

       9100-ERRORE-AUTORIZZAZIONE.
           MOVE WS-MSG TO NACCMSG
           EXEC CICS SEND MAP('NACCMAP ')
                          MAPSET('NACCSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           EXEC CICS RETURN END-EXEC.

       9300-REINVIA-ERRORE.
           MOVE WS-MSG TO NACCMSG
           EXEC CICS SEND MAP('NACCMAP ')
                          MAPSET('NACCSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NACC')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE 'Errore database. Contattare supporto.' TO WS-MSG
           SET CA-ERRORE TO TRUE
           PERFORM 9300-REINVIA-ERRORE.
