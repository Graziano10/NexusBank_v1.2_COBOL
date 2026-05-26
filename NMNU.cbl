      *================================================================
      * NMNU.CBL — NexusBank Menu Principale
      * TRANSID: NMNU
      * Funzione: hub centrale del sistema CICS NexusBank.
      *           Gestisce autenticazione operatore e navigazione.
      *
      * Flusso:
      *   Prima chiamata (EIBCALEN=0):
      *     → Schermata di login (RACF userid + password)
      *   Dopo login verificato:
      *     → Menu principale con selezione funzione
      *   Selezione funzione:
      *     → EXEC CICS XCTL al programma corrispondente
      *
      * Autenticazione:
      *   CICS su z/OS delega a IBM RACF tramite External Security
      *   Manager (ESM). Il programma verifica che l'operatore esista
      *   in NEXUSBANK.OPERATORS e che il RACF_USERID corrisponda.
      *   La password non transita in COBOL: RACF la gestisce prima
      *   che il task venga avviato (signon CICS).
      *   Qui facciamo solo la verifica DB2 del profilo operatore.
      *
      * Funzioni disponibili:
      *   1 = NEXS  Consulta saldo
      *   2 = NDEP  Deposito
      *   3 = NWIT  Prelievo
      *   4 = NBON  Bonifico
      *   5 = NSTM  Estratto conto
      *   6 = NACC      Apertura conto (solo RESP+)
      *   7 = NMOD-CUST Modifica anagrafica cliente (solo RESP+)
      *   8 = NBLK-ACCT Blocco/sblocco conto (solo RESP+)
      *   9 = Fine sessione
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NMNU.
       AUTHOR.        NEXUSBANK-COBOL-TEAM.
       DATE-WRITTEN.  2026-05-05.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-Z16.
       OBJECT-COMPUTER. IBM-Z16.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

           EXEC SQL INCLUDE SQLCA END-EXEC.

      *----------------------------------------------------------------
      * Host variables operatore
      *----------------------------------------------------------------
       01 HV-OPR.
          05 HV-OPR-ID              PIC S9(8)     COMP-3.
          05 HV-OPR-RACF-UID        PIC X(08).
          05 HV-OPR-COGNOME         PIC X(40).
          05 HV-OPR-NOME            PIC X(30).
          05 HV-OPR-RUOLO           PIC X(04).
          05 HV-OPR-BRANCH-ID       PIC S9(4)     COMP-3.
          05 HV-OPR-LIMITE          PIC S9(13)V99 COMP-3.
          05 HV-OPR-STATO           PIC X(02).
          05 HV-OPR-BRANCH-NAME     PIC X(60).

       COPY NXCOMM.

       01 WS-RESP                   PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN           PIC S9(4)     COMP.
       01 WS-MSG                    PIC X(79).
       01 WS-SELEZIONE              PIC X(01).
       01 WS-EIBUSER-WORK           PIC X(08).
       01 WS-ORA-LOGIN              PIC X(26).
       01 WS-DATA-LOGIN             PIC X(10).
       01 WS-NOME-COMPLETO          PIC X(72).

       PROCEDURE DIVISION.

       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN

           IF EIBCALEN = ZERO
      * Prima chiamata — verifica identità operatore via DB2
               MOVE LOW-VALUES         TO NX-COMMAREA
               MOVE 'NMNU'             TO CA-TRANSID
               PERFORM 1000-AUTENTICA-OPERATORE
           ELSE
               MOVE DFHCOMMAREA TO NX-COMMAREA
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-AUTENTICA-OPERATORE
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-GESTISCI-SELEZIONE
                   WHEN OTHER
                       PERFORM 2000-GESTISCI-SELEZIONE
               END-EVALUATE
           END-IF
           STOP RUN.

      *================================================================
      * 1000-AUTENTICA-OPERATORE
      * Legge il RACF userid dall'EIB (EIBTASKN / EIBOPER) e
      * verifica il profilo operatore in NEXUSBANK.OPERATORS.
      * CICS ha già autenticato la password via RACF prima di qui.
      *================================================================
       1000-AUTENTICA-OPERATORE.
      * Recupera RACF userid dal campo EIBTRMID / task environment
      * In CICS il campo EIBTASKN identifica il task corrente.
      * Per l'operatore usiamo EXEC CICS ASSIGN USERID.
           EXEC CICS ASSIGN USERID(WS-EIBUSER-WORK)
                            RESP(WS-RESP)
           END-EXEC 

           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE LOW-VALUES TO WS-EIBUSER-WORK
           END-IF

           IF WS-EIBUSER-WORK = SPACES OR LOW-VALUES
               MOVE 'Sessione non valida. Ripetere il signon CICS.'
                   TO WS-MSG
               PERFORM 9100-INVIA-MSG-E-TERMINA
               GO TO 1000-EXIT
           END-IF

           MOVE WS-EIBUSER-WORK TO HV-OPR-RACF-UID

           EXEC SQL
               SELECT O.OPERATOR_ID,
                      O.RACF_USERID,
                      O.COGNOME,
                      O.NOME,
                      O.RUOLO,
                      O.BRANCH_ID,
                      O.LIMITE_IMPORTO,
                      O.STATO,
                      B.BRANCH_NAME
               INTO   :HV-OPR-ID,
                      :HV-OPR-RACF-UID,
                      :HV-OPR-COGNOME,
                      :HV-OPR-NOME,
                      :HV-OPR-RUOLO,
                      :HV-OPR-BRANCH-ID,
                      :HV-OPR-LIMITE,
                      :HV-OPR-STATO,
                      :HV-OPR-BRANCH-NAME
               FROM   NEXUSBANK.OPERATORS O
               JOIN   NEXUSBANK.BRANCHES  B
                   ON O.BRANCH_ID = B.BRANCH_ID
               WHERE  O.RACF_USERID = :HV-OPR-RACF-UID
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   CONTINUE
               WHEN +100
                   MOVE 'Operatore non registrato nel sistema.'
                       TO WS-MSG
                   PERFORM 9100-INVIA-MSG-E-TERMINA
                   GO TO 1000-EXIT
               WHEN OTHER
                   MOVE 'Errore database in fase di autenticazione.'
                       TO WS-MSG
                   PERFORM 9100-INVIA-MSG-E-TERMINA
                   GO TO 1000-EXIT
           END-EVALUATE

           IF HV-OPR-STATO NOT = 'AT'
               MOVE 'Utente sospeso. Contattare amministratore.'
                   TO WS-MSG
               PERFORM 9100-INVIA-MSG-E-TERMINA
               GO TO 1000-EXIT
           END-IF

      * Aggiorna timestamp ultimo login
           EXEC SQL
               UPDATE NEXUSBANK.OPERATORS
               SET    DATA_ULTIMA_LOGIN = CURRENT TIMESTAMP
               WHERE  OPERATOR_ID = :HV-OPR-ID
           END-EXEC
           EXEC SQL COMMIT END-EXEC

      * Popola COMMAREA con profilo operatore
           MOVE HV-OPR-ID        TO CA-OPR-ID
           MOVE HV-OPR-RACF-UID  TO CA-OPR-USERID
           MOVE HV-OPR-BRANCH-ID TO CA-OPR-FILIALE
           MOVE HV-OPR-RUOLO     TO CA-OPR-RUOLO

           PERFORM 1100-INVIA-MENU

       1000-EXIT. EXIT.

      *================================================================
      * 1100-INVIA-MENU
      * Mostra menu principale con dati operatore e funzioni.
      *================================================================
       1100-INVIA-MENU.
           STRING HV-OPR-COGNOME DELIMITED SPACE
                  ' ' DELIMITED SIZE
                  HV-OPR-NOME DELIMITED SPACE
               INTO WS-NOME-COMPLETO

           MOVE HV-OPR-BRANCH-NAME TO NMNUFIL
           MOVE WS-NOME-COMPLETO    TO NMNUOPR
           MOVE HV-OPR-RUOLO        TO NMNUROL
           MOVE FUNCTION CURRENT-DATE (1:10) TO NMNUTOD
           MOVE SPACES              TO NMNUMSG

      * Disabilita voce 6 (apertura conto) per cassieri
           IF OPR-CASSIERE
               MOVE '(non autorizzato)' TO NMNU6DSC
           ELSE
               MOVE 'Apertura conto    ' TO NMNU6DSC
           END-IF

           EXEC CICS SEND MAP('NMNU MAP')
                          MAPSET('NMNUSET ')
                          ERASE FREEKB
                          RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND ABCODE('NMNA') END-EXEC
           END-IF

           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NMNU')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-GESTISCI-SELEZIONE
      * Riceve la selezione dal menu e trasferisce al programma.
      *================================================================
       2000-GESTISCI-SELEZIONE.
           EVALUATE EIBAID
               WHEN DFHCLEAR
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC
               WHEN DFHPF3
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC
               WHEN DFHENTER
                   CONTINUE
               WHEN OTHER
                   PERFORM 1100-INVIA-MENU
                   GO TO 2000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NMNU MAP')
                              MAPSET('NMNUSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 1100-INVIA-MENU
               GO TO 2000-EXIT
           END-IF

           MOVE NMNUSEL TO WS-SELEZIONE

           EVALUATE WS-SELEZIONE

               WHEN '1'
                   EXEC CICS XCTL PROGRAM('NEXS    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC

               WHEN '2'
                   EXEC CICS XCTL PROGRAM('NDEP    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC

               WHEN '3'
                   EXEC CICS XCTL PROGRAM('NWIT    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC

               WHEN '4'
                   EXEC CICS XCTL PROGRAM('NBON    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC

               WHEN '5'
                   EXEC CICS XCTL PROGRAM('NSTM    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC

               WHEN '6'
                   IF OPR-CASSIERE
                       MOVE 'Funzione non autorizzata per ruolo CASSIERE.'
                           TO NMNUMSG
                       EXEC CICS SEND MAP('NMNU MAP')
                                      MAPSET('NMNUSET ')
                                      DATAONLY ALARM FREEKB
                       END-EXEC
                       SET CA-ATTESA-INPUT TO TRUE
                       EXEC CICS RETURN TRANSID('NMNU')
                                        COMMAREA(NX-COMMAREA)
                                        LENGTH(WS-COMMAREA-LEN)
                       END-EXEC
                   ELSE
                       EXEC CICS XCTL PROGRAM('NACC    ')
                                      COMMAREA(NX-COMMAREA)
                                      LENGTH(WS-COMMAREA-LEN)
                       END-EXEC
                   END-IF

               WHEN '7'
      * Modifica anagrafica cliente — solo RESP o superiore
                   IF OPR-CASSIERE
                       MOVE 'Funzione non autorizzata per ruolo CASSIERE.'
                           TO NMNUMSG
                       EXEC CICS SEND MAP('NMNU MAP')
                                      MAPSET('NMNUSET ')
                                      DATAONLY ALARM FREEKB
                       END-EXEC
                       SET CA-ATTESA-INPUT TO TRUE
                       EXEC CICS RETURN TRANSID('NMNU')
                                        COMMAREA(NX-COMMAREA)
                                        LENGTH(WS-COMMAREA-LEN)
                       END-EXEC
                   ELSE
                       EXEC CICS XCTL PROGRAM('NMOD-CUST')
                                      COMMAREA(NX-COMMAREA)
                                      LENGTH(WS-COMMAREA-LEN)
                       END-EXEC
                   END-IF

               WHEN '8'
      * Blocco/sblocco conto — solo RESP o superiore
                   IF OPR-CASSIERE
                       MOVE 'Funzione non autorizzata per ruolo CASSIERE.'
                           TO NMNUMSG
                       EXEC CICS SEND MAP('NMNU MAP')
                                      MAPSET('NMNUSET ')
                                      DATAONLY ALARM FREEKB
                       END-EXEC
                       SET CA-ATTESA-INPUT TO TRUE
                       EXEC CICS RETURN TRANSID('NMNU')
                                        COMMAREA(NX-COMMAREA)
                                        LENGTH(WS-COMMAREA-LEN)
                       END-EXEC
                   ELSE
                       EXEC CICS XCTL PROGRAM('NBLK-ACCT')
                                      COMMAREA(NX-COMMAREA)
                                      LENGTH(WS-COMMAREA-LEN)
                       END-EXEC
                   END-IF

               WHEN '9'
      * Fine sessione: audit logout e ritorno al prompt CICS
                   EXEC SQL
                       INSERT INTO NEXUSBANK.AUDIT_LOG
                           (OPERATORE_ID, OPERATORE_USERID,
                            TRANSID_CICS, TIPO_OPERAZIONE,
                            RETURN_CODE, TERMINAL_ID)
                       VALUES
                           (:CA-OPR-ID, :CA-OPR-USERID,
                            'NMNU', 'LOGOUT',
                            0, :EIBTRMID)
                   END-EXEC
                   EXEC SQL COMMIT END-EXEC
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC

               WHEN OTHER
                   MOVE 'Selezione non valida. Scegliere 1-8 o 9.'
                       TO NMNUMSG
                   EXEC CICS SEND MAP('NMNU MAP')
                                  MAPSET('NMNUSET ')
                                  DATAONLY ALARM FREEKB
                   END-EXEC
                   SET CA-ATTESA-INPUT TO TRUE
                   EXEC CICS RETURN TRANSID('NMNU')
                                    COMMAREA(NX-COMMAREA)
                                    LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
           END-EVALUATE.

       2000-EXIT. EXIT.

       9100-INVIA-MSG-E-TERMINA.
           EXEC CICS SEND TEXT FROM(WS-MSG)
                               LENGTH(LENGTH OF WS-MSG)
                               ERASE FREEKB
           END-EXEC
           EXEC CICS RETURN END-EXEC.
