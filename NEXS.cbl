      *================================================================
      * NEXS.CBL — NexusBank Consulta Saldo
      * TRANSID: NEXS
      * Funzione: visualizza posizione completa conto corrente.
      *
      * Dati mostrati:
      *   - Intestazione cliente (nome, CF, filiale)
      *   - Saldo contabile, saldo disponibile, fido
      *   - Importo bloccato (se presente hold attivo)
      *   - Tipo conto, valuta, data apertura, ultimo movimento
      *   - Stato conto con messaggio esplicativo
      *
      * Flusso pseudo-conversational:
      *   Passo 00: invia mappa vuota (attesa IBAN/codice conto)
      *   Passo 01: riceve input, legge DB2, mostra posizione
      *   PF5:      aggiorna dati (rilegge DB2 senza ripulire schermo)
      *   PF7/PF8:  naviga verso NSTM (estratto conto)
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NEXS.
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
      * Host variables
      *----------------------------------------------------------------
       01 HV-CUST.
          05 HV-CUST-ID           PIC S9(10)    COMP-3.
          05 HV-CUST-COGNOME      PIC X(40).
          05 HV-CUST-NOME         PIC X(30).
          05 HV-CUST-RAGSOC       PIC X(70).
          05 HV-CUST-CF           PIC X(16).
          05 HV-CUST-TIPO         PIC X(01).
          05 HV-CUST-STATO        PIC X(02).

       01 HV-ACCT.
          05 HV-ACCT-ID           PIC S9(12)    COMP-3.
          05 HV-ACCT-IBAN         PIC X(27).
          05 HV-ACCT-TIPO         PIC X(02).
          05 HV-ACCT-SALDO        PIC S9(13)V99 COMP-3.
          05 HV-ACCT-SALDO-IND    PIC S9(4)     COMP.
          05 HV-ACCT-DISP         PIC S9(13)V99 COMP-3.
          05 HV-ACCT-BLK          PIC S9(13)V99 COMP-3.
          05 HV-ACCT-FIDO         PIC S9(13)V99 COMP-3.
          05 HV-ACCT-STATO        PIC X(02).
          05 HV-ACCT-VALUTA       PIC X(03).
          05 HV-ACCT-DATA-APE     PIC X(10).
          05 HV-ACCT-DATA-MOV     PIC X(10).
          05 HV-ACCT-DATA-MOV-IND PIC S9(4)     COMP.
          05 HV-ACCT-BRANCH       PIC X(60).

       01 HV-HOLD-TOT             PIC S9(13)V99 COMP-3.
       01 HV-HOLD-IND             PIC S9(4)     COMP.

       01 HV-IBAN-IN              PIC X(27).

      * COMMAREA
       COPY NXCOMM.

      * CICS
       01 WS-RESP                 PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN         PIC S9(4)     COMP.

      * Display
       01 WS-SALDO-DSP            PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-DISP-DSP             PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-BLK-DSP              PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-FIDO-DSP             PIC ZZZ.ZZZ.ZZZ,99.
       01 WS-MSG                  PIC X(79).
       01 WS-NOME-COMPLETO        PIC X(72).

       PROCEDURE DIVISION.

       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN
           IF EIBCALEN = ZERO
               MOVE LOW-VALUES       TO NX-COMMAREA
               MOVE 'NEXS'           TO CA-TRANSID
               SET CA-PRIMA-CHIAMATA TO TRUE
               PERFORM 1000-INVIA-MAPPA-VUOTA
           ELSE
               MOVE DFHCOMMAREA TO NX-COMMAREA
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-INVIA-MAPPA-VUOTA
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-RICEVI-E-MOSTRA
                   WHEN OTHER
                       PERFORM 2000-RICEVI-E-MOSTRA
               END-EVALUATE
           END-IF
           STOP RUN.

      *================================================================
      * 1000-INVIA-MAPPA-VUOTA
      *================================================================
       1000-INVIA-MAPPA-VUOTA.
           EXEC CICS SEND MAP('NEXSMAP ')
                          MAPSET('NEXSMSET')
                          MAPONLY
                          ERASE
                          FREEKB
                          RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 9200-ABEND-CICS
           END-IF
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NEXS')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-RICEVI-E-MOSTRA
      *================================================================
       2000-RICEVI-E-MOSTRA.
           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS XCTL PROGRAM('NMNU    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHPF7
                   EXEC CICS XCTL PROGRAM('NSTM    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHCLEAR
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC
               WHEN DFHENTER
                   CONTINUE
               WHEN DFHPF5
                   CONTINUE
               WHEN OTHER
                   MOVE 'Tasto non valido. INVIO=cerca PF3=uscita PF7=movimenti.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NEXSMAP ')
                              MAPSET('NEXSMSET')
                              RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               PERFORM 9200-ABEND-CICS
           END-IF

      * Priorità: IBAN se digitato, altrimenti codice conto
           IF NEXSIBAN NOT = SPACES AND NEXSIBAN NOT = LOW-VALUES
               MOVE NEXSIBAN TO HV-IBAN-IN
               PERFORM 3000-CERCA-PER-IBAN
           ELSE
               MOVE 'Inserire IBAN del conto.' TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

           IF CA-OK
               PERFORM 4000-POPOLA-E-INVIA-MAPPA
           END-IF.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-CERCA-PER-IBAN
      * JOIN su ACCOUNTS + CUSTOMERS + BRANCHES in un'unica SELECT.
      * Minimizza i round-trip DB2 — pattern fondamentale per performance.
      *================================================================
       3000-CERCA-PER-IBAN.
           EXEC SQL
               SELECT A.ACCOUNT_ID,
                      A.IBAN,
                      A.TIPO_CONTO,
                      A.SALDO,
                      A.SALDO_DISPONIBILE,
                      A.SALDO_BLOCCATO,
                      A.FIDO,
                      A.STATO_CONTO,
                      A.VALUTA,
                      CHAR(A.DATA_APERTURA, ISO),
                      CHAR(A.DATA_ULT_MOVIMENTO, ISO),
                      C.CUSTOMER_ID,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE),
                      C.CODICE_FISCALE,
                      C.TIPO_CLIENTE,
                      C.STATO_CLIENTE,
                      B.BRANCH_NAME
               INTO   :HV-ACCT-ID,
                      :HV-ACCT-IBAN,
                      :HV-ACCT-TIPO,
                      :HV-ACCT-SALDO    :HV-ACCT-SALDO-IND,
                      :HV-ACCT-DISP,
                      :HV-ACCT-BLK,
                      :HV-ACCT-FIDO,
                      :HV-ACCT-STATO,
                      :HV-ACCT-VALUTA,
                      :HV-ACCT-DATA-APE,
                      :HV-ACCT-DATA-MOV :HV-ACCT-DATA-MOV-IND,
                      :HV-CUST-ID,
                      :WS-NOME-COMPLETO,
                      :HV-CUST-CF,
                      :HV-CUST-TIPO,
                      :HV-CUST-STATO,
                      :HV-ACCT-BRANCH
               FROM   NEXUSBANK.ACCOUNTS  A
               JOIN   NEXUSBANK.CUSTOMERS C
                   ON A.CUSTOMER_ID = C.CUSTOMER_ID
               JOIN   NEXUSBANK.BRANCHES  B
                   ON A.BRANCH_ID   = B.BRANCH_ID
               WHERE  A.IBAN = :HV-IBAN-IN
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
      * Leggi anche eventuali blocchi attivi
                   EXEC SQL
                       SELECT COALESCE(SUM(IMPORTO_BLOCCATO), 0)
                       INTO   :HV-HOLD-TOT :HV-HOLD-IND
                       FROM   NEXUSBANK.HOLDS
                       WHERE  ACCOUNT_ID = :HV-ACCT-ID
                       AND    STATO = 'AT'
                   END-EXEC
                   SET CA-OK TO TRUE
               WHEN +100
                   MOVE 'IBAN non trovato.' TO WS-MSG
                   SET CA-NOT-FOUND TO TRUE
                   PERFORM 9300-REINVIA-ERRORE
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   SET CA-ERRORE TO TRUE
           END-EVALUATE.

      *================================================================
      * 4000-POPOLA-E-INVIA-MAPPA
      *================================================================
       4000-POPOLA-E-INVIA-MAPPA.
           MOVE WS-NOME-COMPLETO  TO NEXSNOME
           MOVE HV-CUST-CF        TO NEXSCF
           MOVE HV-ACCT-IBAN      TO NEXSIBAN
           MOVE HV-ACCT-TIPO      TO NEXSTIPO
           MOVE HV-ACCT-VALUTA    TO NEXSVAL
           MOVE HV-ACCT-DATA-APE  TO NEXSAPE
           MOVE HV-ACCT-BRANCH    TO NEXSFIL

           IF HV-ACCT-DATA-MOV-IND = -1
               MOVE 'N/D       ' TO NEXSMOV
           ELSE
               MOVE HV-ACCT-DATA-MOV TO NEXSMOV
           END-IF

           MOVE HV-ACCT-SALDO    TO WS-SALDO-DSP
           MOVE HV-ACCT-DISP     TO WS-DISP-DSP
           MOVE HV-ACCT-BLK      TO WS-BLK-DSP
           MOVE HV-ACCT-FIDO     TO WS-FIDO-DSP

           MOVE WS-SALDO-DSP     TO NEXSSALD
           MOVE WS-DISP-DSP      TO NEXSDISP
           MOVE WS-BLK-DSP       TO NEXSBLK
           MOVE WS-FIDO-DSP      TO NEXSFIDO

      * Messaggi stato conto
           EVALUATE HV-ACCT-STATO
               WHEN 'AT'
                   MOVE SPACES TO NEXSMSG
               WHEN 'BL'
                   MOVE '*** CONTO BLOCCATO — contattare responsabile ***'
                       TO NEXSMSG
               WHEN 'SO'
                   MOVE '*** CONTO SOSPESO ***'
                       TO NEXSMSG
               WHEN 'PG'
                   MOVE '*** CONTO PIGNORATO — operazioni limitate ***'
                       TO NEXSMSG
               WHEN OTHER
                   MOVE SPACES TO NEXSMSG
           END-EVALUATE

           MOVE HV-ACCT-STATO TO NEXSSTAT
           MOVE CA-OPR-USERID TO NEXSOPR

           EXEC CICS SEND MAP('NEXSMAP ')
                          MAPSET('NEXSMSET')
                          DATAONLY
                          FREEKB
                          RESP(WS-RESP)
           END-EXEC

           MOVE HV-ACCT-ID TO CA-ACCT-ID
           MOVE HV-ACCT-IBAN TO CA-IBAN
           SET CA-ATTESA-INPUT TO TRUE

           EXEC CICS RETURN TRANSID('NEXS')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9200-ABEND-CICS.
           EXEC CICS ABEND ABCODE('NXSE') END-EXEC.

       9300-REINVIA-ERRORE.
           MOVE WS-MSG TO NEXSMSG
           EXEC CICS SEND MAP('NEXSMAP ')
                          MAPSET('NEXSMSET')
                          DATAONLY ALARM FREEKB
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NEXS')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE 'Errore database. Contattare supporto.' TO WS-MSG
           PERFORM 9300-REINVIA-ERRORE.
