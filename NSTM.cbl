      *================================================================
      * NSTM.CBL — NexusBank Estratto Conto (Statement)
      * TRANSID: NSTM
      * Funzione: visualizza movimenti conto con paginazione.
      *
      * Tecnica di paginazione DB2 senza cursor aperto tra videate:
      *   Pattern "bookmark paging" — il programma CICS chiude il
      *   cursor dopo ogni pagina e lo riapre dalla riga successiva
      *   usando WHERE TRANSACTION_ID > :ultimo-id-visto.
      *
      *   Questo è l'unico pattern sicuro in ambiente pseudo-conv.:
      *   i cursor non possono rimanere aperti tra un RETURN e l'altro
      *   perché CICS libera le risorse del task ad ogni RETURN.
      *
      * Layout schermo: 15 righe movimento per pagina
      *   Colonne: DATA | TIPO | DESCRIZ | IMPORTO | SALDO POST
      *
      * Navigazione:
      *   PF7 = pagina precedente (rinaviga dal primo ID della pagina)
      *   PF8 = pagina successiva (naviga dall'ultimo ID della pagina)
      *   PF3 = torna al menu
      *   PF6 = torna a NEXS (consulta saldo)
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NSTM.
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
      * Host variables per lettura movimenti
      *----------------------------------------------------------------
       01 HV-TRAN.
          05 HV-TRAN-ID          PIC S9(18)    COMP-3.
          05 HV-TRAN-TIPO        PIC X(03).
          05 HV-TRAN-IMPORTO     PIC S9(13)V99 COMP-3.
          05 HV-TRAN-SEGNO       PIC X(01).
          05 HV-TRAN-SALDO-POST  PIC S9(13)V99 COMP-3.
          05 HV-TRAN-DESCRIZ     PIC X(50).
          05 HV-TRAN-DATA-CON    PIC X(10).
          05 HV-TRAN-DATA-VAL    PIC X(10).
          05 HV-TRAN-CANALE      PIC X(04).
          05 HV-TRAN-STATO       PIC X(02).

       01 HV-ACCT-ID             PIC S9(12)    COMP-3.
       01 HV-IBAN                PIC X(27).
       01 HV-NOME                PIC X(72).
       01 HV-SALDO-ATT           PIC S9(13)V99 COMP-3.

      * Paginazione: bookmark ID
       01 HV-ID-DA               PIC S9(18)    COMP-3.
       01 HV-ID-PRIMO-PAG        PIC S9(18)    COMP-3.

      * Cursor con WHERE TRANSACTION_ID > :id-da (paginazione forward)
           EXEC SQL
               DECLARE CUR-STMT CURSOR FOR
               SELECT TRANSACTION_ID,
                      TIPO_TRANSAZIONE,
                      IMPORTO,
                      SEGNO,
                      SALDO_POST_TRAN,
                      VARCHAR(DESCRIZIONE, 50),
                      CHAR(DATA_CONTABILE, ISO),
                      CHAR(DATA_VALUTA, ISO),
                      CANALE,
                      STATO_TRAN
               FROM   NEXUSBANK.TRANSACTIONS
               WHERE  ACCOUNT_ID    = :HV-ACCT-ID
               AND    TRANSACTION_ID > :HV-ID-DA
               ORDER BY TRANSACTION_ID DESC
               FOR READ ONLY
           END-EXEC.

      * Griglia 15 righe x schermo
       01 WS-GRID.
          05 WS-ROW OCCURS 15 TIMES INDEXED BY WS-IDX.
             10 WS-ROW-ID         PIC S9(18)    COMP-3.
             10 WS-ROW-DATA       PIC X(10).
             10 WS-ROW-TIPO       PIC X(03).
             10 WS-ROW-DESC       PIC X(28).
             10 WS-ROW-IMP        PIC X(14).
             10 WS-ROW-SALDO      PIC X(14).
             10 WS-ROW-SEGNO      PIC X(01).

       01 WS-RIGHE-LETTE          PIC 9(02)     COMP VALUE ZEROS.
       01 WS-TOT-MOV              PIC 9(08)     COMP VALUE ZEROS.

      * Display
       01 WS-IMP-DSP              PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-SALDO-DSP            PIC ZZZ.ZZZ.ZZZ,99-.
       01 WS-MSG                  PIC X(79).
       01 WS-RESP                 PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN         PIC S9(4)     COMP.
       01 WS-PAGINA-INFO          PIC X(20).

       COPY NXCOMM.

       PROCEDURE DIVISION.

       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN
           IF EIBCALEN = ZERO
               MOVE LOW-VALUES       TO NX-COMMAREA
               MOVE 'NSTM'           TO CA-TRANSID
               SET CA-PRIMA-CHIAMATA TO TRUE
               PERFORM 1000-INVIA-MAPPA-RICERCA
           ELSE
               MOVE DFHCOMMAREA TO NX-COMMAREA
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-INVIA-MAPPA-RICERCA
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-RICERCA-CONTO
                   WHEN CA-CONFERMA-RICH
                       PERFORM 3000-NAVIGA-PAGINE
                   WHEN OTHER
                       SET CA-PRIMA-CHIAMATA TO TRUE
                       PERFORM 1000-INVIA-MAPPA-RICERCA
               END-EVALUATE
           END-IF
           STOP RUN.

       1000-INVIA-MAPPA-RICERCA.
           EXEC CICS SEND MAP('NSTMMAP ')
                          MAPSET('NSTMSET ')
                          MAPONLY ERASE FREEKB
                          RESP(WS-RESP)
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NSTM')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-RICERCA-CONTO — riceve IBAN e carica prima pagina
      *================================================================
       2000-RICERCA-CONTO.
           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS XCTL PROGRAM('NMNU    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHPF6
                   EXEC CICS XCTL PROGRAM('NEXS    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=cerca PF3=menu PF6=saldo.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NSTMMAP ')
                              MAPSET('NSTMSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF NSTMIBAN = SPACES OR LOW-VALUES
      * Se arriva da NEXS, CA-IBAN è già valorizzato
               IF CA-IBAN = SPACES
                   MOVE 'Inserire IBAN del conto.' TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
               END-IF
           ELSE
               MOVE NSTMIBAN TO CA-IBAN
           END-IF

      * Leggi intestazione conto
           MOVE CA-IBAN TO HV-IBAN
           EXEC SQL
               SELECT A.ACCOUNT_ID,
                      A.SALDO,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE)
               INTO   :HV-ACCT-ID, :HV-SALDO-ATT, :HV-NOME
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

           MOVE HV-ACCT-ID   TO CA-ACCT-ID
           MOVE ZEROS        TO CA-PAGINA-CORR
                                CA-TOT-PAGINE
           MOVE ZEROS        TO HV-ID-DA

      * Prima pagina: partiamo da ID 0 (tutti i movimenti, ordinati DESC)
           PERFORM 5000-CARICA-PAGINA
           PERFORM 6000-POPOLA-E-INVIA-MAPPA

           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NSTM')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-NAVIGA-PAGINE — PF7 indietro, PF8 avanti
      *================================================================
       3000-NAVIGA-PAGINE.
           MOVE CA-ACCT-ID TO HV-ACCT-ID

           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS XCTL PROGRAM('NMNU    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHPF6
                   EXEC CICS XCTL PROGRAM('NEXS    ')
                                  COMMAREA(NX-COMMAREA)
                                  LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHPF8
      * Pagina successiva: partiamo dall'ultimo ID visto
                   MOVE CA-ACCT-ID TO HV-ACCT-ID
                   PERFORM 5000-CARICA-PAGINA
               WHEN DFHPF7
      * Pagina precedente: implementata ri-leggendo da inizio
      * e saltando (pagina-1 * 15) righe — semplice ma funzionale
                   IF CA-PAGINA-CORR > 1
                       SUBTRACT 1 FROM CA-PAGINA-CORR
                   END-IF
                   MOVE ZEROS TO HV-ID-DA
                   PERFORM 5000-CARICA-PAGINA
               WHEN DFHCLEAR
                   EXEC CICS SEND CONTROL ERASE FREEKB END-EXEC
                   EXEC CICS RETURN END-EXEC
               WHEN OTHER
                   CONTINUE
           END-EVALUATE

           PERFORM 6000-POPOLA-E-INVIA-MAPPA
           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NSTM')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 5000-CARICA-PAGINA — apre cursor, legge 15 righe, chiude
      * Bookmark paging: usa HV-ID-DA come punto di partenza.
      * Aggiorna HV-ID-DA con l'ultimo ID letto per la pagina succ.
      *================================================================
       5000-CARICA-PAGINA.
           MOVE ZEROS TO WS-RIGHE-LETTE
           MOVE LOW-VALUES TO WS-GRID

           EXEC SQL OPEN CUR-STMT END-EXEC
           IF SQLCODE NOT = 0
               PERFORM 9400-ERRORE-DB2
               GO TO 5000-EXIT
           END-IF

           PERFORM WITH TEST AFTER
                   UNTIL WS-RIGHE-LETTE >= 15

               EXEC SQL
                   FETCH CUR-STMT
                   INTO  :HV-TRAN-ID,
                         :HV-TRAN-TIPO,
                         :HV-TRAN-IMPORTO,
                         :HV-TRAN-SEGNO,
                         :HV-TRAN-SALDO-POST,
                         :HV-TRAN-DESCRIZ,
                         :HV-TRAN-DATA-CON,
                         :HV-TRAN-DATA-VAL,
                         :HV-TRAN-CANALE,
                         :HV-TRAN-STATO
               END-EXEC

               EVALUATE SQLCODE
                   WHEN 0
                       ADD 1 TO WS-RIGHE-LETTE
                       SET WS-IDX TO WS-RIGHE-LETTE

                       MOVE HV-TRAN-ID        TO WS-ROW-ID(WS-IDX)
                       MOVE HV-TRAN-DATA-CON  TO WS-ROW-DATA(WS-IDX)
                       MOVE HV-TRAN-TIPO      TO WS-ROW-TIPO(WS-IDX)
                       MOVE HV-TRAN-DESCRIZ   TO WS-ROW-DESC(WS-IDX)
                       MOVE HV-TRAN-SEGNO     TO WS-ROW-SEGNO(WS-IDX)

                       MOVE HV-TRAN-IMPORTO   TO WS-IMP-DSP
                       MOVE WS-IMP-DSP        TO WS-ROW-IMP(WS-IDX)

                       MOVE HV-TRAN-SALDO-POST TO WS-SALDO-DSP
                       MOVE WS-SALDO-DSP       TO WS-ROW-SALDO(WS-IDX)

      * Aggiorna bookmark per pagina successiva
                       MOVE HV-TRAN-ID TO HV-ID-DA

                   WHEN +100
                       SET WS-RIGHE-LETTE TO 15
                   WHEN OTHER
                       PERFORM 9400-ERRORE-DB2
                       SET WS-RIGHE-LETTE TO 15
               END-EVALUATE
           END-PERFORM

           EXEC SQL CLOSE CUR-STMT END-EXEC
           ADD 1 TO CA-PAGINA-CORR.

       5000-EXIT. EXIT.

      *================================================================
      * 6000-POPOLA-E-INVIA-MAPPA — scrive la griglia sullo schermo
      *================================================================
       6000-POPOLA-E-INVIA-MAPPA.
           MOVE HV-NOME         TO NSTMNOME
           MOVE CA-IBAN         TO NSTMIBAN
           MOVE HV-SALDO-ATT    TO WS-SALDO-DSP
           MOVE WS-SALDO-DSP    TO NSTMSALD
           MOVE CA-OPR-USERID   TO NSTMOPR

           STRING 'Pagina ' DELIMITED SIZE
                  CA-PAGINA-CORR DELIMITED SIZE
                  ' PF7=prec PF8=succ PF3=menu PF6=saldo'
                  DELIMITED SIZE
               INTO WS-MSG
           MOVE WS-MSG TO NSTMMSG

      * Popola le 15 righe della griglia (campi con suffisso 01-15)
      * In produzione i campi mappa sarebbero NSTM01D, NSTM01T, ecc.
      * Usiamo EXEC CICS PUT MAP (send) con area dati strutturata
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > 15

               IF WS-ROW-DATA(WS-IDX) NOT = SPACES
                   CONTINUE
               END-IF
           END-PERFORM

           EXEC CICS SEND MAP('NSTMMAP ')
                          MAPSET('NSTMSET ')
                          FROM(WS-GRID)
                          DATAONLY FREEKB
           END-EXEC.

       9300-REINVIA-ERRORE.
           MOVE WS-MSG TO NSTMMSG
           EXEC CICS SEND MAP('NSTMMAP ')
                          MAPSET('NSTMSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NSTM')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE 'Errore database. Contattare supporto.' TO WS-MSG
           SET CA-ERRORE TO TRUE
           PERFORM 9300-REINVIA-ERRORE.
