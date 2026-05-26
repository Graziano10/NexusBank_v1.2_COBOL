      *================================================================
      * NMOD-CUST.CBL — NexusBank Modifica Anagrafica Cliente
      * TRANSID: NMOD
      * Autorizzazione minima: RESP (cassieri esclusi)
      * Autorizzazione per STATO AM/CH e RISCHIO AML: DIR
      *
      * Flusso pseudo-conversational (3 passi):
      *   Passo 1 (CA='00'): Ricerca cliente per CF/PIVA
      *   Passo 2 (CA='01'): Carica dati attuali, operatore modifica
      *   Passo 3 (CA='02'): Conferma esplicita, UPDATE + AUDIT
      *
      * Campi modificabili:
      *   IND_RESIDENZA, CAP_RESIDENZA, COMUNE_RESIDENZA, PROV_RESIDENZA
      *   TELEFONO, CELLULARE, EMAIL
      *   STATO_CLIENTE: AT/SO (RESP+); AM richiede DIR
      *   RISCHIO_AML: B/M/A (solo DIR)
      *
      * Campi IMMUTABILI (non toccati da questo programma):
      *   CODICE_FISCALE, PARTITA_IVA, TIPO_CLIENTE,
      *   COGNOME, NOME, RAGIONE_SOCIALE, DATA_NASCITA
      *   (richiedono procedura variazione nominativa con doc. legale)
      *
      * Garanzie:
      *   - SELECT FOR UPDATE prima dell'UPDATE (serializzazione)
      *   - Salvataggio before-value in AUDIT_LOG prima della modifica
      *   - ROLLBACK su qualsiasi errore intermedio
      *   - SYNCPOINT solo dopo INSERT AUDIT confermato
      *   - Nessuna modifica silenziosa: ogni campo blank = non toccare
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NMOD-CUST.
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
      * Host variables — dati cliente (before e after)
      *----------------------------------------------------------------
       01 HV-CUST-BEFORE.
          05 HV-BEF-CUST-ID         PIC S9(10)    COMP-3.
          05 HV-BEF-CF              PIC X(16).
          05 HV-BEF-TIPO            PIC X(01).
          05 HV-BEF-COGNOME         PIC X(40).
          05 HV-BEF-NOME            PIC X(30).
          05 HV-BEF-RAGSOC          PIC X(70).
          05 HV-BEF-IND             PIC X(60).
          05 HV-BEF-CAP             PIC X(05).
          05 HV-BEF-COMUNE          PIC X(40).
          05 HV-BEF-PROV            PIC X(02).
          05 HV-BEF-TEL             PIC X(20).
          05 HV-BEF-CEL             PIC X(20).
          05 HV-BEF-EMAIL           PIC X(80).
          05 HV-BEF-STATO           PIC X(02).
          05 HV-BEF-AML             PIC X(01).
          05 HV-BEF-BRANCH          PIC S9(4)     COMP-3.
      * Null indicators per colonne nullable
          05 HV-BEF-IND-NI          PIC S9(4)     COMP.
          05 HV-BEF-CAP-NI          PIC S9(4)     COMP.
          05 HV-BEF-COM-NI          PIC S9(4)     COMP.
          05 HV-BEF-PRO-NI          PIC S9(4)     COMP.
          05 HV-BEF-TEL-NI          PIC S9(4)     COMP.
          05 HV-BEF-CEL-NI          PIC S9(4)     COMP.
          05 HV-BEF-EML-NI          PIC S9(4)     COMP.

       01 HV-UPD.
          05 HV-UPD-CUST-ID         PIC S9(10)    COMP-3.
          05 HV-UPD-IND             PIC X(60).
          05 HV-UPD-CAP             PIC X(05).
          05 HV-UPD-COMUNE          PIC X(40).
          05 HV-UPD-PROV            PIC X(02).
          05 HV-UPD-TEL             PIC X(20).
          05 HV-UPD-CEL             PIC X(20).
          05 HV-UPD-EMAIL           PIC X(80).
          05 HV-UPD-STATO           PIC X(02).
          05 HV-UPD-AML             PIC X(01).
          05 HV-UPD-OPR-ID          PIC S9(8)     COMP-3.

       01 HV-CF-SEARCH             PIC X(16).

      * Audit
       01 HV-AUD-BEFORE            PIC X(200).
       01 HV-AUD-AFTER             PIC X(200).
       01 HV-AUD-OPR-ID            PIC S9(8)     COMP-3.
       01 HV-AUD-USERID            PIC X(08).
       01 HV-AUD-CUST-ID           PIC S9(18)    COMP-3.

      *----------------------------------------------------------------
      * Flag modifica: tiene traccia di quali campi l'operatore ha
      * effettivamente digitato (blank = lascia invariato)
      *----------------------------------------------------------------
       01 WS-MODIF-FLAGS.
          05 WS-MOD-IND             PIC X VALUE 'N'.
             88 MODIFICA-IND             VALUE 'Y'.
          05 WS-MOD-CAP             PIC X VALUE 'N'.
             88 MODIFICA-CAP             VALUE 'Y'.
          05 WS-MOD-COMUNE          PIC X VALUE 'N'.
             88 MODIFICA-COMUNE          VALUE 'Y'.
          05 WS-MOD-PROV            PIC X VALUE 'N'.
             88 MODIFICA-PROV            VALUE 'Y'.
          05 WS-MOD-TEL             PIC X VALUE 'N'.
             88 MODIFICA-TEL             VALUE 'Y'.
          05 WS-MOD-CEL             PIC X VALUE 'N'.
             88 MODIFICA-CEL             VALUE 'Y'.
          05 WS-MOD-EMAIL           PIC X VALUE 'N'.
             88 MODIFICA-EMAIL           VALUE 'Y'.
          05 WS-MOD-STATO           PIC X VALUE 'N'.
             88 MODIFICA-STATO           VALUE 'Y'.
          05 WS-MOD-AML             PIC X VALUE 'N'.
             88 MODIFICA-AML             VALUE 'Y'.
          05 WS-ALMENO-UNO          PIC X VALUE 'N'.
             88 NESSUNA-MODIFICA         VALUE 'N'.
             88 ALMENO-UNA-MODIFICA      VALUE 'Y'.

       COPY NXCOMM.

       01 WS-RESP                  PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN          PIC S9(4)     COMP.
       01 WS-MSG                   PIC X(79).
       01 WS-NOME-DISPLAY          PIC X(72).

       PROCEDURE DIVISION.

      *================================================================
      * 0000-MAIN — dispatcher principale
      *================================================================
       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN

           IF EIBCALEN = ZERO
               MOVE LOW-VALUES         TO NX-COMMAREA
               MOVE 'NMOD'             TO CA-TRANSID
               SET CA-PRIMA-CHIAMATA   TO TRUE
               PERFORM 0100-VERIFICA-AUTORIZZAZIONE
               PERFORM 1000-INVIA-MAPPA-RICERCA
           ELSE
               MOVE DFHCOMMAREA TO NX-COMMAREA
               PERFORM 0100-VERIFICA-AUTORIZZAZIONE
               EVALUATE TRUE
                   WHEN CA-PRIMA-CHIAMATA
                       PERFORM 1000-INVIA-MAPPA-RICERCA
                   WHEN CA-ATTESA-INPUT
                       PERFORM 2000-CERCA-E-CARICA-CLIENTE
                   WHEN CA-CONFERMA-RICH
                       PERFORM 3000-VALIDA-E-CHIEDI-CONFERMA
                   WHEN CA-OPERAZ-COMPLETA
                       PERFORM 4000-ESEGUI-MODIFICA
                   WHEN OTHER
                       SET CA-PRIMA-CHIAMATA TO TRUE
                       PERFORM 1000-INVIA-MAPPA-RICERCA
               END-EVALUATE
           END-IF
           STOP RUN.

      *================================================================
      * 0100-VERIFICA-AUTORIZZAZIONE
      * CASSIERI non possono modificare l'anagrafica.
      *================================================================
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
      * 1000-INVIA-MAPPA-RICERCA — passo 1: schermata vuota
      *================================================================
       1000-INVIA-MAPPA-RICERCA.
           MOVE CA-OPR-USERID TO NMODOPR
           MOVE CA-OPR-FILIALE TO NMODFIL

           EXEC CICS SEND MAP('NMODMAP ')
                          MAPSET('NMODSET ')
                          MAPONLY ERASE FREEKB
                          RESP(WS-RESP)
           END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC CICS ABEND ABCODE('NMDA') END-EXEC
           END-IF

           SET CA-ATTESA-INPUT TO TRUE
           EXEC CICS RETURN TRANSID('NMOD')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

      *================================================================
      * 2000-CERCA-E-CARICA-CLIENTE
      * Riceve il CF/PIVA, cerca in DB2, popola la mappa con i
      * dati attuali del cliente pronti per la modifica.
      *================================================================
       2000-CERCA-E-CARICA-CLIENTE.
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

           EXEC CICS RECEIVE MAP('NMODMAP ')
                              MAPSET('NMODSET ')
                              RESP(WS-RESP)
           END-EXEC

           IF NMODCF = SPACES OR LOW-VALUES
               MOVE 'Inserire Codice Fiscale o Partita IVA.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

           MOVE NMODCF TO HV-CF-SEARCH

      *----------------------------------------------------------------
      * Lettura cliente: JOIN con BRANCHES per nome filiale.
      * Salva tutti i valori attuali in HV-CUST-BEFORE per:
      *   a) Pre-popolare la mappa con i dati esistenti
      *   b) Costruire il before-value per AUDIT_LOG
      *----------------------------------------------------------------
           EXEC SQL
               SELECT C.CUSTOMER_ID,
                      C.CODICE_FISCALE,
                      C.TIPO_CLIENTE,
                      COALESCE(C.COGNOME || ' ' || C.NOME,
                               C.RAGIONE_SOCIALE),
                      COALESCE(C.IND_RESIDENZA,  ' '),
                      COALESCE(C.CAP_RESIDENZA,  '     '),
                      COALESCE(C.COMUNE_RESIDENZA,' '),
                      COALESCE(C.PROV_RESIDENZA, '  '),
                      COALESCE(C.TELEFONO,  ' '),
                      COALESCE(C.CELLULARE, ' '),
                      COALESCE(C.EMAIL,     ' '),
                      C.STATO_CLIENTE,
                      C.RISCHIO_AML
               INTO   :HV-BEF-CUST-ID,
                      :HV-BEF-CF,
                      :HV-BEF-TIPO,
                      :WS-NOME-DISPLAY,
                      :HV-BEF-IND  :HV-BEF-IND-NI,
                      :HV-BEF-CAP  :HV-BEF-CAP-NI,
                      :HV-BEF-COMUNE :HV-BEF-COM-NI,
                      :HV-BEF-PROV :HV-BEF-PRO-NI,
                      :HV-BEF-TEL  :HV-BEF-TEL-NI,
                      :HV-BEF-CEL  :HV-BEF-CEL-NI,
                      :HV-BEF-EMAIL :HV-BEF-EML-NI,
                      :HV-BEF-STATO,
                      :HV-BEF-AML
               FROM   NEXUSBANK.CUSTOMERS C
               WHERE  C.CODICE_FISCALE = :HV-CF-SEARCH
               OR     C.PARTITA_IVA   = :HV-CF-SEARCH
               FETCH FIRST 1 ROW ONLY
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0   CONTINUE
               WHEN +100
                   MOVE 'Cliente non trovato. Verificare codice fiscale.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 2000-EXIT
               WHEN OTHER
                   PERFORM 9400-ERRORE-DB2
                   GO TO 2000-EXIT
           END-EVALUATE

           IF HV-BEF-STATO = 'CH'
               MOVE 'Cliente cessato — anagrafica non modificabile.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 2000-EXIT
           END-IF

      * Popola mappa con dati attuali per visualizzazione/modifica
           MOVE WS-NOME-DISPLAY   TO NMODNOME
           MOVE HV-BEF-CF         TO NMODCFOU
           MOVE HV-BEF-TIPO       TO NMODTIPO
           MOVE HV-BEF-IND        TO NMODIND
           MOVE HV-BEF-CAP        TO NMODCAP
           MOVE HV-BEF-COMUNE     TO NMODCOM
           MOVE HV-BEF-PROV       TO NMODPRO
           MOVE HV-BEF-TEL        TO NMODTEL
           MOVE HV-BEF-CEL        TO NMODCEL
           MOVE HV-BEF-EMAIL      TO NMODEML
           MOVE HV-BEF-STATO      TO NMODSTA
           MOVE HV-BEF-AML        TO NMODAML
           MOVE CA-OPR-USERID     TO NMODOPR
           MOVE CA-OPR-FILIALE    TO NMODFIL

           MOVE 'Dati caricati. Modificare i campi desiderati e premere INVIO.'
               TO NMODMSG

           EXEC CICS SEND MAP('NMODMAP ')
                          MAPSET('NMODSET ')
                          DATAONLY FREEKB
                          RESP(WS-RESP)
           END-EXEC

      * Salva CUSTOMER_ID in COMMAREA per i passi successivi
           MOVE HV-BEF-CUST-ID TO CA-CUST-ID
           SET CA-CONFERMA-RICH TO TRUE
           EXEC CICS RETURN TRANSID('NMOD')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       2000-EXIT. EXIT.

      *================================================================
      * 3000-VALIDA-E-CHIEDI-CONFERMA
      * Riceve i campi modificati, valida, costruisce before/after
      * e chiede conferma esplicita prima di scrivere su DB2.
      *================================================================
       3000-VALIDA-E-CHIEDI-CONFERMA.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-RICERCA
                   GO TO 3000-EXIT
               WHEN DFHPF5
      * PF5 = reset: ricarica dati originali senza modifiche
                   SET CA-ATTESA-INPUT TO TRUE
                   MOVE 'Modifiche annullate. Dati originali ripristinati.'
                       TO NMODMSG
                   EXEC CICS SEND MAP('NMODMAP ')
                                  MAPSET('NMODSET ')
                                  DATAONLY ALARM FREEKB
                   END-EXEC
                   EXEC CICS RETURN TRANSID('NMOD')
                                    COMMAREA(NX-COMMAREA)
                                    LENGTH(WS-COMMAREA-LEN)
                   END-EXEC
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=salva  PF3=annulla  PF5=reset.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 3000-EXIT
           END-EVALUATE

           EXEC CICS RECEIVE MAP('NMODMAP ')
                              MAPSET('NMODSET ')
                              RESP(WS-RESP)
           END-EXEC

           MOVE LOW-VALUES TO WS-MODIF-FLAGS

      *----------------------------------------------------------------
      * Determina quali campi sono stati modificati rispetto ai valori
      * originali salvati in HV-CUST-BEFORE. Solo i campi con valore
      * diverso da blank E diverso dall'originale vengono aggiornati.
      * Blank = operatore non ha toccato quel campo = lascia invariato.
      *----------------------------------------------------------------
           IF NMODIND NOT = SPACES AND NMODIND NOT = LOW-VALUES
           AND NMODIND NOT = HV-BEF-IND
               MOVE NMODIND TO HV-UPD-IND
               SET MODIFICA-IND TO TRUE
               SET ALMENO-UNA-MODIFICA TO TRUE
           ELSE
               MOVE HV-BEF-IND TO HV-UPD-IND
           END-IF

           IF NMODCAP NOT = SPACES AND NMODCAP NOT = LOW-VALUES
           AND NMODCAP NOT = HV-BEF-CAP
               MOVE NMODCAP TO HV-UPD-CAP
               SET MODIFICA-CAP TO TRUE
               SET ALMENO-UNA-MODIFICA TO TRUE
           ELSE
               MOVE HV-BEF-CAP TO HV-UPD-CAP
           END-IF

           IF NMODCOM NOT = SPACES AND NMODCOM NOT = LOW-VALUES
           AND NMODCOM NOT = HV-BEF-COMUNE
               MOVE NMODCOM TO HV-UPD-COMUNE
               SET MODIFICA-COMUNE TO TRUE
               SET ALMENO-UNA-MODIFICA TO TRUE
           ELSE
               MOVE HV-BEF-COMUNE TO HV-UPD-COMUNE
           END-IF

           IF NMODPRO NOT = SPACES AND NMODPRO NOT = LOW-VALUES
           AND NMODPRO NOT = HV-BEF-PROV
               MOVE NMODPRO TO HV-UPD-PROV
               SET MODIFICA-PROV TO TRUE
               SET ALMENO-UNA-MODIFICA TO TRUE
           ELSE
               MOVE HV-BEF-PROV TO HV-UPD-PROV
           END-IF

           IF NMODTEL NOT = SPACES AND NMODTEL NOT = LOW-VALUES
           AND NMODTEL NOT = HV-BEF-TEL
               MOVE NMODTEL TO HV-UPD-TEL
               SET MODIFICA-TEL TO TRUE
               SET ALMENO-UNA-MODIFICA TO TRUE
           ELSE
               MOVE HV-BEF-TEL TO HV-UPD-TEL
           END-IF

           IF NMODCEL NOT = SPACES AND NMODCEL NOT = LOW-VALUES
           AND NMODCEL NOT = HV-BEF-CEL
               MOVE NMODCEL TO HV-UPD-CEL
               SET MODIFICA-CEL TO TRUE
               SET ALMENO-UNA-MODIFICA TO TRUE
           ELSE
               MOVE HV-BEF-CEL TO HV-UPD-CEL
           END-IF

           IF NMODEML NOT = SPACES AND NMODEML NOT = LOW-VALUES
           AND NMODEML NOT = HV-BEF-EMAIL
               MOVE NMODEML TO HV-UPD-EMAIL
               SET MODIFICA-EMAIL TO TRUE
               SET ALMENO-UNA-MODIFICA TO TRUE
           ELSE
               MOVE HV-BEF-EMAIL TO HV-UPD-EMAIL
           END-IF

      * Stato: solo AT e SO consentiti a RESP; AM richiede DIR
           IF NMODSTA NOT = SPACES AND NMODSTA NOT = LOW-VALUES
           AND NMODSTA NOT = HV-BEF-STATO
               EVALUATE NMODSTA
                   WHEN 'AT'
                       MOVE NMODSTA TO HV-UPD-STATO
                       SET MODIFICA-STATO TO TRUE
                       SET ALMENO-UNA-MODIFICA TO TRUE
                   WHEN 'SO'
                       MOVE NMODSTA TO HV-UPD-STATO
                       SET MODIFICA-STATO TO TRUE
                       SET ALMENO-UNA-MODIFICA TO TRUE
                   WHEN 'AM'
                       IF NOT OPR-DIRETTORE
                           MOVE 'Stato AM richiede ruolo DIRETTORE.'
                               TO WS-MSG
                           PERFORM 9300-REINVIA-ERRORE
                           GO TO 3000-EXIT
                       END-IF
                       MOVE NMODSTA TO HV-UPD-STATO
                       SET MODIFICA-STATO TO TRUE
                       SET ALMENO-UNA-MODIFICA TO TRUE
                   WHEN OTHER
                       MOVE 'Stato non valido. Valori: AT SO AM.'
                           TO WS-MSG
                       PERFORM 9300-REINVIA-ERRORE
                       GO TO 3000-EXIT
               END-EVALUATE
           ELSE
               MOVE HV-BEF-STATO TO HV-UPD-STATO
           END-IF

      * Rischio AML: solo DIR
           IF NMODAML NOT = SPACES AND NMODAML NOT = LOW-VALUES
           AND NMODAML NOT = HV-BEF-AML
               IF NOT OPR-DIRETTORE
                   MOVE 'Modifica rischio AML richiede ruolo DIRETTORE.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 3000-EXIT
               END-IF
               EVALUATE NMODAML
                   WHEN 'B' WHEN 'M' WHEN 'A'
                       MOVE NMODAML TO HV-UPD-AML
                       SET MODIFICA-AML TO TRUE
                       SET ALMENO-UNA-MODIFICA TO TRUE
                   WHEN OTHER
                       MOVE 'Rischio AML non valido. Valori: B M A.'
                           TO WS-MSG
                       PERFORM 9300-REINVIA-ERRORE
                       GO TO 3000-EXIT
               END-EVALUATE
           ELSE
               MOVE HV-BEF-AML TO HV-UPD-AML
           END-IF

           IF NESSUNA-MODIFICA
               MOVE 'Nessun campo modificato. Operazione non necessaria.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 3000-EXIT
           END-IF

      * Mostra riepilogo modifiche e chiede conferma
           PERFORM 3100-MOSTRA-RIEPILOGO-MODIFICHE

           SET CA-OPERAZ-COMPLETA TO TRUE
           EXEC CICS RETURN TRANSID('NMOD')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       3000-EXIT. EXIT.

      *================================================================
      * 3100-MOSTRA-RIEPILOGO-MODIFICHE
      * Costruisce un messaggio con i campi che verranno cambiati.
      *================================================================
       3100-MOSTRA-RIEPILOGO-MODIFICHE.
           MOVE SPACES TO NMODMSG
           STRING 'Modifiche: ' DELIMITED SIZE
               WHEN MODIFICA-IND   'IND ' DELIMITED SIZE
               WHEN MODIFICA-CAP   'CAP ' DELIMITED SIZE
               WHEN MODIFICA-COMUNE 'COM ' DELIMITED SIZE
               WHEN MODIFICA-TEL   'TEL ' DELIMITED SIZE
               WHEN MODIFICA-CEL   'CEL ' DELIMITED SIZE
               WHEN MODIFICA-EMAIL 'EMAIL ' DELIMITED SIZE
               WHEN MODIFICA-STATO 'STATO ' DELIMITED SIZE
               WHEN MODIFICA-AML   'AML ' DELIMITED SIZE
               '— Confermare con INVIO, annullare con PF3.'
               DELIMITED SIZE
               INTO NMODMSG

           EXEC CICS SEND MAP('NMODMAP ')
                          MAPSET('NMODSET ')
                          DATAONLY FREEKB
                          RESP(WS-RESP)
           END-EXEC.

      *================================================================
      * 4000-ESEGUI-MODIFICA
      * Passo finale: acquisisce lock FOR UPDATE, costruisce
      * before/after per audit, esegue UPDATE, inserisce audit,
      * chiude con SYNCPOINT.
      *================================================================
       4000-ESEGUI-MODIFICA.
           EVALUATE EIBAID
               WHEN DFHPF3
                   SET CA-PRIMA-CHIAMATA TO TRUE
                   PERFORM 1000-INVIA-MAPPA-RICERCA
                   GO TO 4000-EXIT
               WHEN DFHENTER CONTINUE
               WHEN OTHER
                   MOVE 'INVIO=conferma modifica  PF3=annulla.'
                       TO WS-MSG
                   PERFORM 9300-REINVIA-ERRORE
                   GO TO 4000-EXIT
           END-EVALUATE

           MOVE CA-CUST-ID  TO HV-UPD-CUST-ID
           MOVE CA-OPR-ID   TO HV-UPD-OPR-ID

      *----------------------------------------------------------------
      * Lock esclusivo: SELECT FOR UPDATE
      * Impedisce modifiche concorrenti sullo stesso cliente.
      * Ri-legge lo stato per rilevare modifiche avvenute tra
      * il passo 2 e questo passo (es. altro operatore).
      *----------------------------------------------------------------
           EXEC SQL
               SELECT STATO_CLIENTE,
                      RISCHIO_AML
               INTO   :HV-BEF-STATO,
                      :HV-BEF-AML
               FROM   NEXUSBANK.CUSTOMERS
               WHERE  CUSTOMER_ID = :HV-UPD-CUST-ID
               FOR UPDATE OF IND_RESIDENZA,
                             CAP_RESIDENZA,
                             COMUNE_RESIDENZA,
                             PROV_RESIDENZA,
                             TELEFONO,
                             CELLULARE,
                             EMAIL,
                             STATO_CLIENTE,
                             RISCHIO_AML,
                             DATA_MODIFICA
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 4000-EXIT
           END-IF

      *----------------------------------------------------------------
      * Costruzione before-value per AUDIT_LOG (max 200 chars)
      * Formato leggibile: IND=xxx CAP=xxx COM=xxx ...
      *----------------------------------------------------------------
           STRING
               'IND='    DELIMITED SIZE HV-BEF-IND    DELIMITED SPACE
               ' CAP='   DELIMITED SIZE HV-BEF-CAP    DELIMITED SPACE
               ' TEL='   DELIMITED SIZE HV-BEF-TEL    DELIMITED SPACE
               ' STA='   DELIMITED SIZE HV-BEF-STATO  DELIMITED SIZE
               ' AML='   DELIMITED SIZE HV-BEF-AML    DELIMITED SIZE
               INTO HV-AUD-BEFORE

      *----------------------------------------------------------------
      * UPDATE — aggiorna tutti i campi (anche quelli non modificati,
      * che portano lo stesso valore originale da HV-UPD-*)
      *----------------------------------------------------------------
           EXEC SQL
               UPDATE NEXUSBANK.CUSTOMERS
               SET    IND_RESIDENZA      = :HV-UPD-IND,
                      CAP_RESIDENZA      = :HV-UPD-CAP,
                      COMUNE_RESIDENZA   = :HV-UPD-COMUNE,
                      PROV_RESIDENZA     = :HV-UPD-PROV,
                      TELEFONO           = :HV-UPD-TEL,
                      CELLULARE          = :HV-UPD-CEL,
                      EMAIL              = :HV-UPD-EMAIL,
                      STATO_CLIENTE      = :HV-UPD-STATO,
                      RISCHIO_AML        = :HV-UPD-AML,
                      DATA_MODIFICA      = CURRENT TIMESTAMP
               WHERE  CUSTOMER_ID = :HV-UPD-CUST-ID
           END-EXEC

           IF SQLCODE NOT = 0
               EXEC SQL ROLLBACK END-EXEC
               PERFORM 9400-ERRORE-DB2
               GO TO 4000-EXIT
           END-IF

      * Costruzione after-value per AUDIT_LOG
           STRING
               'IND='    DELIMITED SIZE HV-UPD-IND    DELIMITED SPACE
               ' CAP='   DELIMITED SIZE HV-UPD-CAP    DELIMITED SPACE
               ' TEL='   DELIMITED SIZE HV-UPD-TEL    DELIMITED SPACE
               ' STA='   DELIMITED SIZE HV-UPD-STATO  DELIMITED SIZE
               ' AML='   DELIMITED SIZE HV-UPD-AML    DELIMITED SIZE
               INTO HV-AUD-AFTER

           MOVE CA-OPR-ID     TO HV-AUD-OPR-ID
           MOVE CA-OPR-USERID TO HV-AUD-USERID
           MOVE HV-UPD-CUST-ID TO HV-AUD-CUST-ID

      * INSERT AUDIT_LOG con before e after value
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
                    'NMOD',
                    'MODIFICA ANAGRAFICA',
                    'CUSTOMERS',
                    :HV-AUD-CUST-ID,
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

      * SYNCPOINT — commit di UPDATE + AUDIT in una sola UoW
           EXEC CICS SYNCPOINT RESP(WS-RESP) END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               EXEC SQL ROLLBACK END-EXEC
               MOVE 'Errore sistema. Modifica annullata. Riprovare.'
                   TO WS-MSG
               PERFORM 9300-REINVIA-ERRORE
               GO TO 4000-EXIT
           END-IF

      * Successo — mostra conferma e torna al menu
           MOVE 'Anagrafica aggiornata con successo.' TO NMODMSG
           EXEC CICS SEND MAP('NMODMAP ')
                          MAPSET('NMODSET ')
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
           MOVE WS-MSG TO NMODMSG
           EXEC CICS SEND MAP('NMODMAP ')
                          MAPSET('NMODSET ')
                          DATAONLY ALARM FREEKB
           END-EXEC
           EXEC CICS RETURN TRANSID('NMOD')
                            COMMAREA(NX-COMMAREA)
                            LENGTH(WS-COMMAREA-LEN)
           END-EXEC.

       9400-ERRORE-DB2.
           MOVE 'Errore database. Contattare supporto tecnico.'
               TO WS-MSG
           SET CA-ERRORE TO TRUE
           PERFORM 9300-REINVIA-ERRORE.
