      *================================================================
      * NXAUDIT.CBL — NexusBank Audit Subroutine
      * Chiamata con: EXEC CICS LINK PROGRAM('NXAUDIT ')
      *                              COMMAREA(NX-COMMAREA)
      *                              LENGTH(WS-COMMAREA-LEN)
      *
      * Funzione: centralizza ogni INSERT su NEXUSBANK.AUDIT_LOG.
      * Tutti i programmi CICS che modificano dati chiamano
      * questa subroutine invece di fare l'INSERT direttamente.
      * Vantaggi:
      *   - Singolo punto di manutenzione per la logica di audit
      *   - Formato log consistente su tutto il sistema
      *   - Arricchimento automatico con dati EIB (terminal, timestamp)
      *   - Failsafe: se l'audit fallisce, NON fa ABEND —
      *     scrive su CICS CSMT (log di sistema) e ritorna KO
      *     lasciando al chiamante la decisione di procedere.
      *
      * Input atteso in COMMAREA (campi CA-DATI-OPERAZIONE):
      *   CA-ACCT-ID       = account coinvolto
      *   CA-IMPORTO       = importo operazione (se applicabile)
      *   CA-CAUSALE       = tipo operazione (es. 'BONIFICO')
      *   CA-DESCRIZIONE   = dettaglio libero
      *   CA-OPR-ID        = operatore che ha eseguito
      *   CA-OPR-USERID    = RACF userid operatore
      *   CA-TRANSID       = transid CICS (da EIBTRNID)
      *   CA-RISPOSTA.CA-RETURN-CODE = esito operazione (0=OK, neg=KO)
      *
      * Output in COMMAREA:
      *   CA-RISPOSTA.CA-MESSAGGIO   = 'AUDIT OK' oppure 'AUDIT KO'
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    NXAUDIT.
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
      * Host variables per INSERT AUDIT_LOG
      *----------------------------------------------------------------
       01 HV-AUD.
          05 HV-AUD-OPR-ID          PIC S9(8)     COMP-3.
          05 HV-AUD-USERID          PIC X(08).
          05 HV-AUD-TRANSID         PIC X(04).
          05 HV-AUD-TIPO-OPERAZ     PIC X(30).
          05 HV-AUD-TABELLA         PIC X(30).
          05 HV-AUD-RECORD-ID       PIC S9(18)    COMP-3.
          05 HV-AUD-BEFORE-VAL      PIC X(200).
          05 HV-AUD-AFTER-VAL       PIC X(200).
          05 HV-AUD-RC              PIC S9(4)     COMP.
          05 HV-AUD-TERMINAL        PIC X(08).
          05 HV-AUD-ACCT-ID         PIC S9(12)    COMP-3.
          05 HV-AUD-IMPORTO         PIC S9(13)V99 COMP-3.

       01 WS-RESP                   PIC S9(8)     COMP.
       01 WS-COMMAREA-LEN           PIC S9(4)     COMP.
       01 WS-LOG-MSG                PIC X(120).

       COPY NXCOMM.

       PROCEDURE DIVISION.

       0000-MAIN.
           MOVE LENGTH OF NX-COMMAREA TO WS-COMMAREA-LEN

           IF EIBCALEN = ZERO
      * Chiamata diretta senza COMMAREA — errore di programmazione
               EXEC CICS ABEND ABCODE('NAUA') END-EXEC
           END-IF

           MOVE DFHCOMMAREA TO NX-COMMAREA
           PERFORM 1000-INSERISCI-AUDIT
           MOVE NX-COMMAREA TO DFHCOMMAREA
           EXEC CICS RETURN END-EXEC
           STOP RUN.

      *================================================================
      * 1000-INSERISCI-AUDIT
      * Costruisce e inserisce il record di audit.
      * Arricchisce i dati con informazioni EIB (terminal, timestamp).
      *================================================================
       1000-INSERISCI-AUDIT.
      * Popola host variables dalla COMMAREA
           MOVE CA-OPR-ID         TO HV-AUD-OPR-ID
           MOVE CA-OPR-USERID     TO HV-AUD-USERID
           MOVE CA-TRANSID        TO HV-AUD-TRANSID
           MOVE EIBTRMID          TO HV-AUD-TERMINAL
           MOVE CA-ACCT-ID        TO HV-AUD-ACCT-ID
           MOVE CA-IMPORTO        TO HV-AUD-IMPORTO
           MOVE CA-RETURN-CODE    TO HV-AUD-RC

      * Tipo operazione dalla causale
           EVALUATE CA-CAUSALE (1:3)
               WHEN 'DEP'
                   MOVE 'DEPOSITO'              TO HV-AUD-TIPO-OPERAZ
                   MOVE 'ACCOUNTS'              TO HV-AUD-TABELLA
               WHEN 'WIT'
                   MOVE 'PRELIEVO'              TO HV-AUD-TIPO-OPERAZ
                   MOVE 'ACCOUNTS'              TO HV-AUD-TABELLA
               WHEN 'BON'
                   MOVE 'BONIFICO'              TO HV-AUD-TIPO-OPERAZ
                   MOVE 'ACCOUNTS/TRANSACTIONS' TO HV-AUD-TABELLA
               WHEN 'ACC'
                   MOVE 'APERTURA CONTO'        TO HV-AUD-TIPO-OPERAZ
                   MOVE 'ACCOUNTS'              TO HV-AUD-TABELLA
               WHEN 'LOG'
                   MOVE 'LOGIN OPERATORE'       TO HV-AUD-TIPO-OPERAZ
                   MOVE 'OPERATORS'             TO HV-AUD-TABELLA
               WHEN 'OUT'
                   MOVE 'LOGOUT OPERATORE'      TO HV-AUD-TIPO-OPERAZ
                   MOVE 'OPERATORS'             TO HV-AUD-TABELLA
               WHEN 'BLK'
                   MOVE 'BLOCCO CONTO'          TO HV-AUD-TIPO-OPERAZ
                   MOVE 'ACCOUNTS'              TO HV-AUD-TABELLA
               WHEN OTHER
                   MOVE CA-CAUSALE             TO HV-AUD-TIPO-OPERAZ
                   MOVE 'ACCOUNTS'              TO HV-AUD-TABELLA
           END-EVALUATE

           MOVE CA-ACCT-ID TO HV-AUD-RECORD-ID

      * Before/after value: formato stringa per leggibilità
           STRING 'ACCT='    DELIMITED SIZE
                  CA-ACCT-ID DELIMITED SIZE
                  ' IMP='    DELIMITED SIZE
                  CA-IMPORTO DELIMITED SIZE
               INTO HV-AUD-AFTER-VAL

           MOVE CA-DESCRIZIONE TO HV-AUD-BEFORE-VAL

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
                    :HV-AUD-TRANSID,
                    :HV-AUD-TIPO-OPERAZ,
                    :HV-AUD-TABELLA,
                    :HV-AUD-RECORD-ID,
                    :HV-AUD-BEFORE-VAL,
                    :HV-AUD-AFTER-VAL,
                    :HV-AUD-RC,
                    :HV-AUD-TERMINAL)
           END-EXEC

           EVALUATE SQLCODE
               WHEN 0
                   MOVE 'AUDIT OK' TO CA-MESSAGGIO
               WHEN OTHER
      * Audit fallito — NON fare ABEND, scrivere su log di sistema
      * e ritornare KO al chiamante che deciderà il comportamento.
                   STRING 'NXAUDIT: INSERT fallito SQLCODE='
                          DELIMITED SIZE
                          SQLCODE DELIMITED SIZE
                          ' OPR=' HV-AUD-USERID DELIMITED SIZE
                       INTO WS-LOG-MSG

                   EXEC CICS WRITEQ TD QUEUE('CSMT')
                                       FROM(WS-LOG-MSG)
                                       LENGTH(LENGTH OF WS-LOG-MSG)
                   END-EXEC

                   MOVE 'AUDIT KO — vedere CSMT per dettagli.'
                       TO CA-MESSAGGIO
           END-EVALUATE.
