# NexusBank — Core Banking System

> **IBM Mainframe · COBOL · DB2 · CICS · z/OS**  
> Sistema bancario production-grade scritto secondo gli standard IBM Enterprise Banking.

---

## Indice

- [Cos'è NexusBank](#cosè-nexusbank)
- [Architettura](#architettura)
- [Struttura del Progetto](#struttura-del-progetto)
- [Database — Schema DB2](#database--schema-db2)
- [Programmi CICS Online](#programmi-cics-online)
- [Job Batch](#job-batch)
- [Modello di Sicurezza](#modello-di-sicurezza)
- [Garanzie ACID e Concorrenza](#garanzie-acid-e-concorrenza)
- [Prerequisiti di Sistema](#prerequisiti-di-sistema)
- [Guida al Deploy](#guida-al-deploy)
- [Ruoli Operatore](#ruoli-operatore)
- [Funzioni Disponibili](#funzioni-disponibili)
- [Changelog](#changelog)

---

## Cos'è NexusBank

NexusBank è un **Core Banking System completo e production-grade** progettato per girare su infrastruttura IBM mainframe (z/OS). Non è un prototipo: replica fedelmente i pattern architetturali usati nei sistemi bancari enterprise reali, con pieno supporto per:

- Gestione anagrafica clienti (persone fisiche e giuridiche)
- Conti correnti con IBAN generato automaticamente
- Operazioni bancarie in tempo reale: depositi, prelievi, bonifici
- Estratto conto con paginazione
- Calcolo interessi mensile (metodo amburghese)
- Audit trail immutabile su ogni operazione
- Compliance AML (Anti-Money Laundering) integrata
- Blocco/sblocco conti e pignoramento giudiziale

Il sistema è composto da **28 file** per un totale di oltre **8.800 righe** tra COBOL, SQL, BMS e JCL.

---

## Architettura

```
┌─────────────────────────────────────────────────────────────┐
│                    TERMINALE IBM 3270                        │
│              (interfaccia BMS — 5 mappe schermo)             │
└─────────────────────────┬───────────────────────────────────┘
                          │ CICS TS 6.1
┌─────────────────────────▼───────────────────────────────────┐
│                  PROGRAMMI CICS ONLINE                       │
│  NMNU · NEXS · NDEP · NWIT · NBON · NACC · NSTM            │
│  NMOD-CUST · NBLK-ACCT · NXAUDIT (subroutine)              │
└─────────────────────────┬───────────────────────────────────┘
                          │ EXEC SQL / EXEC CICS LINK
┌─────────────────────────▼───────────────────────────────────┐
│                   IBM Db2 13 for z/OS                        │
│   9 tabelle · 11 indici · 2 viste · 3 utenti segregati      │
└─────────────────────────┬───────────────────────────────────┘
                          │ IBM TWS Scheduler
┌─────────────────────────▼───────────────────────────────────┐
│                     JOB BATCH (z/OS)                         │
│         NEND-DAY · NINT-CALC · NSTMT-GEN                    │
└─────────────────────────────────────────────────────────────┘
```

La **COMMAREA** (`NXCOMM.CPY`) è la struttura dati standard passata tra tutti i programmi via `EXEC CICS LINK/XCTL`. Ha versione fissa (`0001`) per consentire aggiornamenti futuri senza ricompilazione dell'intera catena.

---

## Struttura del Progetto

```
nexusbank/
│
├── Copybooks (6)                    — Strutture dati condivise
│   ├── NXCUST.CPY                   Anagrafica cliente
│   ├── NXACCT.CPY                   Conto corrente (COMP-3 per valute)
│   ├── NXTRAN.CPY                   Record transazione (immutabile)
│   ├── NXAUDT.CPY                   Record audit log
│   ├── NXCOMM.CPY                   COMMAREA standard inter-programma
│   └── NXERR.CPY                    Codici errore e messaggi standard
│
├── DB2 Schema
│   ├── SCHEMA.sql                   DDL: 9 tabelle, 11 indici, 2 viste, GRANT
│   └── SEED-DATA.sql                DML: filiali, operatori, clienti, conti, tassi
│
├── BMS Maps (7)                     — Schermate terminale IBM 3270
│   ├── NMNU-MAP.bms                 Menu principale + login
│   ├── NEXS-MAP.bms                 Consulta saldo
│   ├── NDEP-MAP.bms                 Deposito
│   ├── NWIT-MAP.bms                 Prelievo
│   ├── NBON-MAP.bms                 Bonifico
│   ├── NACC-MAP.bms                 Apertura conto
│   ├── NSTM-MAP.bms                 Estratto conto (griglia 15 righe, PF7/PF8)
│   ├── NMOD-MAP.bms                 Modifica anagrafica cliente
│   └── NBLK-MAP.bms                 Blocco/sblocco conto
│
├── Programmi CICS Online (9 + 1 subroutine)
│   ├── NMNU.cbl                     Hub centrale: autenticazione RACF + routing
│   ├── NEXS.cbl                     Consulta saldo (JOIN a 3 tabelle)
│   ├── NDEP.cbl                     Deposito (flag AML ≥ 10.000 EUR)
│   ├── NWIT.cbl                     Prelievo (limiti per ruolo)
│   ├── NBON.cbl                     Bonifico (8 step DB2 in 1 UoW, SYNCPOINT)
│   ├── NACC.cbl                     Apertura conto (genera IBAN, solo RESP+)
│   ├── NSTM.cbl                     Estratto conto (bookmark paging)
│   ├── NMOD-CUST.cbl                Modifica anagrafica cliente
│   ├── NBLK-ACCT.cbl                Blocco/sblocco/pignoramento conto
│   └── NXAUDIT.cbl                  Subroutine audit (EXEC CICS LINK)
│
└── Batch (3 programmi + 3 JCL)
    ├── NEND-DAY.cbl / .jcl          Chiusura giornata (22:00)
    ├── NINT-CALC.cbl / .jcl         Calcolo interessi mensili (01:00 primo mese)
    └── NSTMT-GEN.cbl / .jcl         Estratti conto mensili AFP 132 col (03:00)
```

---

## Database — Schema DB2

### Tabelle principali

| Tabella | Ruolo | Note |
|---|---|---|
| `BRANCHES` | Filiali bancarie | ABI + CAB, stati AT/CH/SO |
| `CUSTOMERS` | Anagrafica clienti | Persone fisiche (F) e giuridiche (G), rischio AML B/M/A |
| `ACCOUNTS` | Conti correnti | IBAN univoco, saldo/disponibile/bloccato, fido |
| `TRANSACTIONS` | Movimenti contabili | **Immutabile — solo INSERT** |
| `AUDIT_LOG` | Log di sistema | **Immutabile — solo INSERT, mai UPDATE/DELETE** |
| `OPERATORS` | Operatori bancari | Ruoli CASS/RESP/DIR/ADMN, limite importo |
| `INTEREST_RATES` | Tassi per calcolo batch | Fasce per tipo conto, validità temporale |
| `HOLDS` | Blocchi su saldo | Motivo, importo bloccato, scadenza |
| `STANDING_ORDERS` | Bonifici ricorrenti | Frequenza S/M/T/A, prossima esecuzione |

### Viste di reportistica

| Vista | Contenuto |
|---|---|
| `V_CUSTOMER_POSITION` | Posizione completa cliente: anagrafica + conti attivi |
| `V_RECENT_TRANSACTIONS` | Movimenti degli ultimi 90 giorni con IBAN e dettagli |

### Utenti DB2 (segregazione per principio del minimo privilegio)

| Utente | Permessi |
|---|---|
| `NEXSCICS` | SELECT/INSERT/UPDATE su tabelle operative — nessun DDL |
| `NEXSBATC` | Accesso batch a conti, transazioni, tassi, standing orders |
| `NEXSREPT` | Solo SELECT sulle viste di reporting |

> **Regola fondamentale:** tutti i valori monetari sono `DECIMAL/COMP-3`. L'uso di `FLOAT` o `DOUBLE` per importi è vietato.

---

## Programmi CICS Online

### Flusso di navigazione

```
Login RACF → NMNU (menu) → scelta funzione → EXEC CICS XCTL → programma target
                                                                      │
                                                              ogni modifica saldo
                                                                      │
                                                              EXEC CICS LINK → NXAUDIT
```

### Dettaglio programmi

**`NMNU` — Menu Principale** (`TRANSID: NMNU`)  
Hub di autenticazione e navigazione. L'autenticazione è delegata a IBM RACF tramite External Security Manager: la password non transita mai in COBOL. Il programma verifica il profilo operatore su DB2 e determina le funzioni accessibili in base al ruolo.

**`NEXS` — Consulta Saldo** (`TRANSID: NEXS`)  
Mostra saldo contabile, disponibile e bloccato tramite JOIN a tre tabelle (ACCOUNTS, CUSTOMERS, BRANCHES). Operazione read-only, nessun lock acquisito.

**`NDEP` — Deposito** (`TRANSID: NDEP`)  
Accredita un importo su conto corrente. Acquisisce `SELECT ... FOR UPDATE` prima dell'UPDATE per prevenire race condition su depositi concorrenti. Flag AML automatico per importi ≥ 10.000 EUR (obbligo normativo). Ri-verifica stato del conto dopo acquisizione del lock.

**`NWIT` — Prelievo** (`TRANSID: NWIT`)  
Addebita un importo su conto corrente. Verifica capienza (saldo disponibile + fido) e limite importo per ruolo dell'operatore. `FOR UPDATE` obbligatorio.

**`NBON` — Bonifico** (`TRANSID: NBON`)  
Esegue il trasferimento fondi in **8 step DB2 all'interno di una singola Unit of Work**, terminata con `SYNCPOINT`. Garantisce atomicità totale: o il bonifico è completo o nessuna modifica viene confermata. Gestisce sia conti interni che IBAN esterni.

**`NACC` — Apertura Conto** (`TRANSID: NACC`)  
Crea un nuovo conto corrente e genera automaticamente l'IBAN secondo lo standard italiano. Accessibile solo a operatori con ruolo RESP o superiore.

**`NSTM` — Estratto Conto** (`TRANSID: NSTM`)  
Lista movimenti con paginazione bookmark-based (15 righe per pagina, navigazione PF7/PF8). Mostra data, causale, importo, segno e saldo progressivo.

**`NMOD-CUST` — Modifica Anagrafica Cliente** (`TRANSID: NMOD`)  
Flusso in 3 passi: ricerca per CF/PIVA → modifica → conferma. Campi modificabili: indirizzo, CAP, comune, provincia, telefono, cellulare, email, stato cliente, rischio AML. Campi immutabili: CF, PIVA, cognome/nome, data di nascita (le variazioni nominative richiedono procedura legale separata). Solo RESP+.

**`NBLK-ACCT` — Blocco/Sblocco Conto** (`TRANSID: NBLK`)  
Gestisce le transizioni di stato del conto tramite matrice validata:

| Operazione | Da → A | Ruolo minimo |
|---|---|---|
| BL — Blocca | AT/SO → BL | RESP |
| SB — Sblocca | BL/SO → AT | RESP |
| SO — Sospendi | AT → SO | RESP |
| PG — Pignora | AT/BL → PG | DIR (con riferimento legale obbligatorio) |

**`NXAUDIT` — Subroutine Audit**  
Richiamata via `EXEC CICS LINK` da ogni programma che modifica dati. Inserisce una riga in `AUDIT_LOG` con before value, after value, operatore, terminale, timestamp e TRANSID CICS.

---

## Job Batch

| Job | Orario | Funzione | Dipendenza |
|---|---|---|---|
| `NEND-DAY` | 22:00 ogni giorno | Chiusura giornata, checkpoint ogni 500 record, backup DB2, RUNSTATS | — |
| `NINT-CALC` | 01:00 primo del mese | Calcolo interessi con metodo **amburghese**, ritenuta fiscale **26%** | after NEND-DAY |
| `NSTMT-GEN` | 03:00 primo del mese | Generazione estratti conto mensili in formato **AFP 132 colonne** | after NINT-CALC |

I job sono schedulati su **IBM TWS** con dipendenze sequenziali garantite.

---

## Modello di Sicurezza

- **Autenticazione:** IBM RACF gestisce il signon CICS. La password non transita mai in COBOL.
- **Autorizzazione:** ogni programma verifica il ruolo dell'operatore (letto da `OPERATORS`) prima di eseguire operazioni privilegiate.
- **Segregazione DB2:** tre utenti con permessi minimi per il proprio ruolo (online / batch / reporting).
- **Audit trail immutabile:** ogni operazione che modifica un saldo genera una riga in `AUDIT_LOG` con before/after value. La tabella riceve solo `INSERT` — nessun `UPDATE` o `DELETE` è mai previsto né autorizzato via GRANT.
- **AML compliance:** flag automatico su depositi ≥ 10.000 EUR (D.Lgs. 231/2007).
- **Pignoramento:** richiede ruolo Direttore e riferimento legale obbligatorio.

---

## Garanzie ACID e Concorrenza

Ogni operazione che modifica un saldo segue questo schema obbligatorio:

```
SELECT ... FOR UPDATE OF SALDO, SALDO_DISPONIBILE   ← acquisisce lock
   ↓
ri-verifica stato conto con lock acquisito           ← conto potrebbe cambiare tra preview e conferma
   ↓
UPDATE saldo / INSERT transazione                    ← modifica atomica
   ↓
EXEC CICS LINK NXAUDIT                               ← audit before/after
   ↓
SYNCPOINT                                            ← conferma UoW
   ↓
(in caso di errore qualunque → ROLLBACK)
```

Il bonifico (`NBON`) esegue 8 statement DB2 nella stessa Unit of Work: addebito conto origine, accredito conto destinazione, due INSERT in TRANSACTIONS, aggiornamento DATA_ULT_MOVIMENTO, gestione IBAN esterno, audit origine e audit destinazione. O tutto o niente.

### Convenzioni obbligatorie

- Ogni `EXEC SQL` → `EVALUATE SQLCODE` obbligatorio
- Ogni `EXEC CICS` → `RESP(WS-RESP)` con controllo successivo
- Ogni operazione che modifica saldo → `INSERT AUDIT_LOG` via `NXAUDIT`
- Valori monetari: sempre `DECIMAL/COMP-3`, mai `FLOAT` o `DOUBLE`
- Paragrafi: `0000-MAIN`, `1000-*`, ..., `9000-ERRORE`, `9999-FINE`
- Prefissi variabili: `WS-` Working Storage · `HV-` Host Variable DB2 · `CA-` COMMAREA

---

## Prerequisiti di Sistema

| Componente | Versione minima |
|---|---|
| IBM z/OS | 2.5 |
| CICS Transaction Server | 6.1 |
| IBM Db2 for z/OS | 13 |
| IBM Enterprise COBOL | 6.4 |
| IBM RACF | incluso in z/OS |
| IBM Tivoli Workload Scheduler (TWS) | qualsiasi versione compatibile z/OS |
| IBM AFP | per stampa estratti conto |

---

## Guida al Deploy

Eseguire i passaggi **nell'ordine esatto** indicato. Ogni step dipende dal precedente.

### Step 1 — Preparazione Database

```sql
-- Eseguire in sequenza su IBM Db2 13 for z/OS
-- 1. Crea database, tablespace e strutture
\i SCHEMA.sql

-- 2. Inserisce i dati iniziali obbligatori (filiali, operatori, tassi)
\i SEED-DATA.sql
```

Il file `SCHEMA.sql` crea nell'ordine:
1. Database `NEXUSDB` e tablespace dedicati (CUSTTS, ACCTTS, TRANTS, AUDTTS)
2. Tutte le 9 tabelle con constraint e referential integrity
3. 11 indici ottimizzati per i pattern di accesso bancari
4. 2 viste di reporting
5. GRANT per i tre utenti DB2 (`NEXSCICS`, `NEXSBATC`, `NEXSREPT`)

### Step 2 — Compilazione COBOL

```jcl
//COMPILE  EXEC IGYWCL,
//         PARM.COBOL='LIB,APOST,NODYNAM,RENT,RMODE(ANY)',
//         PARM.LKED='LIST,MAP,RENT,REUS'
//COBOL.SYSLIB  DD DSN=NEXUSBANK.COPYLIB,DISP=SHR
//LKED.SYSLMOD  DD DSN=NEXUSBANK.LOADLIB,DISP=SHR
```

Compilare tutti i `.cbl` nella LOADLIB `NEXUSBANK.LOADLIB`. I copybook (`.CPY`) devono essere nella `NEXUSBANK.COPYLIB`. Ordine consigliato:

1. Prima i copybook (non richiedono compilazione, solo disponibilità nella SYSLIB)
2. `NXAUDIT.cbl` (subroutine — nessuna dipendenza da altri programmi)
3. Tutti gli altri `.cbl` in qualsiasi ordine

### Step 3 — Assembly Mappe BMS

```jcl
//MAPSASM  EXEC DFHMAPS,
//         MAPSET='NMNU-MAP,NEXS-MAP,NDEP-MAP,NWIT-MAP,
//                 NBON-MAP,NACC-MAP,NSTM-MAP,NMOD-MAP,NBLK-MAP'
```

Assemblare tutti i file `.bms` con il macro DFHMAPS di CICS. Produrrà i mapset pronti per l'installazione.

### Step 4 — Definizioni CICS (CSD)

Installare le definizioni CICS Resource Definition tramite CEDA o DFHCSDUP per ogni programma. Schema delle definizioni necessarie:

| Risorsa | Tipo | TRANSID |
|---|---|---|
| NMNU | PROGRAM + TRANSACTION | NMNU |
| NEXS | PROGRAM + TRANSACTION | NEXS |
| NDEP | PROGRAM + TRANSACTION | NDEP |
| NWIT | PROGRAM + TRANSACTION | NWIT |
| NBON | PROGRAM + TRANSACTION | NBON |
| NACC | PROGRAM + TRANSACTION | NACC |
| NSTM | PROGRAM + TRANSACTION | NSTM |
| NMOD | PROGRAM + TRANSACTION | NMOD |
| NBLK | PROGRAM + TRANSACTION | NBLK |
| NXAUDIT | PROGRAM (nessuna TRANSACTION — chiamato via LINK) | — |
| Tutti i mapset | MAPSET | — |

```
CEDA DEFINE PROGRAM(NMNU) GROUP(NEXUSBANK) LANGUAGE(COBOL) DATALOCATION(ANY)
CEDA DEFINE TRANSACTION(NMNU) GROUP(NEXUSBANK) PROGRAM(NMNU)
...
CEDA INSTALL GROUP(NEXUSBANK)
```

### Step 5 — Schedulazione Job Batch (IBM TWS)

Definire il job schedule in IBM Tivoli Workload Scheduler con le dipendenze sequenziali:

```
NEND-DAY   → ogni giorno alle 22:00
NINT-CALC  → primo del mese alle 01:00  (dipende da: NEND-DAY completato)
NSTMT-GEN  → primo del mese alle 03:00  (dipende da: NINT-CALC completato)
```

### Step 6 — Verifica

Dopo il deploy, verificare che il sistema sia operativo:

1. Avviare la transazione `NMNU` da un terminale 3270
2. Autenticarsi con un operatore presente nel SEED-DATA (es. utente RACF `NXADMIN01`)
3. Selezionare funzione `1` (Consulta saldo) e verificare la lettura dei conti seed
4. Consultare `AUDIT_LOG` su DB2 per confermare che il trail sia stato registrato

---

## Ruoli Operatore

| Codice | Ruolo | Accesso |
|---|---|---|
| `CASS` | Cassiere | Funzioni 1–5: consulta, deposito, prelievo, bonifico, estratto conto |
| `RESP` | Responsabile | Funzioni 1–8: include apertura conto, modifica anagrafica, blocco/sblocco |
| `DIR ` | Direttore | Tutte le funzioni + pignoramento (`PG`) + modifica rischio AML Alto |
| `ADMN` | Amministratore | Accesso completo incluse funzioni di sistema |

> Nota: il codice `DIR ` contiene uno spazio finale (4 caratteri fissi come da definizione COBOL `PIC X(04)`).

---

## Funzioni Disponibili

Accessibili dal menu principale (`NMNU`) digitando il numero corrispondente:

| N. | Funzione | TRANSID | Ruolo minimo |
|---|---|---|---|
| 1 | Consulta saldo | NEXS | CASS |
| 2 | Deposito | NDEP | CASS |
| 3 | Prelievo | NWIT | CASS |
| 4 | Bonifico | NBON | CASS |
| 5 | Estratto conto | NSTM | CASS |
| 6 | Apertura conto | NACC | RESP |
| 7 | Modifica anagrafica cliente | NMOD | RESP |
| 8 | Blocco/sblocco conto | NBLK | RESP |
| 9 | Fine sessione | — | tutti |

---

## Changelog

### v1.2 — Nuovi programmi CICS

- **Aggiunto `NMOD-CUST`** — Modifica anagrafica cliente (`TRANSID: NMOD`) con flusso 3 passi (ricerca → modifica → conferma), `SELECT FOR UPDATE`, before/after value in `AUDIT_LOG`, `ROLLBACK` su ogni errore.
- **Aggiunto `NBLK-ACCT`** — Blocco/sblocco/pignoramento conto (`TRANSID: NBLK`) con matrice di transizioni validata, gestione tabella `HOLDS` nella stessa UoW, riferimento legale obbligatorio per pignoramento.
- **Aggiunto `NACC-MAP.bms`** e **`NSTM-MAP.bms`** — mappe BMS precedentemente mancanti.
- **Aggiornato `NMNU.cbl`** — aggiunte voci 7 (NMOD) e 8 (NBLK), entrambe bloccate per ruolo CASSIERE.

### v1.1 — Fix critici

- **`NDEP.cbl` — race condition risolta:** aggiunto `SELECT ... FOR UPDATE OF SALDO, SALDO_DISPONIBILE` nel paragrafo `3000-ESEGUI-DEPOSITO`. Senza questo lock, depositi concorrenti sullo stesso conto producevano perdita silente di dati. Aggiunta ri-verifica stato conto con lock acquisito.
- **`NACC-MAP.bms` aggiunta:** mappa BMS per apertura conto mancante — ora deployabile.
- **`NSTM-MAP.bms` aggiunta:** mappa BMS per estratto conto con griglia 15 righe e paginazione PF7/PF8 — ora deployabile.
- **Rimosso `NINT-NSTMT.jcl`:** doppione parziale di `NINT-CALC.jcl` + `NSTMT-GEN.jcl`, rimosso per evitare esecuzioni doppie su IBM TWS.

---

*NexusBank — Core Banking System · IBM z/OS · COBOL · DB2 · CICS*
