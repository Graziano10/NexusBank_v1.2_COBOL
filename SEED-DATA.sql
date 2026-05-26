--==============================================================
-- SEED-DATA.sql — NexusBank dati iniziali (DML)
-- Eseguire dopo SCHEMA.sql e prima di avviare CICS.
-- Contiene: filiali, operatori di test, tassi interesse.
--
-- ATTENZIONE: le password operatori qui sotto sono di TEST.
-- In produzione: gestite da IBM RACF, non dal DB2.
--==============================================================

--==============================================================
-- FILIALI
-- ABI NexusBank: 03111 (fictizio per ambiente di test)
-- CAB: 4 cifre identificative per sede
--==============================================================
INSERT INTO NEXUSBANK.BRANCHES
    (BRANCH_ID, BRANCH_NAME, BRANCH_ABI, BRANCH_CAB,
     BRANCH_INDIRIZZO, BRANCH_COMUNE, BRANCH_PROV,
     BRANCH_CAP, BRANCH_TEL, BRANCH_STATO, BRANCH_DATA_APERTURA)
VALUES
    (1, 'Sede Centrale Bari',
     '03111', '04000',
     'Via Roma 1', 'Bari', 'BA', '70100',
     '080.000.0001', 'AT', '1990-01-15'),

    (2, 'Filiale Milano Centro',
     '03111', '01600',
     'Via Montenapoleone 8', 'Milano', 'MI', '20121',
     '02.000.0002', 'AT', '1995-06-01'),

    (3, 'Filiale Roma Prati',
     '03111', '03200',
     'Via Cola di Rienzo 45', 'Roma', 'RM', '00192',
     '06.000.0003', 'AT', '1998-03-10'),

    (4, 'Filiale Napoli Centro',
     '03111', '03400',
     'Via Toledo 120', 'Napoli', 'NA', '80132',
     '081.000.0004', 'AT', '2001-09-01'),

    (5, 'Filiale Torino Centro',
     '03111', '01000',
     'Via Po 55', 'Torino', 'TO', '10124',
     '011.000.0005', 'AT', '2003-04-15');

--==============================================================
-- OPERATORI DI TEST
-- RACF_USERID: identificatore su IBM RACF (8 chars, maiuscolo)
-- Ruoli: CASS=cassiere, RESP=responsabile, DIR=direttore, ADMN=admin
-- LIMITE_IMPORTO: massimo per singola operazione in EUR
--==============================================================
INSERT INTO NEXUSBANK.OPERATORS
    (RACF_USERID, COGNOME, NOME, RUOLO, BRANCH_ID,
     LIMITE_IMPORTO, STATO, DATA_CREAZIONE)
VALUES
    ('CASS0001', 'Rossi',    'Mario',    'CASS', 1,   5000.00, 'AT', '2020-01-10'),
    ('CASS0002', 'Bianchi',  'Laura',    'CASS', 1,   5000.00, 'AT', '2020-03-15'),
    ('CASS0003', 'Verdi',    'Giuseppe', 'CASS', 2,   5000.00, 'AT', '2021-05-20'),
    ('RESP0001', 'Ferrari',  'Anna',     'RESP', 1,  50000.00, 'AT', '2018-07-01'),
    ('RESP0002', 'Conti',    'Roberto',  'RESP', 2,  50000.00, 'AT', '2019-02-14'),
    ('RESP0003', 'Ricci',    'Giulia',   'RESP', 3,  50000.00, 'AT', '2017-11-30'),
    ('DIR 0001', 'Esposito', 'Carlo',    'DIR ', 1, 999999.99, 'AT', '2015-01-05'),
    ('DIR 0002', 'Romano',   'Elena',    'DIR ', 2, 999999.99, 'AT', '2016-06-01'),
    ('ADMN0001', 'Lombardi', 'Piero',    'ADMN', 1, 999999.99, 'AT', '2010-01-01');

--==============================================================
-- CLIENTI DI TEST
--==============================================================
INSERT INTO NEXUSBANK.CUSTOMERS
    (CODICE_FISCALE, TIPO_CLIENTE, COGNOME, NOME,
     DATA_NASCITA, COMUNE_NASCITA, PROV_NASCITA, PAESE_NASCITA,
     IND_RESIDENZA, CAP_RESIDENZA, COMUNE_RESIDENZA, PROV_RESIDENZA,
     TELEFONO, CELLULARE, EMAIL,
     STATO_CLIENTE, RISCHIO_AML, BRANCH_ID,
     DATA_CREAZIONE, DATA_MODIFICA, OPERATORE_CREAZ)
VALUES
    ('RSSMRA80A01F205X', 'F', 'Rossi', 'Marco',
     '1980-01-01', 'Milano', 'MI', 'ITA',
     'Via Garibaldi 10', '70100', 'Bari', 'BA',
     '080.111.2222', '333.111.2222', 'marco.rossi@email.it',
     'AT', 'B', 1, '2020-03-01', CURRENT TIMESTAMP, 10000001),

    ('BNCLRA75B42F839K', 'F', 'Bianchi', 'Laura',
     '1975-02-02', 'Roma', 'RM', 'ITA',
     'Corso Vittorio 55', '20121', 'Milano', 'MI',
     '02.222.3333', '347.222.3333', 'laura.bianchi@email.it',
     'AT', 'B', 2, '2019-07-15', CURRENT TIMESTAMP, 10000003),

    ('VRDGPP90C03H501Y', 'F', 'Verdi', 'Giuseppe',
     '1990-03-03', 'Napoli', 'NA', 'ITA',
     'Via Caracciolo 3', '80132', 'Napoli', 'NA',
     '081.333.4444', '320.333.4444', 'giuseppe.verdi@email.it',
     'AT', 'B', 4, '2022-01-10', CURRENT TIMESTAMP, 10000004),

    ('FRRNNX85D44L219Z', 'F', 'Ferrari', 'Anna',
     '1985-04-04', 'Torino', 'TO', 'ITA',
     'Via Po 12', '10124', 'Torino', 'TO',
     '011.444.5555', '389.444.5555', 'anna.ferrari@email.it',
     'AT', 'M', 5, '2018-11-20', CURRENT TIMESTAMP, 10000007),

    ('NXSMRT70E05F205W', 'G', NULL, NULL,
     NULL, NULL, NULL, 'ITA',
     'Via Industria 1', '70121', 'Bari', 'BA',
     '080.555.6666', NULL, 'info@nexusnova.it',
     'AT', 'B', 1, '2021-06-01', CURRENT TIMESTAMP, 10000001);

--==============================================================
-- CONTI CORRENTI DI TEST
-- IBAN formato: IT + 2 check + ABI(03111) + CAB(04000) + CC(12)
--==============================================================
INSERT INTO NEXUSBANK.ACCOUNTS
    (IBAN, CUSTOMER_ID, TIPO_CONTO, BRANCH_ID,
     SALDO, SALDO_DISPONIBILE, SALDO_BLOCCATO, FIDO,
     TASSO_AVERE, TASSO_DARE,
     STATO_CONTO, VALUTA, DATA_APERTURA, DATA_MODIFICA)
VALUES
    ('IT60031110400000001000001', 1000000000, 'CC', 1,
     15750.50, 15750.50, 0.00, 2000.00,
     0.00500, 0.08000,
     'AT', 'EUR', '2020-03-01', CURRENT TIMESTAMP),

    ('IT60031110400000001000002', 1000000000, 'RS', 1,
     8200.00, 8200.00, 0.00, 0.00,
     0.01200, 0.00000,
     'AT', 'EUR', '2020-04-15', CURRENT TIMESTAMP),

    ('IT60031110160000001000003', 1000000001, 'CC', 2,
     42300.75, 40300.75, 2000.00, 5000.00,
     0.00500, 0.08000,
     'AT', 'EUR', '2019-07-15', CURRENT TIMESTAMP),

    ('IT60031110340000001000004', 1000000002, 'CC', 4,
     1250.00, 1250.00, 0.00, 1000.00,
     0.00500, 0.08000,
     'AT', 'EUR', '2022-01-10', CURRENT TIMESTAMP),

    ('IT60031110100000001000005', 1000000003, 'IN', 5,
     125000.00, 125000.00, 0.00, 0.00,
     0.02500, 0.00000,
     'AT', 'EUR', '2018-11-20', CURRENT TIMESTAMP),

    ('IT60031110400000001000006', 1000000004, 'CC', 1,
     55000.00, 55000.00, 0.00, 10000.00,
     0.00500, 0.08000,
     'AT', 'EUR', '2021-06-01', CURRENT TIMESTAMP);

--==============================================================
-- TASSI DI INTERESSE
-- Struttura: per tipo conto, per fascia di saldo, con date validità
-- Tasso annuo lordo (la ritenuta 26% viene applicata dal batch)
--==============================================================

-- Conti Correnti (CC) — tasso base molto basso
INSERT INTO NEXUSBANK.INTEREST_RATES
    (TIPO_CONTO, FASCIA_DA, FASCIA_A, TASSO_ANNUO, DATA_INIZIO, DATA_FINE)
VALUES
    ('CC',     0.00,   4999.99, 0.00100, '2024-01-01', NULL),
    ('CC',  5000.00,  24999.99, 0.00300, '2024-01-01', NULL),
    ('CC', 25000.00,  99999.99, 0.00500, '2024-01-01', NULL),
    ('CC', 100000.00, NULL,     0.00800, '2024-01-01', NULL);

-- Conti Risparmio (RS) — tasso più alto per incentivare deposito
INSERT INTO NEXUSBANK.INTEREST_RATES
    (TIPO_CONTO, FASCIA_DA, FASCIA_A, TASSO_ANNUO, DATA_INIZIO, DATA_FINE)
VALUES
    ('RS',    0.00,   9999.99, 0.00800, '2024-01-01', NULL),
    ('RS', 10000.00,  49999.99, 0.01200, '2024-01-01', NULL),
    ('RS', 50000.00,  NULL,     0.01500, '2024-01-01', NULL);

-- Conti Deposito (DP) — vincolato, tasso più alto
INSERT INTO NEXUSBANK.INTEREST_RATES
    (TIPO_CONTO, FASCIA_DA, FASCIA_A, TASSO_ANNUO, DATA_INIZIO, DATA_FINE)
VALUES
    ('DP',    0.00,  NULL,     0.02000, '2024-01-01', NULL);

-- Conti Investimento (IN) — tasso competitivo
INSERT INTO NEXUSBANK.INTEREST_RATES
    (TIPO_CONTO, FASCIA_DA, FASCIA_A, TASSO_ANNUO, DATA_INIZIO, DATA_FINE)
VALUES
    ('IN',    0.00,   49999.99, 0.02000, '2024-01-01', NULL),
    ('IN', 50000.00,  199999.99, 0.02500, '2024-01-01', NULL),
    ('IN', 200000.00, NULL,      0.03000, '2024-01-01', NULL);

--==============================================================
-- MOVIMENTI INIZIALI DI TEST (per estratto conto non vuoto)
--==============================================================
INSERT INTO NEXUSBANK.TRANSACTIONS
    (ACCOUNT_ID, TIPO_TRANSAZIONE, IMPORTO, SEGNO,
     SALDO_POST_TRAN, CODICE_CAUSALE, DESCRIZIONE,
     DATA_CONTABILE, DATA_VALUTA, CANALE, STATO_TRAN)
VALUES
    (100000000000, 'DEP', 10000.00, 'A',
     10000.00, 'DEPCON', 'Versamento iniziale apertura conto',
     '2024-01-15', '2024-01-15', 'CATM', 'OK'),

    (100000000000, 'BON', 2500.00, 'D',
     7500.00, 'BONFAM', 'Affitto gennaio 2024',
     '2024-02-01', '2024-02-02', '3270', 'OK'),

    (100000000000, 'BIN', 8750.50, 'A',
     16250.50, 'STIPND', 'Accredito stipendio febbraio',
     '2024-02-28', '2024-02-28', 'CWEB', 'OK'),

    (100000000000, 'WIT', 500.00, 'D',
     15750.50, 'PRELIN', 'Prelievo contante',
     '2024-03-01', '2024-03-01', 'CATM', 'OK'),

    (100000000002, 'DEP', 45000.00, 'A',
     45000.00, 'DEPCON', 'Versamento iniziale',
     '2023-12-01', '2023-12-01', '3270', 'OK'),

    (100000000002, 'COM', 3.50, 'D',
     44996.50, 'COMM01', 'Commissione mensile tenuta conto',
     '2024-01-01', '2024-01-01', 'CBTC', 'OK'),

    (100000000002, 'BON', 2695.75, 'D',
     42300.75, 'BONFAM', 'Rata mutuo gennaio 2024',
     '2024-01-31', '2024-02-01', 'CWEB', 'OK');

--==============================================================
-- STANDING ORDERS DI TEST
--==============================================================
INSERT INTO NEXUSBANK.STANDING_ORDERS
    (ACCOUNT_ID, IBAN_BENEFICIARIO, NOME_BENEFICIARIO,
     IMPORTO, CAUSALE, DESCRIZIONE,
     FREQUENZA, GIORNO_ESECUZIONE,
     DATA_INIZIO, PROSSIMA_ESECUZ, STATO)
VALUES
    (100000000000,
     'IT60031110400000001000003',
     'Bianchi Laura',
     500.00, 'BONFAM', 'Affitto mensile',
     'M', 1, '2024-01-01', CURRENT DATE + 1 DAY, 'AT'),

    (100000000002,
     'IT60031110400000001000006',
     'NexusNova S.r.l.',
     2695.75, 'RATAMU', 'Rata mutuo immobiliare',
     'M', 28, '2023-12-01', CURRENT DATE + 1 DAY, 'AT');

COMMIT;
