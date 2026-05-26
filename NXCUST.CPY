      *================================================================
      * NXCUST.CPY — NexusBank Customer Record
      * Struttura dati anagrafica cliente.
      * Inclusa con: COPY NXCUST.
      * Usata da: tutti i programmi che accedono a CUSTOMERS.
      *================================================================
       01 NX-CUSTOMER-RECORD.
          05 NX-CUST-ID            PIC 9(10)      COMP.
          05 NX-CUST-CODICE-FISC   PIC X(16).
          05 NX-CUST-TIPO.
             10 NX-CUST-TIPO-CODE  PIC X(01).
                88 CUST-PERSONA-FISICA   VALUE 'F'.
                88 CUST-PERSONA-GIURID   VALUE 'G'.
          05 NX-CUST-COGNOME       PIC X(40).
          05 NX-CUST-NOME          PIC X(30).
          05 NX-CUST-RAGSOC        PIC X(70).
          05 NX-CUST-NASC-DATA     PIC X(10).
          05 NX-CUST-NASC-COMUNE   PIC X(40).
          05 NX-CUST-NASC-PROV     PIC X(02).
          05 NX-CUST-NASC-PAESE    PIC X(03).
          05 NX-CUST-RES-INDIRIZZO PIC X(60).
          05 NX-CUST-RES-CAP       PIC X(05).
          05 NX-CUST-RES-COMUNE    PIC X(40).
          05 NX-CUST-RES-PROV      PIC X(02).
          05 NX-CUST-TELEFONO      PIC X(20).
          05 NX-CUST-EMAIL         PIC X(80).
          05 NX-CUST-STATO.
             10 NX-CUST-STATO-CODE PIC X(02).
                88 CUST-ATTIVO          VALUE 'AT'.
                88 CUST-SOSPESO         VALUE 'SO'.
                88 CUST-CHIUSO          VALUE 'CH'.
                88 CUST-AML-BLOCCATO    VALUE 'AM'.
          05 NX-CUST-RISCHIO-AML   PIC X(01).
             88 CUST-RISCHIO-BASSO      VALUE 'B'.
             88 CUST-RISCHIO-MEDIO      VALUE 'M'.
             88 CUST-RISCHIO-ALTO       VALUE 'A'.
          05 NX-CUST-DATA-CREAZ    PIC X(10).
          05 NX-CUST-DATA-MOD      PIC X(10).
          05 NX-CUST-FILIALE-ID    PIC 9(04)      COMP.
          05 NX-CUST-FILLER        PIC X(10).
