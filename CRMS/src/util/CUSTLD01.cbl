       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTLD01.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CUSTOMER-FILE ASSIGN TO "data/CUSTOMER.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS CUST-ID
               FILE STATUS  IS WS-FS-CUST.

       DATA DIVISION.
       FILE SECTION.
       FD  CUSTOMER-FILE.
       01  CUSTOMER-REC.
           COPY CUSTOMER.

       WORKING-STORAGE SECTION.
       01  WS-FS-CUST  PIC XX.
       01  P-ID         PIC 9(5).
       01  P-NAME       PIC X(50).
       01  P-PHONE      PIC X(20).
       01  P-EMAIL      PIC X(50).
       01  P-LIC        PIC X(10).
       01  P-EXP        PIC 9(8).
       01  P-BL         PIC X(1).
       01  P-ST         PIC X(1).

       PROCEDURE DIVISION.
       MAIN.
           OPEN OUTPUT CUSTOMER-FILE

           MOVE 1 TO P-ID
           MOVE "NIKOS PAPADOPOULOS" TO P-NAME
           MOVE "6900000001" TO P-PHONE
           MOVE "nikos@test.gr" TO P-EMAIL
           MOVE "LIC-001" TO P-LIC
           MOVE 20301231 TO P-EXP
           MOVE "N" TO P-BL
           MOVE "A" TO P-ST
           PERFORM WRITE-CUST

           MOVE 2 TO P-ID
           MOVE "MARIA IOANNOU" TO P-NAME
           MOVE "6900000002" TO P-PHONE
           MOVE "maria@test.gr" TO P-EMAIL
           MOVE "LIC-002" TO P-LIC
           MOVE 20281231 TO P-EXP
           MOVE "N" TO P-BL
           MOVE "A" TO P-ST
           PERFORM WRITE-CUST

           MOVE 3 TO P-ID
           MOVE "GEORGE BLACKLIST" TO P-NAME
           MOVE "6900000003" TO P-PHONE
           MOVE "gb@test.gr" TO P-EMAIL
           MOVE "LIC-003" TO P-LIC
           MOVE 20300101 TO P-EXP
           MOVE "Y" TO P-BL
           MOVE "A" TO P-ST
           PERFORM WRITE-CUST

           CLOSE CUSTOMER-FILE
           DISPLAY "CUSTOMER.IDX created & seeded. FS=" WS-FS-CUST
           GOBACK.

       WRITE-CUST.
           MOVE P-ID     TO CUST-ID
           MOVE P-NAME   TO FULL-NAME
           MOVE P-PHONE  TO PHONE
           MOVE P-EMAIL  TO EMAIL
           MOVE P-LIC    TO LICENSE-NO
           MOVE P-EXP    TO LICENSE-EXPIRY-DT
           MOVE P-BL     TO BLACKLIST-FLAG
           MOVE P-ST     TO CUST-STATUS

           MOVE 20260204000000 TO CREATED-TS
           MOVE "SYSLOAD"       TO CREATED-BY
           MOVE 20260204000000 TO UPDATED-TS
           MOVE "SYSLOAD"       TO UPDATED-BY

           WRITE CUSTOMER-REC
             INVALID KEY
               DISPLAY "WRITE FAILED FOR CUST-ID=" CUST-ID " FS=" WS-FS-CUST
           END-WRITE.
