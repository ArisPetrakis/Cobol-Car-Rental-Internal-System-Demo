       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUST000.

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
       01  WS-FS-CUST             PIC XX.

       01  WS-ACTION              PIC X(4) VALUE SPACES.
       01  WS-MSG                 PIC X(62) VALUE SPACES.

       01  WS-IN.
           05  WS-CMD             PIC X(4) VALUE SPACES.
           05  WS-CUST-ID         PIC 9(10) VALUE 0.

       01  WS-SCR.
           05  WS-NAME            PIC X(40) VALUE SPACES.
           05  WS-PHONE           PIC X(15) VALUE SPACES.
           05  WS-EMAIL           PIC X(50) VALUE SPACES.
           05  WS-LIC             PIC X(20) VALUE SPACES.
           05  WS-LIC-EXP         PIC 9(8)  VALUE 0.
           05  WS-BL              PIC X(1)  VALUE 'N'.
           05  WS-ST              PIC X(1)  VALUE 'A'.

       01  WS-AUDIT.
           05  WS-NOW-TS          PIC 9(14).
           05  WS-USER            PIC X(10) VALUE "CLERK01".

       01  WS-CD.
           05  WS-CD-DATA         PIC X(21).

       01  WS-FLAG.
           05  WS-OK              PIC X VALUE 'Y'.

       PROCEDURE DIVISION.
       MAIN.
           OPEN I-O CUSTOMER-FILE
           IF WS-FS-CUST NOT = "00"
              DISPLAY "CUST000 FATAL: Cannot open CUSTOMER.IDX FS=" WS-FS-CUST
              GOBACK
           END-IF

           PERFORM RESET-SCREEN

           PERFORM UNTIL WS-ACTION = "EXIT"
              PERFORM DISPLAY-SCREEN
              PERFORM READ-COMMAND
              EVALUATE WS-ACTION
                WHEN "NEW"
                   PERFORM DO-NEW
                WHEN "LOAD"
                   PERFORM DO-LOAD
                WHEN "SAVE"
                   PERFORM DO-SAVE
                WHEN "INAC"
                   PERFORM DO-INAC
                WHEN "BLK"
                   PERFORM DO-BLK
                WHEN "EXIT"
                   CONTINUE
                WHEN OTHER
                   MOVE "Use NEW/LOAD/SAVE/INAC/BLK/EXIT" TO WS-MSG
              END-EVALUATE
           END-PERFORM

           CLOSE CUSTOMER-FILE
           GOBACK
           .

       DISPLAY-SCREEN.
           CALL "SYSTEM" USING "cls"
           CALL "SYSTEM" USING "clear"

           DISPLAY "CUST000 - CUSTOMER MAINTENANCE"
           DISPLAY "----------------------------------------"
           DISPLAY "Customer ID : " WS-CUST-ID
           DISPLAY "Name        : " WS-NAME
           DISPLAY "Phone       : " WS-PHONE
           DISPLAY "Email       : " WS-EMAIL
           DISPLAY "License No  : " WS-LIC
           DISPLAY "Lic Expiry  : " WS-LIC-EXP
           DISPLAY "Blacklist   : " WS-BL "   Status: " WS-ST
           DISPLAY "----------------------------------------"
           DISPLAY "CMD: NEW LOAD SAVE INAC BLK EXIT"
           DISPLAY "MSG: " WS-MSG
           .

       READ-COMMAND.
           MOVE SPACES TO WS-MSG
           DISPLAY "CMD: " WITH NO ADVANCING
           ACCEPT WS-CMD
           MOVE FUNCTION UPPER-CASE(WS-CMD) TO WS-ACTION
           .

       DO-NEW.
           PERFORM RESET-SCREEN

           DISPLAY "New Customer ID (10 digits): " WITH NO ADVANCING
           ACCEPT WS-CUST-ID

           DISPLAY "Name: " WITH NO ADVANCING
           ACCEPT WS-NAME
           DISPLAY "Phone: " WITH NO ADVANCING
           ACCEPT WS-PHONE
           DISPLAY "Email: " WITH NO ADVANCING
           ACCEPT WS-EMAIL
           DISPLAY "License No: " WITH NO ADVANCING
           ACCEPT WS-LIC
           DISPLAY "License Expiry (YYYYMMDD): " WITH NO ADVANCING
           ACCEPT WS-LIC-EXP

           MOVE 'N' TO WS-BL
           MOVE 'A' TO WS-ST

           MOVE "NEW loaded. Use SAVE." TO WS-MSG
           .

       DO-LOAD.
           DISPLAY "Load Customer ID: " WITH NO ADVANCING
           ACCEPT WS-CUST-ID

           MOVE WS-CUST-ID TO CUST-ID
           READ CUSTOMER-FILE
              INVALID KEY
                 MOVE "E101: Customer not found" TO WS-MSG
                 EXIT PARAGRAPH
           END-READ

           MOVE FULL-NAME         TO WS-NAME
           MOVE PHONE             TO WS-PHONE
           MOVE EMAIL             TO WS-EMAIL
           MOVE LICENSE-NO        TO WS-LIC
           MOVE LICENSE-EXPIRY-DT TO WS-LIC-EXP
           MOVE BLACKLIST-FLAG    TO WS-BL
           MOVE CUST-STATUS       TO WS-ST

           MOVE "Customer loaded." TO WS-MSG
           .

       DO-SAVE.
           PERFORM VALIDATE-SCREEN
           IF WS-OK NOT = 'Y'
              EXIT PARAGRAPH
           END-IF

           PERFORM BUILD-AUDIT

           MOVE WS-CUST-ID TO CUST-ID
           READ CUSTOMER-FILE
              INVALID KEY
                 PERFORM WRITE-NEW-CUSTOMER
              NOT INVALID KEY
                 PERFORM UPDATE-EXISTING-CUSTOMER
           END-READ
           .

       WRITE-NEW-CUSTOMER.
           MOVE WS-CUST-ID        TO CUST-ID
           MOVE WS-NAME           TO FULL-NAME
           MOVE WS-PHONE          TO PHONE
           MOVE WS-EMAIL          TO EMAIL
           MOVE WS-LIC            TO LICENSE-NO
           MOVE WS-LIC-EXP        TO LICENSE-EXPIRY-DT
           MOVE WS-BL             TO BLACKLIST-FLAG
           MOVE WS-ST             TO CUST-STATUS

           MOVE WS-NOW-TS         TO CREATED-TS
           MOVE WS-USER           TO CREATED-BY
           MOVE WS-NOW-TS         TO UPDATED-TS
           MOVE WS-USER           TO UPDATED-BY

           WRITE CUSTOMER-REC
              INVALID KEY
                 MOVE "E901: Write failed (duplicate key?)" TO WS-MSG
                 EXIT PARAGRAPH
           END-WRITE

           MOVE "OK: Customer created." TO WS-MSG
           .

       UPDATE-EXISTING-CUSTOMER.
           MOVE WS-NAME           TO FULL-NAME
           MOVE WS-PHONE          TO PHONE
           MOVE WS-EMAIL          TO EMAIL
           MOVE WS-LIC            TO LICENSE-NO
           MOVE WS-LIC-EXP        TO LICENSE-EXPIRY-DT
           MOVE WS-BL             TO BLACKLIST-FLAG
           MOVE WS-ST             TO CUST-STATUS

           MOVE WS-NOW-TS         TO UPDATED-TS
           MOVE WS-USER           TO UPDATED-BY

           REWRITE CUSTOMER-REC
              INVALID KEY
                 MOVE "E901: Update failed" TO WS-MSG
                 EXIT PARAGRAPH
           END-REWRITE

           MOVE "OK: Customer updated." TO WS-MSG
           .

       DO-INAC.
           IF WS-CUST-ID = 0
              MOVE "LOAD customer first." TO WS-MSG
              EXIT PARAGRAPH
           END-IF

           MOVE WS-CUST-ID TO CUST-ID
           READ CUSTOMER-FILE
              INVALID KEY
                 MOVE "E101: Customer not found" TO WS-MSG
                 EXIT PARAGRAPH
           END-READ

           PERFORM BUILD-AUDIT
           MOVE 'I' TO CUST-STATUS
           MOVE 'I' TO WS-ST
           MOVE WS-NOW-TS TO UPDATED-TS
           MOVE WS-USER   TO UPDATED-BY

           REWRITE CUSTOMER-REC
              INVALID KEY
                 MOVE "E901: Inactivate failed" TO WS-MSG
                 EXIT PARAGRAPH
           END-REWRITE

           MOVE "OK: Customer inactivated." TO WS-MSG
           .

       DO-BLK.
           IF WS-CUST-ID = 0
              MOVE "LOAD customer first." TO WS-MSG
              EXIT PARAGRAPH
           END-IF

           MOVE WS-CUST-ID TO CUST-ID
           READ CUSTOMER-FILE
              INVALID KEY
                 MOVE "E101: Customer not found" TO WS-MSG
                 EXIT PARAGRAPH
           END-READ

           PERFORM BUILD-AUDIT
           IF BLACKLIST-FLAG = 'Y'
              MOVE 'N' TO BLACKLIST-FLAG
              MOVE 'N' TO WS-BL
           ELSE
              MOVE 'Y' TO BLACKLIST-FLAG
              MOVE 'Y' TO WS-BL
           END-IF

           MOVE WS-NOW-TS TO UPDATED-TS
           MOVE WS-USER   TO UPDATED-BY

           REWRITE CUSTOMER-REC
              INVALID KEY
                 MOVE "E901: Blacklist toggle failed" TO WS-MSG
                 EXIT PARAGRAPH
           END-REWRITE

           MOVE "OK: Blacklist toggled." TO WS-MSG
           .

       VALIDATE-SCREEN.
           MOVE 'Y' TO WS-OK

           IF WS-CUST-ID = 0
              MOVE 'N' TO WS-OK
              MOVE "E101: Customer ID required" TO WS-MSG
           END-IF

           IF WS-OK = 'Y' AND WS-NAME = SPACES
              MOVE 'N' TO WS-OK
              MOVE "E105: Name required" TO WS-MSG
           END-IF

           IF WS-OK = 'Y' AND WS-LIC-EXP = 0
              MOVE 'N' TO WS-OK
              MOVE "E106: License expiry required" TO WS-MSG
           END-IF
           .

       BUILD-AUDIT.
           MOVE FUNCTION CURRENT-DATE TO WS-CD-DATA
           MOVE WS-CD-DATA(1:14) TO WS-NOW-TS
           .

       RESET-SCREEN.
           MOVE 0      TO WS-CUST-ID
           MOVE SPACES TO WS-NAME
           MOVE SPACES TO WS-PHONE
           MOVE SPACES TO WS-EMAIL
           MOVE SPACES TO WS-LIC
           MOVE 0      TO WS-LIC-EXP
           MOVE 'N'    TO WS-BL
           MOVE 'A'    TO WS-ST
           MOVE SPACES TO WS-MSG
           .
