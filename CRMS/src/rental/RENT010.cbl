       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. RENT010.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CUSTOMER-FILE ASSIGN TO "data/CUSTOMER.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS CUST-ID
               FILE STATUS  IS WS-FS-CUST.

           SELECT VEHICLE-FILE ASSIGN TO "data/VEHICLE.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS VEH-ID
               FILE STATUS  IS WS-FS-VEH.

           SELECT CONTRACT-FILE ASSIGN TO "data/CONTRACT.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS CTR-ID
               FILE STATUS  IS WS-FS-CON.

       DATA DIVISION.
       FILE SECTION.

       FD  CUSTOMER-FILE.
       01  CUSTOMER-REC.
           COPY CUSTOMER.

       FD  VEHICLE-FILE.
       01  VEHICLE-REC.
           COPY VEHICLE.

       FD  CONTRACT-FILE.
       01  CONTRACT-HDR-REC.
           COPY CONTRACT_HDR.

       WORKING-STORAGE SECTION.

       01  WS-FS-CUST              PIC XX.
       01  WS-FS-VEH               PIC XX.
       01  WS-FS-CON               PIC XX.

       01  WS-ACTION               PIC X(4) VALUE SPACES.
       01  WS-MSG                  PIC X(62) VALUE SPACES.

       01  WS-IN.
           05  WS-CUST-ID          PIC 9(10) VALUE 0.
           05  WS-VEH-ID           PIC 9(10) VALUE 0.
           05  WS-START-DT         PIC 9(8)  VALUE 0.
           05  WS-DUE-DT           PIC 9(8)  VALUE 0.
           05  WS-RATE-CAT         PIC X(3)  VALUE SPACES.
           05  WS-CMD              PIC X(4)  VALUE SPACES.

       01  WS-CALC.
           05  WS-EST-DAYS         PIC 9(4)  VALUE 0.
           05  WS-DAILY-CENTS      PIC 9(9)  VALUE 5000.  *> stub 50.00
           05  WS-EST-TOTAL        PIC 9(11) VALUE 0.

       01  WS-FLAG.
           05  WS-OK               PIC X VALUE 'Y'.

       01  WS-ERR.
           05  P-CODE              PIC X(4)  VALUE SPACES.
           05  P-TEXT              PIC X(50) VALUE SPACES.

       01  WS-AUDIT.
           05  WS-NOW-TS           PIC 9(14) VALUE 0.
           05  WS-USER             PIC X(10) VALUE "CLERK01".

       01  WS-CTR.
           05  WS-CTR-ID           PIC 9(12) VALUE 0.

       01  WS-CD.
           05  WS-CD-DATA          PIC X(21).

       PROCEDURE DIVISION.

       MAIN.
           PERFORM OPEN-FILES

           PERFORM UNTIL WS-ACTION = "EXIT"
              PERFORM DISPLAY-SCREEN
              PERFORM READ-INPUT
              IF WS-ACTION = "EXIT"
                 EXIT PERFORM
              END-IF

              EVALUATE WS-ACTION
                WHEN "CALC"
                   PERFORM DO-CALC
                WHEN "SAVE"
                   PERFORM DO-SAVE
                WHEN OTHER
                   MOVE "Use CALC / SAVE / EXIT" TO WS-MSG
              END-EVALUATE
           END-PERFORM

           PERFORM CLOSE-FILES
           GOBACK
           .

       OPEN-FILES.
           OPEN INPUT CUSTOMER-FILE
           IF WS-FS-CUST NOT = "00"
              MOVE "E901: Cannot open CUSTOMER.IDX" TO WS-MSG
              MOVE "EXIT" TO WS-ACTION
              EXIT PARAGRAPH
           END-IF

           OPEN I-O VEHICLE-FILE
           IF WS-FS-VEH NOT = "00"
              MOVE "E902: Cannot open VEHICLE.IDX" TO WS-MSG
              MOVE "EXIT" TO WS-ACTION
              EXIT PARAGRAPH
           END-IF

           OPEN I-O CONTRACT-FILE
           IF WS-FS-CON NOT = "00"
              MOVE "E903: Cannot open CONTRACT.IDX" TO WS-MSG
              MOVE "EXIT" TO WS-ACTION
              EXIT PARAGRAPH
           END-IF
           .

       CLOSE-FILES.
           CLOSE CUSTOMER-FILE
           CLOSE VEHICLE-FILE
           CLOSE CONTRACT-FILE
           .

       DISPLAY-SCREEN.
           CALL "SYSTEM" USING "cls"
           CALL "SYSTEM" USING "clear"

           DISPLAY "                                                                "
           DISPLAY "                  RENT010 - CREATE / ACTIVATE RENTAL            "
           DISPLAY "                                                                "
           DISPLAY "  Customer ID : (10 digits)                                     "
           DISPLAY "  Vehicle  ID : (10 digits)                                     "
           DISPLAY "  Start Date  : (YYYYMMDD)                                      "
           DISPLAY "  Due   Date  : (YYYYMMDD)                                      "
           DISPLAY "  Rate Cat    : (3 chars)                                       "

           DISPLAY "  CMD: CALC / SAVE / EXIT                                       "

           DISPLAY "  MSG: " WS-MSG
           DISPLAY "                                                                "
           .

       READ-INPUT.
           MOVE SPACES TO WS-MSG

           DISPLAY "CMD (CALC/SAVE/EXIT):" WITH NO ADVANCING
           ACCEPT WS-CMD
           MOVE FUNCTION UPPER-CASE(WS-CMD) TO WS-ACTION

           IF WS-ACTION = "EXIT"
              EXIT PARAGRAPH
           END-IF

           DISPLAY "Customer ID (10 digits): " WITH NO ADVANCING
           ACCEPT WS-CUST-ID

           DISPLAY "Vehicle  ID (10 digits): " WITH NO ADVANCING
           ACCEPT WS-VEH-ID

           DISPLAY "Start Date (YYYYMMDD): " WITH NO ADVANCING
           ACCEPT WS-START-DT

           DISPLAY "Due   Date (YYYYMMDD): " WITH NO ADVANCING
           ACCEPT WS-DUE-DT

           DISPLAY "Rate Cat (3 chars): " WITH NO ADVANCING
           ACCEPT WS-RATE-CAT

           MOVE FUNCTION UPPER-CASE(WS-RATE-CAT) TO WS-RATE-CAT

           IF WS-ACTION NOT = "CALC" AND WS-ACTION NOT = "SAVE"
              MOVE "Invalid CMD. Use CALC/SAVE/EXIT." TO WS-MSG
              MOVE SPACES TO WS-ACTION
           END-IF
           .

       DO-CALC.
           PERFORM VALIDATE-INPUT
           IF WS-OK = 'Y'
              PERFORM CALC-ESTIMATE
              MOVE "Estimate calculated (stub rate=5000 cents)." TO WS-MSG
           END-IF
           .

       DO-SAVE.
           PERFORM VALIDATE-INPUT
           IF WS-OK = 'Y' PERFORM VALIDATE-CUSTOMER END-IF
           IF WS-OK = 'Y' PERFORM VALIDATE-VEHICLE  END-IF
           IF WS-OK = 'Y' PERFORM BUILD-AUDIT      END-IF
           IF WS-OK = 'Y' PERFORM GEN-CTR-ID       END-IF
           IF WS-OK = 'Y' PERFORM CALC-ESTIMATE    END-IF
           IF WS-OK = 'Y' PERFORM WRITE-CONTRACT   END-IF
           IF WS-OK = 'Y' PERFORM UPDATE-VEH-RENTED END-IF

           IF WS-OK = 'Y'
                  STRING "OK: Contract " DELIMITED BY SIZE
                            WS-CTR-ID DELIMITED BY SIZE
                            " created; vehicle RENTED." DELIMITED BY SIZE
                            INTO WS-MSG
                  END-STRING
                  DISPLAY "CTR-ID: " WS-CTR-ID
           END-IF
           .

       VALIDATE-INPUT.
           MOVE 'Y' TO WS-OK

           IF WS-CUST-ID = 0
              MOVE "E101" TO P-CODE
              MOVE "Customer ID required" TO P-TEXT
              PERFORM SET-ERROR
           END-IF

           IF WS-OK = 'Y' AND WS-VEH-ID = 0
              MOVE "E201" TO P-CODE
              MOVE "Vehicle ID required" TO P-TEXT
              PERFORM SET-ERROR
           END-IF

           IF WS-OK = 'Y' AND WS-START-DT = 0
              MOVE "E301" TO P-CODE
              MOVE "Start date required" TO P-TEXT
              PERFORM SET-ERROR
           END-IF

           IF WS-OK = 'Y' AND WS-DUE-DT = 0
              MOVE "E301" TO P-CODE
              MOVE "Due date required" TO P-TEXT
              PERFORM SET-ERROR
           END-IF

           IF WS-OK = 'Y' AND WS-DUE-DT < WS-START-DT
              MOVE "E301" TO P-CODE
              MOVE "Due date must be >= start date" TO P-TEXT
              PERFORM SET-ERROR
           END-IF

           IF WS-OK = 'Y' AND WS-RATE-CAT = SPACES
              MOVE "E401" TO P-CODE
              MOVE "Rate category required" TO P-TEXT
              PERFORM SET-ERROR
           END-IF
           .

       VALIDATE-CUSTOMER.
           MOVE WS-CUST-ID TO CUST-ID OF CUSTOMER-REC
           READ CUSTOMER-FILE
              INVALID KEY
                 MOVE "E101" TO P-CODE
                 MOVE "Customer not found" TO P-TEXT
                 PERFORM SET-ERROR
           END-READ

           IF WS-OK = 'Y' AND CUST-STATUS NOT = 'A'
              MOVE "E102" TO P-CODE
              MOVE "Customer inactive" TO P-TEXT
              PERFORM SET-ERROR
           END-IF

           IF WS-OK = 'Y' AND BLACKLIST-FLAG = 'Y'
              MOVE "E103" TO P-CODE
              MOVE "Customer blacklisted" TO P-TEXT
              PERFORM SET-ERROR
           END-IF

           IF WS-OK = 'Y' AND LICENSE-EXPIRY-DT < WS-START-DT
              MOVE "E104" TO P-CODE
              MOVE "Driver license expired" TO P-TEXT
              PERFORM SET-ERROR
           END-IF
           .

       VALIDATE-VEHICLE.
           MOVE WS-VEH-ID TO VEH-ID OF VEHICLE-REC
           READ VEHICLE-FILE
              INVALID KEY
                 MOVE "E201" TO P-CODE
                 MOVE "Vehicle not found" TO P-TEXT
                 PERFORM SET-ERROR
           END-READ

           IF WS-OK = 'Y' AND VEH-STATUS NOT = 'A'
              MOVE "E202" TO P-CODE
              MOVE "Vehicle not available" TO P-TEXT
              PERFORM SET-ERROR
           END-IF
           .

       BUILD-AUDIT.
           MOVE FUNCTION CURRENT-DATE TO WS-CD-DATA
           *> WS-CD-DATA: YYYYMMDDHHMMSSss... (first 14 are enough)
           MOVE WS-CD-DATA(1:14) TO WS-NOW-TS
           .

       GEN-CTR-ID.
           *> CTR-ID = YYMMDDHHMMSS (12 digits)
           MOVE WS-NOW-TS(3:12) TO WS-CTR-ID
           .

       CALC-ESTIMATE.
           COMPUTE WS-EST-DAYS = (WS-DUE-DT - WS-START-DT) + 1
           IF WS-EST-DAYS < 1
              MOVE 1 TO WS-EST-DAYS
           END-IF
           COMPUTE WS-EST-TOTAL = WS-EST-DAYS * WS-DAILY-CENTS
           .

       WRITE-CONTRACT.
           MOVE WS-CTR-ID        TO CTR-ID
           MOVE WS-CUST-ID       TO CUST-ID OF CONTRACT-HDR-REC
           MOVE WS-VEH-ID        TO VEH-ID  OF CONTRACT-HDR-REC
           MOVE 1001            TO PICKUP-BRANCH-ID
           MOVE 1001            TO DROP-BRANCH-ID
           MOVE WS-START-DT      TO START-DT
           MOVE WS-DUE-DT        TO DUE-DT
           MOVE 0               TO RETURN-DT
           MOVE WS-RATE-CAT      TO RATE-CATEGORY
           MOVE WS-DAILY-CENTS   TO RATE-DAILY-CENTS
           MOVE 'A'             TO CTR-STATUS
           MOVE WS-EST-TOTAL     TO TOTAL-EST-CENTS
           MOVE 0               TO TOTAL-ACT-CENTS
           MOVE WS-NOW-TS        TO CREATED-TS OF CONTRACT-HDR-REC
           MOVE WS-USER          TO CREATED-BY OF CONTRACT-HDR-REC
           MOVE WS-NOW-TS        TO UPDATED-TS OF CONTRACT-HDR-REC
           MOVE WS-USER          TO UPDATED-BY OF CONTRACT-HDR-REC

           WRITE CONTRACT-HDR-REC
              INVALID KEY
                 MOVE "E901" TO P-CODE
                 MOVE "Contract write failed (duplicate key?)" TO P-TEXT
                 PERFORM SET-ERROR
           END-WRITE
           .

       UPDATE-VEH-RENTED.
           MOVE 'R' TO VEH-STATUS
           MOVE WS-NOW-TS TO UPDATED-TS OF VEHICLE-REC
           MOVE WS-USER   TO UPDATED-BY OF VEHICLE-REC
           REWRITE VEHICLE-REC
              INVALID KEY
                 MOVE "E901" TO P-CODE
                 MOVE "Vehicle update failed" TO P-TEXT
                 PERFORM SET-ERROR
           END-REWRITE
           .

      SET-ERROR.
           MOVE 'N' TO WS-OK
           STRING P-CODE DELIMITED BY SIZE
                  ": "  DELIMITED BY SIZE
                  P-TEXT DELIMITED BY SIZE
                  INTO WS-MSG
           END-STRING
           .
