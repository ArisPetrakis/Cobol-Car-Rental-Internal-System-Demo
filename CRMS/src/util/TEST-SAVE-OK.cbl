       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-SAVE-OK.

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

       01  WS-TEST-PASSED          PIC X VALUE 'N'.
       01  WS-CONTRACT-CREATED     PIC X VALUE 'N'.
       01  WS-VEHICLE-UPDATED      PIC X VALUE 'N'.

       01  WS-IN.
           05  WS-CUST-ID          PIC 9(10) VALUE 0000000001.
           05  WS-VEH-ID           PIC 9(10) VALUE 0000000001.
           05  WS-START-DT         PIC 9(8)  VALUE 20260210.
           05  WS-DUE-DT           PIC 9(8)  VALUE 20260215.
           05  WS-RATE-CAT         PIC X(3)  VALUE "ECO".

       01  WS-CALC.
           05  WS-EST-DAYS         PIC 9(4)  VALUE 0.
           05  WS-DAILY-CENTS      PIC 9(9)  VALUE 5000.
           05  WS-EST-TOTAL        PIC 9(11) VALUE 0.

       01  WS-FLAG.
           05  WS-OK               PIC X VALUE 'Y'.

       01  WS-ERR.
           05  P-CODE              PIC X(4)  VALUE SPACES.
           05  P-TEXT              PIC X(50) VALUE SPACES.

       01  WS-AUDIT.
           05  WS-NOW-TS           PIC 9(14) VALUE 0.
           05  WS-USER             PIC X(10) VALUE "TESTUSER".

       01  WS-CTR.
           05  WS-CTR-ID           PIC 9(12) VALUE 0.

       01  WS-CD.
           05  WS-CD-DATA          PIC X(21).

       PROCEDURE DIVISION.

       MAIN.
           DISPLAY "================================================================"
           DISPLAY "TEST: SAVE with valid customer/vehicle"
           DISPLAY "================================================================"
           DISPLAY "Test Case: Create rental contract"
           DISPLAY "  Customer: 0000000001"
           DISPLAY "  Vehicle: 0000000001 (status A)"
           DISPLAY "  Start Date: 20260210"
           DISPLAY "  Due Date: 20260215"
           DISPLAY "  Rate Cat: ECO"
           DISPLAY "Expected: Contract created, vehicle status changed to R"
           DISPLAY "================================================================"
           DISPLAY SPACES

           PERFORM OPEN-FILES
           IF WS-FS-CUST NOT = "00" OR WS-FS-VEH NOT = "00" OR WS-FS-CON NOT = "00"
              DISPLAY "ERROR: Failed to open files"
              GOBACK
           END-IF

           PERFORM VALIDATE-TEST-DATA
           IF WS-OK = 'N'
              PERFORM CLOSE-FILES
              GOBACK
           END-IF

           PERFORM TEST-SAVE-SCENARIO

           PERFORM VERIFY-RESULTS

           PERFORM CLOSE-FILES

           DISPLAY SPACES
           DISPLAY "================================================================"
           IF WS-TEST-PASSED = 'Y'
              DISPLAY "TEST PASSED: Contract saved successfully!"
              DISPLAY "================================================================"
              MOVE 0 TO RETURN-CODE
           ELSE
              DISPLAY "TEST FAILED: Contract not saved correctly"
              DISPLAY "================================================================"
              MOVE 1 TO RETURN-CODE
           END-IF

           GOBACK
           .

       OPEN-FILES.
           DISPLAY "Opening files..."
           OPEN INPUT CUSTOMER-FILE
           OPEN I-O VEHICLE-FILE
           OPEN I-O CONTRACT-FILE
           DISPLAY "Customer file status: " WS-FS-CUST
           DISPLAY "Vehicle file status: " WS-FS-VEH
           DISPLAY "Contract file status: " WS-FS-CON
           DISPLAY SPACES
           .

       CLOSE-FILES.
           CLOSE CUSTOMER-FILE
           CLOSE VEHICLE-FILE
           CLOSE CONTRACT-FILE
           .

       VALIDATE-TEST-DATA.
           DISPLAY "Validating test data..."
           MOVE 'Y' TO WS-OK

           *> Check customer exists
           MOVE WS-CUST-ID TO CUST-ID OF CUSTOMER-REC
           READ CUSTOMER-FILE
              INVALID KEY
                 DISPLAY "ERROR: Customer 0000000001 not found"
                 MOVE 'N' TO WS-OK
           END-READ

           IF WS-OK = 'Y'
              DISPLAY "  Customer found: " FULL-NAME
              IF CUST-STATUS NOT = 'A'
                 DISPLAY "  ERROR: Customer status is not A"
                 MOVE 'N' TO WS-OK
              ELSE
                 DISPLAY "  Customer status: A (Active)"
              END-IF
           END-IF

           *> Check vehicle exists and is available
           IF WS-OK = 'Y'
              MOVE WS-VEH-ID TO VEH-ID OF VEHICLE-REC
              READ VEHICLE-FILE
                 INVALID KEY
                    DISPLAY "ERROR: Vehicle 0000000001 not found"
                    MOVE 'N' TO WS-OK
              END-READ
           END-IF

           IF WS-OK = 'Y'
              DISPLAY "  Vehicle found: " MAKE " " MODEL
              DISPLAY "  Vehicle status: " VEH-STATUS
              IF VEH-STATUS NOT = 'A'
                 DISPLAY "  ERROR: Vehicle status is not A (Available)"
                 MOVE 'N' TO WS-OK
              ELSE
                 DISPLAY "  Vehicle is available!"
              END-IF
           END-IF

           DISPLAY SPACES
           .

       TEST-SAVE-SCENARIO.
           DISPLAY "Running SAVE scenario..."
           
           *> Build audit timestamp
           PERFORM BUILD-AUDIT
           PERFORM GEN-CTR-ID

           *> Validate input
           PERFORM VALIDATE-INPUT
           IF WS-OK = 'N'
              DISPLAY "Validation failed: " P-CODE " " P-TEXT
              EXIT PARAGRAPH
           END-IF

           *> Validate customer
           PERFORM VALIDATE-CUSTOMER
           IF WS-OK = 'N'
              DISPLAY "Customer validation failed: " P-CODE " " P-TEXT
              EXIT PARAGRAPH
           END-IF

           *> Validate vehicle
           PERFORM VALIDATE-VEHICLE
           IF WS-OK = 'N'
              DISPLAY "Vehicle validation failed: " P-CODE " " P-TEXT
              EXIT PARAGRAPH
           END-IF

           *> Calculate estimate
           PERFORM CALC-ESTIMATE

           *> Write contract
           PERFORM WRITE-CONTRACT
           IF WS-OK = 'N'
              DISPLAY "Contract write failed: " P-CODE " " P-TEXT
              EXIT PARAGRAPH
           END-IF

           *> Update vehicle status
           PERFORM UPDATE-VEH-RENTED
           IF WS-OK = 'N'
              DISPLAY "Vehicle update failed: " P-CODE " " P-TEXT
              EXIT PARAGRAPH
           END-IF

           IF WS-OK = 'Y'
              DISPLAY "SUCCESS: Contract created, vehicle set to RENTED"
           END-IF
           DISPLAY SPACES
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
           MOVE WS-CD-DATA(1:14) TO WS-NOW-TS
           .

       GEN-CTR-ID.
           MOVE WS-NOW-TS(3:12) TO WS-CTR-ID
           .

       CALC-ESTIMATE.
           COMPUTE WS-EST-DAYS = (WS-DUE-DT - WS-START-DT) + 1
           IF WS-EST-DAYS < 1
              MOVE 1 TO WS-EST-DAYS
           END-IF
           COMPUTE WS-EST-TOTAL = WS-EST-DAYS * WS-DAILY-CENTS
           DISPLAY "  Estimate: " WS-EST-DAYS " days x " WS-DAILY-CENTS 
                   " cents = " WS-EST-TOTAL " cents"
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
                 MOVE "Contract write failed" TO P-TEXT
                 PERFORM SET-ERROR
           END-WRITE

           IF WS-OK = 'Y'
              DISPLAY "  Contract " CTR-ID " written successfully"
              MOVE 'Y' TO WS-CONTRACT-CREATED
           END-IF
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

           IF WS-OK = 'Y'
              DISPLAY "  Vehicle " VEH-ID OF VEHICLE-REC " status set to R (RENTED)"
              MOVE 'Y' TO WS-VEHICLE-UPDATED
           END-IF
           .

       VERIFY-RESULTS.
           DISPLAY "Verifying results..."

           *> Check contract was created
           MOVE WS-CTR-ID TO CTR-ID
           READ CONTRACT-FILE
              INVALID KEY
                 DISPLAY "  ERROR: Contract not found in database"
                 EXIT PARAGRAPH
           END-READ

           DISPLAY "  Contract verified: " CTR-ID
           DISPLAY "    Customer: " CUST-ID OF CONTRACT-HDR-REC
           DISPLAY "    Vehicle: " VEH-ID OF CONTRACT-HDR-REC
           DISPLAY "    Status: " CTR-STATUS

           *> Check vehicle status changed
           MOVE WS-VEH-ID TO VEH-ID OF VEHICLE-REC
           READ VEHICLE-FILE
              INVALID KEY
                 DISPLAY "  ERROR: Vehicle not found"
                 EXIT PARAGRAPH
           END-READ

           DISPLAY "  Vehicle verified: " VEH-ID OF VEHICLE-REC
           DISPLAY "    Status: " VEH-STATUS

           IF VEH-STATUS = 'R'
              DISPLAY "  Vehicle status correctly set to R (RENTED)"
              MOVE 'Y' TO WS-TEST-PASSED
           ELSE
              DISPLAY "  ERROR: Vehicle status is " VEH-STATUS " not R"
           END-IF
           .

       SET-ERROR.
           MOVE 'N' TO WS-OK
           .
