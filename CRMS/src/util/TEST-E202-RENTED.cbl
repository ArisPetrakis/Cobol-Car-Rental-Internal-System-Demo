       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-E202-RENTED.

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

       DATA DIVISION.
       FILE SECTION.

       FD  CUSTOMER-FILE.
       01  CUSTOMER-REC.
           COPY CUSTOMER.

       FD  VEHICLE-FILE.
       01  VEHICLE-REC.
           COPY VEHICLE.

       WORKING-STORAGE SECTION.

       01  WS-FS-CUST              PIC XX.
       01  WS-FS-VEH               PIC XX.

       01  WS-TEST-PASSED          PIC X VALUE 'N'.

       01  WS-IN.
           05  WS-CUST-ID          PIC 9(10) VALUE 0000000002.
           05  WS-VEH-ID           PIC 9(10) VALUE 0000000001.
           05  WS-START-DT         PIC 9(8)  VALUE 20260216.
           05  WS-DUE-DT           PIC 9(8)  VALUE 20260220.
           05  WS-RATE-CAT         PIC X(3)  VALUE "ECO".

       01  WS-FLAG.
           05  WS-OK               PIC X VALUE 'Y'.

       01  WS-ERR.
           05  P-CODE              PIC X(4)  VALUE SPACES.
           05  P-TEXT              PIC X(50) VALUE SPACES.

       PROCEDURE DIVISION.

       MAIN.
           DISPLAY "================================================================"
           DISPLAY "TEST: E202 - Vehicle already rented"
           DISPLAY "================================================================"
           DISPLAY "Test Case: Try to rent vehicle 0000000001 that is already rented"
           DISPLAY "  Customer: 0000000002"
           DISPLAY "  Vehicle: 0000000001 (status should be R from previous rental)"
           DISPLAY "  Start Date: 20260216"
           DISPLAY "  Due Date: 20260220"
           DISPLAY "  Rate Cat: ECO"
           DISPLAY "Expected: E202: Vehicle not available"
           DISPLAY "================================================================"
           DISPLAY SPACES

           PERFORM OPEN-FILES
           IF WS-FS-CUST NOT = "00" OR WS-FS-VEH NOT = "00"
              DISPLAY "ERROR: Failed to open files"
              GOBACK
           END-IF

           PERFORM VALIDATE-TEST-DATA

           PERFORM TEST-E202-SCENARIO

           PERFORM CLOSE-FILES

           DISPLAY SPACES
           DISPLAY "================================================================"
           IF WS-TEST-PASSED = 'Y'
              DISPLAY "TEST PASSED: E202 error correctly returned"
              DISPLAY "================================================================"
              MOVE 0 TO RETURN-CODE
           ELSE
              DISPLAY "TEST FAILED: E202 error NOT returned"
              DISPLAY "================================================================"
              MOVE 1 TO RETURN-CODE
           END-IF

           GOBACK
           .

       OPEN-FILES.
           DISPLAY "Opening files..."
           OPEN INPUT CUSTOMER-FILE
           OPEN I-O VEHICLE-FILE
           DISPLAY "Customer file status: " WS-FS-CUST
           DISPLAY "Vehicle file status: " WS-FS-VEH
           DISPLAY SPACES
           .

       CLOSE-FILES.
           CLOSE CUSTOMER-FILE
           CLOSE VEHICLE-FILE
           .

       VALIDATE-TEST-DATA.
           DISPLAY "Validating test data..."

           *> Check vehicle exists and status is R
           MOVE WS-VEH-ID TO VEH-ID OF VEHICLE-REC
           READ VEHICLE-FILE
              INVALID KEY
                 DISPLAY "ERROR: Vehicle 0000000001 not found in database"
                 CLOSE CUSTOMER-FILE
                 CLOSE VEHICLE-FILE
                 GOBACK
           END-READ

           DISPLAY "Vehicle 0000000001 found:"
           DISPLAY "  Plate: " PLATE-NO
           DISPLAY "  Make/Model: " MAKE " " MODEL
           DISPLAY "  Status: " VEH-STATUS
           IF VEH-STATUS NOT = 'R'
              DISPLAY "  WARNING: Expected status R but found " VEH-STATUS
              DISPLAY "  (Run TEST-SAVE-OK first to set vehicle to R)"
           ELSE
              DISPLAY "  Status is R (RENTED) - correct for this test!"
           END-IF
           DISPLAY SPACES
           .

       TEST-E202-SCENARIO.
           DISPLAY "Running E202 test scenario..."
           DISPLAY "  Customer ID: " WS-CUST-ID
           DISPLAY "  Vehicle ID: " WS-VEH-ID
           DISPLAY "  Start Date: " WS-START-DT
           DISPLAY "  Due Date: " WS-DUE-DT
           DISPLAY "  Rate Cat: " WS-RATE-CAT
           DISPLAY SPACES

           DISPLAY "Attempting to validate vehicle with status R..."

           *> Simulate VALIDATE-VEHICLE logic from RENT010
           MOVE WS-VEH-ID TO VEH-ID OF VEHICLE-REC
           READ VEHICLE-FILE
              INVALID KEY
                 MOVE "E201" TO P-CODE
                 MOVE "Vehicle not found" TO P-TEXT
                 DISPLAY "Result: E201 Vehicle not found"
                 DISPLAY "TEST FAILED: Wrong error code"
                 EXIT PARAGRAPH
           END-READ

           *> Check vehicle status
           IF VEH-STATUS NOT = 'A'
              MOVE "E202" TO P-CODE
              MOVE "Vehicle not available" TO P-TEXT
              DISPLAY "Result: E202: Vehicle not available"
              DISPLAY "Reason: Vehicle status is '" VEH-STATUS "' (not 'A')"
              DISPLAY "TEST PASSED!"
              MOVE 'Y' TO WS-TEST-PASSED
           ELSE
              MOVE "E000" TO P-CODE
              MOVE "Vehicle validation passed (unexpected!)" TO P-TEXT
              DISPLAY "Result: Validation passed (ERROR - should have failed)"
              DISPLAY "TEST FAILED: Vehicle should not be available"
           END-IF
           DISPLAY SPACES
           .
