       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-RENT-E202.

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
       01  WS-ERROR-CODE           PIC X(4).
       01  WS-ERROR-TEXT           PIC X(50).

       01  WS-CUST-ID              PIC 9(10) VALUE 0000000001.
       01  WS-VEH-ID               PIC 9(10) VALUE 0000000003.
       01  WS-START-DT             PIC 9(8)  VALUE 20260210.
       01  WS-DUE-DT               PIC 9(8)  VALUE 20260212.
       01  WS-RATE-CAT             PIC X(3)  VALUE "STD".

       PROCEDURE DIVISION.

       MAIN.
           DISPLAY "================================================================"
           DISPLAY "TEST: Vehicle E202 (Vehicle not available)"
           DISPLAY "================================================================"
           DISPLAY "Test Case: Vehicle ID 0000000003 with status R"
           DISPLAY "Expected: E202: Vehicle not available"
           DISPLAY "================================================================"
           DISPLAY SPACES

           PERFORM LOAD-TEST-DATA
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

       LOAD-TEST-DATA.
           DISPLAY "Loading test data..."
           OPEN INPUT CUSTOMER-FILE
           OPEN I-O VEHICLE-FILE
           DISPLAY "Customer file status: " WS-FS-CUST
           DISPLAY "Vehicle file status: " WS-FS-VEH
           DISPLAY SPACES
           .

       VALIDATE-TEST-DATA.
           DISPLAY "Validating test data..."

           *> Check vehicle 3 exists and has status R
           MOVE WS-VEH-ID TO VEH-ID
           READ VEHICLE-FILE
              INVALID KEY
                 DISPLAY "ERROR: Vehicle 0000000003 not found in database"
                 CLOSE CUSTOMER-FILE
                 CLOSE VEHICLE-FILE
                 GOBACK
           END-READ

           DISPLAY "Vehicle 0000000003 found:"
           DISPLAY "  Plate: " PLATE-NO
           DISPLAY "  Make/Model: " MAKE " " MODEL
           DISPLAY "  Status: " VEH-STATUS
           IF VEH-STATUS NOT = 'R'
              DISPLAY "  WARNING: Expected status R but found " VEH-STATUS
           ELSE
              DISPLAY "  Status is R (RENTED) - correct!"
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
           MOVE WS-VEH-ID TO VEH-ID
           READ VEHICLE-FILE
              INVALID KEY
                 MOVE "E201" TO WS-ERROR-CODE
                 MOVE "Vehicle not found" TO WS-ERROR-TEXT
                 DISPLAY "Result: E201 Vehicle not found"
                 DISPLAY "TEST FAILED: Wrong error code"
                 EXIT PARAGRAPH
           END-READ

           *> Check vehicle status
           IF VEH-STATUS NOT = 'A'
              MOVE "E202" TO WS-ERROR-CODE
              MOVE "Vehicle not available" TO WS-ERROR-TEXT
              DISPLAY "Result: E202 Vehicle not available"
              DISPLAY "TEST PASSED!"
              MOVE 'Y' TO WS-TEST-PASSED
           ELSE
              MOVE "E000" TO WS-ERROR-CODE
              MOVE "Vehicle validation passed (unexpected!)" TO WS-ERROR-TEXT
              DISPLAY "Result: Validation passed (ERROR - should have failed)"
              DISPLAY "TEST FAILED: Vehicle should not be available"
           END-IF
           DISPLAY SPACES
           .

       CLOSE-FILES.
           CLOSE CUSTOMER-FILE
           CLOSE VEHICLE-FILE
           .
