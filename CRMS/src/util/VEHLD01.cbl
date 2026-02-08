       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. VEHLD01.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT VEHICLE-FILE ASSIGN TO "data/VEHICLE.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS VEH-ID
               FILE STATUS  IS WS-FS-VEH.

       DATA DIVISION.
       FILE SECTION.
       FD  VEHICLE-FILE.
       01  VEHICLE-REC.
           COPY VEHICLE.

       WORKING-STORAGE SECTION.
       01  WS-FS-VEH  PIC XX.
    01  P-ID       PIC 9(5).
    01  P-PLATE    PIC X(10).
    01  P-VIN      PIC X(20).
    01  P-MAKE     PIC X(20).
    01  P-MODEL    PIC X(20).
    01  P-CAT      PIC X(3).
    01  P-BRH      PIC 9(4).
    01  P-ODO      PIC 9(9).
    01  P-ST       PIC X(1).
    01  P-SVC      PIC 9(8).

       PROCEDURE DIVISION.
       MAIN.
           OPEN OUTPUT VEHICLE-FILE

           MOVE 1 TO P-ID
           MOVE "ZZA-1234" TO P-PLATE
           MOVE "VIN00000000000000001" TO P-VIN
           MOVE "TOYOTA" TO P-MAKE
           MOVE "YARIS" TO P-MODEL
           MOVE "ECO" TO P-CAT
           MOVE 1001 TO P-BRH
           MOVE 45210 TO P-ODO
           MOVE "A" TO P-ST
           MOVE 20250110 TO P-SVC
           PERFORM WRITE-VEH

           MOVE 2 TO P-ID
           MOVE "IOM-7788" TO P-PLATE
           MOVE "VIN00000000000000002" TO P-VIN
           MOVE "VW" TO P-MAKE
           MOVE "GOLF" TO P-MODEL
           MOVE "STD" TO P-CAT
           MOVE 1001 TO P-BRH
           MOVE 80350 TO P-ODO
           MOVE "A" TO P-ST
           MOVE 20251002 TO P-SVC
           PERFORM WRITE-VEH

           MOVE 3 TO P-ID
           MOVE "KYP-4455" TO P-PLATE
           MOVE "VIN00000000000000003" TO P-VIN
           MOVE "NISSAN" TO P-MAKE
           MOVE "QASHQAI" TO P-MODEL
           MOVE "SUV" TO P-CAT
           MOVE 1002 TO P-BRH
           MOVE 120500 TO P-ODO
           MOVE "R" TO P-ST
           MOVE 20241120 TO P-SVC
           PERFORM WRITE-VEH

           MOVE 4 TO P-ID
           MOVE "AAA-0001" TO P-PLATE
           MOVE "VIN00000000000000004" TO P-VIN
           MOVE "FORD" TO P-MAKE
           MOVE "FIESTA" TO P-MODEL
           MOVE "ECO" TO P-CAT
           MOVE 1002 TO P-BRH
           MOVE 23010 TO P-ODO
           MOVE "M" TO P-ST
           MOVE 20241201 TO P-SVC
           PERFORM WRITE-VEH

           CLOSE VEHICLE-FILE
           DISPLAY "VEHICLE.IDX created & seeded. FS=" WS-FS-VEH
           GOBACK.

    WRITE-VEH.
           MOVE P-ID    TO VEH-ID
           MOVE P-PLATE TO PLATE-NO
           MOVE P-VIN   TO VIN
           MOVE P-MAKE  TO MAKE
           MOVE P-MODEL TO MODEL
           MOVE P-CAT   TO CATEGORY
           MOVE P-BRH   TO BRANCH-ID
           MOVE P-ODO   TO ODOMETER-KM
           MOVE P-ST    TO VEH-STATUS
           MOVE P-SVC   TO LAST-SVC-DT

           MOVE 20260204000000 TO CREATED-TS
           MOVE "SYSLOAD"       TO CREATED-BY
           MOVE 20260204000000 TO UPDATED-TS
           MOVE "SYSLOAD"       TO UPDATED-BY

           WRITE VEHICLE-REC
             INVALID KEY
               DISPLAY "WRITE FAILED FOR VEH-ID=" VEH-ID " FS=" WS-FS-VEH
           END-WRITE
           .
