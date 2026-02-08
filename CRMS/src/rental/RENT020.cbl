       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. RENT020.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CONTRACT-FILE ASSIGN TO "data/CONTRACT.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS CTR-ID OF CONTRACT-HDR-REC
               FILE STATUS  IS WS-FS-CON.

           SELECT VEHICLE-FILE ASSIGN TO "data/VEHICLE.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS VEH-ID OF VEHICLE-REC
               FILE STATUS  IS WS-FS-VEH.

       DATA DIVISION.
       FILE SECTION.

       FD  CONTRACT-FILE.
       01  CONTRACT-HDR-REC.
           COPY CONTRACT_HDR.

       FD  VEHICLE-FILE.
       01  VEHICLE-REC.
           COPY VEHICLE.

       WORKING-STORAGE SECTION.

       01  WS-FS-CON         PIC XX.
       01  WS-FS-VEH         PIC XX.

       01  WS-ACTION         PIC X(4) VALUE SPACES.
       01  WS-MSG            PIC X(62) VALUE SPACES.

       01  WS-ERR.
           05  WS-ERR-CODE   PIC X(4)  VALUE SPACES.
           05  WS-ERR-TEXT   PIC X(58) VALUE SPACES.

       01  WS-IN.
           05  WS-CTR-ID     PIC 9(12) VALUE 0.
           05  WS-RET-DT     PIC 9(8)  VALUE 0.
           05  WS-CMD        PIC X(4)  VALUE SPACES.

       01  WS-CALC.
           05  WS-BASE-DAYS  PIC 9(4) VALUE 0.
           05  WS-LATE-DAYS  PIC 9(4) VALUE 0.
           05  WS-DAILY-CENTS PIC 9(9) VALUE 0.
           05  WS-TOTAL-CENTS PIC 9(11) VALUE 0.

       01  WS-FLAG.
           05  WS-OK         PIC X VALUE 'Y'.

       01  WS-AUDIT.
           05  WS-NOW-TS     PIC 9(14).
           05  WS-USER       PIC X(10) VALUE "CLERK01".

       01  WS-CD.
           05  WS-CD-DATA    PIC X(21).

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
                WHEN "SAVE"
                   PERFORM DO-RETURN
                WHEN OTHER
                   MOVE "Use SAVE or EXIT" TO WS-MSG
              END-EVALUATE
           END-PERFORM

           PERFORM CLOSE-FILES
           GOBACK
           .

       OPEN-FILES.
           OPEN I-O CONTRACT-FILE
           IF WS-FS-CON NOT = "00"
              MOVE "E901: Cannot open CONTRACT.IDX" TO WS-MSG
              MOVE "EXIT" TO WS-ACTION
           END-IF

           OPEN I-O VEHICLE-FILE
           IF WS-FS-VEH NOT = "00"
              MOVE "E902: Cannot open VEHICLE.IDX" TO WS-MSG
              MOVE "EXIT" TO WS-ACTION
           END-IF
           .

       CLOSE-FILES.
           CLOSE CONTRACT-FILE
           CLOSE VEHICLE-FILE
           .

       DISPLAY-SCREEN.
           CALL "SYSTEM" USING "cls"
           CALL "SYSTEM" USING "clear"

           DISPLAY "                                                                "
           DISPLAY "                      RENT020 - RETURN VEHICLE                  "
           DISPLAY "                                                                "
           DISPLAY "  Contract ID : (12 digits)                                     "
           DISPLAY "  Return Date : (YYYYMMDD)                                      "
           DISPLAY "                                                                "
           DISPLAY "  CMD: SAVE / EXIT                                              "
           DISPLAY "                                                                "
           DISPLAY "  MSG: " WS-MSG
           DISPLAY "                                                                "
           .

       READ-INPUT.
           MOVE SPACES TO WS-MSG

           DISPLAY "CMD (SAVE/EXIT): " WITH NO ADVANCING
           ACCEPT WS-CMD
           MOVE FUNCTION UPPER-CASE(WS-CMD) TO WS-ACTION

           IF WS-ACTION = "EXIT"
              EXIT PARAGRAPH
           END-IF

           DISPLAY "Contract ID (12 digits): " WITH NO ADVANCING
           ACCEPT WS-CTR-ID

           DISPLAY "Return Date (YYYYMMDD): " WITH NO ADVANCING
           ACCEPT WS-RET-DT
           .

       DO-RETURN.
           PERFORM VALIDATE-INPUT
           IF WS-OK = 'Y' PERFORM READ-CONTRACT END-IF
           IF WS-OK = 'Y' PERFORM CALC-DAYS     END-IF
           IF WS-OK = 'Y' PERFORM BUILD-AUDIT  END-IF
           IF WS-OK = 'Y' PERFORM CLOSE-CONTRACT END-IF
           IF WS-OK = 'Y' PERFORM UPDATE-VEHICLE END-IF

           IF WS-OK = 'Y'
              MOVE "OK: Contract closed, vehicle available." TO WS-MSG
           END-IF
           .

       VALIDATE-INPUT.
           MOVE 'Y' TO WS-OK
           IF WS-CTR-ID = 0
                  MOVE "E501" TO WS-ERR-CODE
                  MOVE "Contract ID required" TO WS-ERR-TEXT
                  PERFORM SET-ERROR
           END-IF
           IF WS-OK = 'Y' AND WS-RET-DT = 0
                  MOVE "E503" TO WS-ERR-CODE
                  MOVE "Return date required" TO WS-ERR-TEXT
                  PERFORM SET-ERROR
           END-IF
           .

       READ-CONTRACT.
              MOVE WS-CTR-ID TO CTR-ID OF CONTRACT-HDR-REC
           READ CONTRACT-FILE
              INVALID KEY
                      MOVE "E501" TO WS-ERR-CODE
                      MOVE "Contract not found" TO WS-ERR-TEXT
                      PERFORM SET-ERROR
           END-READ

           IF WS-OK = 'Y'
                  IF CTR-STATUS OF CONTRACT-HDR-REC NOT = 'A'
                      AND CTR-STATUS OF CONTRACT-HDR-REC NOT = 'D'
                      MOVE "E502" TO WS-ERR-CODE
                      MOVE "Contract not active/overdue" TO WS-ERR-TEXT
                      PERFORM SET-ERROR
              END-IF
           END-IF
           .

       CALC-DAYS.
           MOVE RATE-DAILY-CENTS OF CONTRACT-HDR-REC TO WS-DAILY-CENTS

           COMPUTE WS-BASE-DAYS =
               (FUNCTION MIN(WS-RET-DT, DUE-DT OF CONTRACT-HDR-REC)
               - START-DT OF CONTRACT-HDR-REC) + 1
           IF WS-BASE-DAYS < 1
              MOVE 1 TO WS-BASE-DAYS
           END-IF

              IF WS-RET-DT > DUE-DT OF CONTRACT-HDR-REC
                  COMPUTE WS-LATE-DAYS = WS-RET-DT - DUE-DT OF CONTRACT-HDR-REC
           ELSE
              MOVE 0 TO WS-LATE-DAYS
           END-IF

           COMPUTE WS-TOTAL-CENTS =
               (WS-BASE-DAYS * WS-DAILY-CENTS) +
               (WS-LATE-DAYS * WS-DAILY-CENTS * 15 / 10)
           .

       BUILD-AUDIT.
           MOVE FUNCTION CURRENT-DATE TO WS-CD-DATA
           MOVE WS-CD-DATA(1:14) TO WS-NOW-TS
           .

       CLOSE-CONTRACT.
         MOVE WS-RET-DT     TO RETURN-DT OF CONTRACT-HDR-REC
         MOVE 'C'           TO CTR-STATUS OF CONTRACT-HDR-REC
         MOVE WS-TOTAL-CENTS TO TOTAL-ACT-CENTS OF CONTRACT-HDR-REC
         MOVE WS-NOW-TS     TO UPDATED-TS OF CONTRACT-HDR-REC
         MOVE WS-USER       TO UPDATED-BY OF CONTRACT-HDR-REC

           REWRITE CONTRACT-HDR-REC
              INVALID KEY
             MOVE "E901" TO WS-ERR-CODE
             MOVE "Contract update failed" TO WS-ERR-TEXT
             PERFORM SET-ERROR
           END-REWRITE
           .

       UPDATE-VEHICLE.
         MOVE VEH-ID OF CONTRACT-HDR-REC TO VEH-ID OF VEHICLE-REC
           READ VEHICLE-FILE
              INVALID KEY
             MOVE "E201" TO WS-ERR-CODE
             MOVE "Vehicle not found" TO WS-ERR-TEXT
             PERFORM SET-ERROR
           END-READ

           IF WS-OK = 'Y'
                  MOVE 'A'       TO VEH-STATUS OF VEHICLE-REC
                  MOVE WS-NOW-TS TO UPDATED-TS OF VEHICLE-REC
                  MOVE WS-USER   TO UPDATED-BY OF VEHICLE-REC
              REWRITE VEHICLE-REC
                 INVALID KEY
                          MOVE "E901" TO WS-ERR-CODE
                          MOVE "Vehicle update failed" TO WS-ERR-TEXT
                          PERFORM SET-ERROR
              END-REWRITE
           END-IF
           .

         SET-ERROR.
           MOVE 'N' TO WS-OK
              STRING WS-ERR-CODE DELIMITED BY SIZE
                  ": "
                        WS-ERR-TEXT
                  INTO WS-MSG
           END-STRING
           .
