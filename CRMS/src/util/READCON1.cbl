       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. READCON1.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CONTRACT-FILE ASSIGN TO "data/CONTRACT.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS CTR-ID
               FILE STATUS  IS WS-FS-CON.

       DATA DIVISION.
       FILE SECTION.
       FD  CONTRACT-FILE.
       01  CONTRACT-HDR-REC.
           COPY CONTRACT_HDR.

       WORKING-STORAGE SECTION.
       01  WS-FS-CON          PIC XX.
       01  WS-EOF             PIC X VALUE 'N'.
       01  WS-LAST-CTR-ID     PIC 9(12) VALUE 0.
       01  WS-COUNT           PIC 9(9) VALUE 0.

       PROCEDURE DIVISION.
       MAIN.
           OPEN INPUT CONTRACT-FILE
           IF WS-FS-CON NOT = "00"
              DISPLAY "ERROR: Cannot open CONTRACT.IDX FS=" WS-FS-CON
              GOBACK
           END-IF

           MOVE 0 TO CTR-ID
           START CONTRACT-FILE KEY >= CTR-ID
              INVALID KEY
                 MOVE 'Y' TO WS-EOF
           END-START

           PERFORM UNTIL WS-EOF = 'Y'
              READ CONTRACT-FILE NEXT RECORD
                 AT END
                    MOVE 'Y' TO WS-EOF
                 NOT AT END
                    MOVE CTR-ID TO WS-LAST-CTR-ID
                    ADD 1 TO WS-COUNT
              END-READ
           END-PERFORM

           DISPLAY "LAST CTR-ID: " WS-LAST-CTR-ID
           DISPLAY "COUNT: " WS-COUNT

           CLOSE CONTRACT-FILE
           GOBACK.
