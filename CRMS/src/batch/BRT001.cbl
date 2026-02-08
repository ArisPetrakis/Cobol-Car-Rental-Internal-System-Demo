       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BRT001.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CONTRACT-FILE ASSIGN TO "data/CONTRACT.IDX"
               ORGANIZATION IS INDEXED
               ACCESS MODE  IS DYNAMIC
               RECORD KEY   IS CTR-ID
               FILE STATUS  IS WS-FS-CON.

           SELECT CTL-FILE ASSIGN TO "data/BRT001.CTL"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS  IS WS-FS-CTL.

       DATA DIVISION.
       FILE SECTION.

       FD  CONTRACT-FILE.
       01  CONTRACT-HDR-REC.
           COPY CONTRACT_HDR.

       FD  CTL-FILE.
       01  CTL-REC                PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-FS-CON              PIC XX.
       01  WS-FS-CTL              PIC XX.

       01  WS-ASOF.
           05  WS-ASOFDT          PIC 9(8) VALUE 0.
           05  WS-ASOFDT-SRC      PIC X(12) VALUE "CURRENT-DATE".

       01  WS-CD.
           05  WS-CD-DATA         PIC X(21).

       01  WS-COUNTS.
           05  WS-READ-CNT        PIC 9(9) VALUE 0.
           05  WS-OD-CNT          PIC 9(9) VALUE 0.

       01  WS-EOF                 PIC X VALUE 'N'.

       01  WS-CTR-ID-START        PIC 9(12) VALUE 0.

       PROCEDURE DIVISION.
       MAIN.
           PERFORM SET-ASOFDT-DEFAULT
           PERFORM TRY-READ-CTL

           PERFORM OPEN-FILES
           IF WS-FS-CON NOT = "00"
              DISPLAY "BRT001 FATAL: Cannot open CONTRACT.IDX FS=" WS-FS-CON
              GOBACK
           END-IF

           PERFORM PRINT-REPORT-HEADER
           PERFORM SCAN-ALL-CONTRACTS
           PERFORM PRINT-REPORT-FOOTER

           PERFORM CLOSE-FILES
           GOBACK
           .

       SET-ASOFDT-DEFAULT.
           MOVE FUNCTION CURRENT-DATE TO WS-CD-DATA
           MOVE WS-CD-DATA(1:8) TO WS-ASOFDT
           MOVE "CURRENT-DATE" TO WS-ASOFDT-SRC
           .

       TRY-READ-CTL.
           OPEN INPUT CTL-FILE
           IF WS-FS-CTL = "00"
              READ CTL-FILE
                 AT END
                    CONTINUE
                 NOT AT END
                    PERFORM PARSE-CTL-LINE
              END-READ
              CLOSE CTL-FILE
           ELSE
              *> No control file is OK (we keep current date)
              CONTINUE
           END-IF
           .

       PARSE-CTL-LINE.
           *> Expect: ASOFDT=YYYYMMDD
           IF CTL-REC(1:6) = "ASOFDT"
              IF CTL-REC(7:1) = "="
                 MOVE CTL-REC(8:8) TO WS-ASOFDT
                 MOVE "CTL-FILE" TO WS-ASOFDT-SRC
              END-IF
           END-IF
           .

       OPEN-FILES.
           OPEN I-O CONTRACT-FILE
           .

       CLOSE-FILES.
           CLOSE CONTRACT-FILE
           .

       PRINT-REPORT-HEADER.
           DISPLAY "CRMS BRT001 - OVERDUE SCAN"
           DISPLAY "AS OF DATE: " WS-ASOFDT "  (SOURCE: " WS-ASOFDT-SRC ")"
           DISPLAY " "
           DISPLAY "CTR-ID        VEH-ID      CUST-ID     DUE-DT     OLD  NEW"
           DISPLAY "------------  ----------  ----------  --------   ---  ---"
           .

       PRINT-REPORT-FOOTER.
           DISPLAY " "
           DISPLAY "TOTAL RECORDS READ      : " WS-READ-CNT
           DISPLAY "TOTAL OVERDUE FLAGGED   : " WS-OD-CNT
           .

       SCAN-ALL-CONTRACTS.
           MOVE 'N' TO WS-EOF

           *> Start browse from the lowest key
           MOVE 0 TO WS-CTR-ID-START
           MOVE WS-CTR-ID-START TO CTR-ID

           START CONTRACT-FILE KEY >= CTR-ID
              INVALID KEY
                 *> Empty file or start failed
                 MOVE 'Y' TO WS-EOF
           END-START

           PERFORM UNTIL WS-EOF = 'Y'
              READ CONTRACT-FILE NEXT RECORD
                 AT END
                    MOVE 'Y' TO WS-EOF
                 NOT AT END
                    ADD 1 TO WS-READ-CNT
                    PERFORM PROCESS-CONTRACT
              END-READ
           END-PERFORM
           .

       PROCESS-CONTRACT.
           *> Only ACTIVE contracts can become OVERDUE in batch
           IF CTR-STATUS = 'A'
              IF DUE-DT < WS-ASOFDT
                 PERFORM FLAG-OVERDUE
              END-IF
           END-IF
           .

       FLAG-OVERDUE.
           MOVE FUNCTION CURRENT-DATE TO WS-CD-DATA
           MOVE WS-CD-DATA(1:14) TO UPDATED-TS
           MOVE "BRT001" TO UPDATED-BY

           MOVE 'D' TO CTR-STATUS

           REWRITE CONTRACT-HDR-REC
              INVALID KEY
                 DISPLAY "REWRITE FAILED CTR-ID=" CTR-ID " FS=" WS-FS-CON
                 EXIT PARAGRAPH
           END-REWRITE

           ADD 1 TO WS-OD-CNT
           DISPLAY CTR-ID "  " VEH-ID "  " CUST-ID "  " DUE-DT "    A    D"
           .
