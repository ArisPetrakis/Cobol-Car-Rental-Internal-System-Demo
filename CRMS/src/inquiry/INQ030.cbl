       >>SOURCE FORMAT FREE
       IDENTIFICATION DIVISION.
       PROGRAM-ID. INQ030.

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
       01  WS-FS-CON              PIC XX.
      01  WS-PASS                PIC X VALUE 'N'.

       01  WS-STATE.
           05  WS-ACTION          PIC X(4) VALUE SPACES.  *> LIST/NEXT/EXIT
           05  WS-MSG             PIC X(62) VALUE SPACES.
           05  WS-FILTER          PIC X(3) VALUE "ALL".   *> ALL / A / D
           05  WS-PAGE-NO         PIC 9(4) VALUE 0.
           05  WS-LAST-CTR-ID     PIC 9(12) VALUE 0.
           05  WS-EOF             PIC X VALUE 'N'.

       01  WS-COUNTS.
           05  WS-SHOWN           PIC 9(2) VALUE 0.

       01  WS-IN.
           05  WS-CMD             PIC X(4) VALUE SPACES.
           05  WS-FILT-IN         PIC X(3) VALUE SPACES.

       PROCEDURE DIVISION.

       MAIN.
           OPEN INPUT CONTRACT-FILE
           IF WS-FS-CON NOT = "00"
              DISPLAY "INQ030 FATAL: Cannot open CONTRACT.IDX FS=" WS-FS-CON
              GOBACK
           END-IF

           PERFORM UNTIL WS-ACTION = "EXIT"
              PERFORM DISPLAY-SCREEN
              PERFORM READ-COMMAND

              EVALUATE WS-ACTION
                WHEN "LIST"
                   PERFORM RESET-LIST
                   PERFORM SHOW-PAGE
                WHEN "NEXT"
                   PERFORM SHOW-PAGE
                WHEN "EXIT"
                   CONTINUE
                WHEN OTHER
                   MOVE "Use LIST / NEXT / EXIT" TO WS-MSG
              END-EVALUATE
           END-PERFORM

           CLOSE CONTRACT-FILE
           GOBACK
           .

       DISPLAY-SCREEN.
           CALL "SYSTEM" USING "cls"
           CALL "SYSTEM" USING "clear"

           DISPLAY "                                                                "
           DISPLAY "                  INQ030 - CONTRACT INQUIRY LIST                "
           DISPLAY "                                                                "
           DISPLAY "   Filter (ALL/A/D): " WS-FILTER "    Page: " WS-PAGE-NO "      " 
           DISPLAY "                                                                "
           DISPLAY "   CTR-ID        VEH-ID      CUST-ID     DUE-DT     ST  EST     "
           DISPLAY "   ------------  ----------  ----------  --------   --  ------ "
           DISPLAY "   (Use LIST to refresh, NEXT for more)                         "
           DISPLAY "                                                                "
           DISPLAY "   CMD: LIST / NEXT / EXIT    (optional Filter after LIST)     "
           DISPLAY "                                                                "
           DISPLAY "   MSG: " WS-MSG
           DISPLAY "                                                                "
           .

       READ-COMMAND.
           MOVE SPACES TO WS-MSG

           DISPLAY "\x1b[32mCMD (LIST/NEXT/EXIT): \x1b[0m" WITH NO ADVANCING
           ACCEPT WS-CMD
           MOVE FUNCTION UPPER-CASE(WS-CMD) TO WS-ACTION

           IF WS-ACTION = "LIST"
              DISPLAY "\x1b[32mFilter (ALL/A/D) [Enter=keep]: \x1b[0m" WITH NO ADVANCING
              ACCEPT WS-FILT-IN
              MOVE FUNCTION UPPER-CASE(WS-FILT-IN) TO WS-FILT-IN
              IF WS-FILT-IN = "A" OR WS-FILT-IN = "D" OR WS-FILT-IN = "ALL"
                 MOVE WS-FILT-IN TO WS-FILTER
              ELSE
                 IF WS-FILT-IN NOT = SPACES
                    MOVE "Invalid filter. Using previous value." TO WS-MSG
                 END-IF
              END-IF
           END-IF
           .

       RESET-LIST.
           MOVE 0 TO WS-LAST-CTR-ID
           MOVE 0 TO WS-PAGE-NO
           MOVE 'N' TO WS-EOF
           .

       SHOW-PAGE.
           IF WS-EOF = 'Y'
              MOVE "End of list." TO WS-MSG
              EXIT PARAGRAPH
           END-IF

           ADD 1 TO WS-PAGE-NO
           MOVE 0 TO WS-SHOWN

           *> Position browse after last key shown
           MOVE WS-LAST-CTR-ID TO CTR-ID
           START CONTRACT-FILE KEY > CTR-ID
              INVALID KEY
                 *> No more records
                 MOVE 'Y' TO WS-EOF
                 MOVE "End of list." TO WS-MSG
                 EXIT PARAGRAPH
           END-START

           PERFORM UNTIL WS-SHOWN = 10 OR WS-EOF = 'Y'
              READ CONTRACT-FILE NEXT RECORD
                 AT END
                    MOVE 'Y' TO WS-EOF
                 NOT AT END
                    PERFORM PASS-FILTER
                    IF WS-PASS = 'Y'
                       ADD 1 TO WS-SHOWN
                       PERFORM PRINT-LINE
                    END-IF
                    MOVE CTR-ID TO WS-LAST-CTR-ID
              END-READ
           END-PERFORM

           IF WS-SHOWN = 0 AND WS-EOF = 'Y'
              MOVE "No records found for filter." TO WS-MSG
           ELSE
              IF WS-SHOWN < 10 AND WS-EOF = 'Y'
                 MOVE "End of list." TO WS-MSG
              ELSE
                 MOVE "Page displayed. Use NEXT for more." TO WS-MSG
              END-IF
           END-IF
           .

       PASS-FILTER.
           MOVE 'N' TO WS-PASS

           IF WS-FILTER = "ALL"
              MOVE 'Y' TO WS-PASS
           ELSE
              IF WS-FILTER = "A" AND CTR-STATUS = "A"
                 MOVE 'Y' TO WS-PASS
              ELSE
                 IF WS-FILTER = "D" AND CTR-STATUS = "D"
                    MOVE 'Y' TO WS-PASS
                 END-IF
              END-IF
           END-IF
           .

       PRINT-LINE.
           *> Simple console output line. (Not inside the box; that's ok for now)
           DISPLAY CTR-ID "  "
                   VEH-ID "  "
                   CUST-ID "  "
                   DUE-DT "   "
                   CTR-STATUS "   "
                   TOTAL-EST-CENTS
           .
