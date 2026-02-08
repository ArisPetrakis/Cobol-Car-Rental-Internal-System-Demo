       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRMS000.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-MENU-OPTION          PIC 99 VALUE 99.
       01  WS-MSG                  PIC X(62) VALUE SPACES.

       PROCEDURE DIVISION.
       MAIN.
           PERFORM UNTIL WS-MENU-OPTION = 0
              PERFORM DISPLAY-MENU
              PERFORM READ-MENU-OPTION
              PERFORM DISPATCH
           END-PERFORM
           GOBACK.

       DISPLAY-MENU.
           MOVE SPACES TO WS-MSG
           CALL "SYSTEM" USING "cls"
           DISPLAY "+---------------------------------------"
               & "-------+"
           DISPLAY "|        CRMS MAIN MENU                 "
               & "       |"
           DISPLAY "+---------------------------------------"
               & "-------+"
           DISPLAY "|  1. CUSTOMER MAINTENANCE              "
               & "       |"
           DISPLAY "|  2. VEHICLE MAINTENANCE               "
               & "       |"
           DISPLAY "|  3. RENTAL - CREATE/ACTIVATE (RENT010)"
               & "       |"
           DISPLAY "|  4. RENTAL - CANCEL          (RENT011)"
               & "       |"
           DISPLAY "|  5. RENTAL - RETURN VEHICLE  (RENT020)"
               & "       |"
           DISPLAY "|  6. INQUIRY - OVERDUE LIST   (INQ030) "
               & "       |"
           DISPLAY "|  7. REPORTS                           "
               & "       |"
           DISPLAY "|                                       "
               & "       |"
           DISPLAY "|  0. EXIT                              "
               & "       |"
           DISPLAY "+---------------------------------------"
               & "-------+"
           DISPLAY "| Select option (0-7):                  "
               & "       |"
           DISPLAY "+---------------------------------------"
               & "-------+"
           DISPLAY "| MSG: " WS-MSG "            |"
           DISPLAY "+---------------------------------------"
               & "-------+".

       READ-MENU-OPTION.
           ACCEPT WS-MENU-OPTION.

       DISPATCH.
           EVALUATE WS-MENU-OPTION
                         WHEN 1
                             CALL "CUST000"
             WHEN 3
               CALL "RENT010"
             WHEN 4
               CALL "RENT011"
             WHEN 5
               CALL "RENT020"
             WHEN 6
               CALL "INQ030"
             WHEN 0
               CONTINUE
             WHEN OTHER
                             MOVE "Invalid option. Choose 0-7." TO WS-MSG
               MOVE 99 TO WS-MENU-OPTION
           END-EVALUATE.
