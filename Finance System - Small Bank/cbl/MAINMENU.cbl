      *---------------------------------------------------------
      * MAINMENU - Main Menu / System Entry Point
      * Small Bank Finance System
      *
      * This is the interactive entry point to the system.
      * In a real mainframe environment, this would use
      * CICS or TSO/ISPF screens. Here we simulate it
      * with ACCEPT/DISPLAY for learning purposes.
      *
      * Demonstrates:
      * - Program structure and flow control
      * - EVALUATE (like switch/case)
      * - ACCEPT/DISPLAY for user interaction
      * - CALL to invoke other modules
      *---------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    MAINMENU.
       AUTHOR.        STUDENT.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-USER-CHOICE      PIC 9 VALUE ZEROS.
       01  WS-CONTINUE         PIC X VALUE 'Y'.
           88  USER-WANTS-EXIT VALUE 'N' 'n'.

       01  WS-CURRENT-DATE     PIC 9(8).
       01  WS-DISPLAY-DATE     PIC X(10).
       01  WS-DISPLAY-TIME     PIC X(8).
       01  WS-TIME-BUFFER      PIC X(8).

      * System banner
       01  WS-LINE-EQUALS      PIC X(50) VALUE ALL '='.
       01  WS-LINE-DASH        PIC X(50) VALUE ALL '-'.

      *---------------------------------------------------------
       PROCEDURE DIVISION.
      *---------------------------------------------------------
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-MENU-LOOP
               UNTIL USER-WANTS-EXIT
           PERFORM 9000-SHUTDOWN
           GOBACK
           .

       1000-INIT.
           ACCEPT WS-CURRENT-DATE FROM DATE YYYYMMDD
           ACCEPT WS-TIME-BUFFER FROM TIME

      *    Format date: YYYY-MM-DD
           STRING WS-CURRENT-DATE(1:4)
                  '-'
                  WS-CURRENT-DATE(5:2)
                  '-'
                  WS-CURRENT-DATE(7:2)
                  DELIMITED BY SIZE
                  INTO WS-DISPLAY-DATE
           END-STRING

      *    Format time: HH:MM:SS
           STRING WS-TIME-BUFFER(1:2)
                  ':'
                  WS-TIME-BUFFER(3:2)
                  ':'
                  WS-TIME-BUFFER(5:2)
                  DELIMITED BY SIZE
                  INTO WS-DISPLAY-TIME
           END-STRING

           DISPLAY SPACES
           DISPLAY WS-LINE-EQUALS
           DISPLAY '  COBOL COMMUNITY BANK - FINANCE SYSTEM'
           DISPLAY '  System Date: ' WS-DISPLAY-DATE
                   '  Time: ' WS-DISPLAY-TIME
           DISPLAY WS-LINE-EQUALS
           DISPLAY SPACES
           DISPLAY '  Welcome to the Small Bank Finance System'
           DISPLAY '  Built with COBOL - The Language of Business'
           DISPLAY SPACES
           .

       2000-MENU-LOOP.
           PERFORM 2100-DISPLAY-MENU
           ACCEPT WS-USER-CHOICE
           PERFORM 2200-PROCESS-CHOICE
           .

       2100-DISPLAY-MENU.
           DISPLAY WS-LINE-DASH
           DISPLAY '        MAIN MENU'
           DISPLAY WS-LINE-DASH
           DISPLAY '  1. Account Management  (ACCTMGR)'
           DISPLAY '  2. Transaction Process (TRANSACT)'
           DISPLAY '  3. Interest Calculator (INTCALC)'
           DISPLAY '  4. Loan Management    (LOANMGR)'
           DISPLAY '  5. Statement Generator (STMTGEN)'
           DISPLAY '  6. System Information'
           DISPLAY '  0. Exit System'
           DISPLAY WS-LINE-DASH
           DISPLAY '  Enter your choice (0-6): '
           .

       2200-PROCESS-CHOICE.
           EVALUATE WS-USER-CHOICE
               WHEN 1
                   DISPLAY '  >> Launching Account Manager...'
                   CALL 'ACCTMGR'
                   DISPLAY '  >> Account Manager complete.'
               WHEN 2
                   DISPLAY '  >> Launching Transaction Processor...'
                   CALL 'TRANSACT'
                   DISPLAY '  >> Transaction Processing complete.'
               WHEN 3
                   DISPLAY '  >> Launching Interest Calculator...'
                   CALL 'INTCALC'
                   DISPLAY '  >> Interest Calculation complete.'
               WHEN 4
                   DISPLAY '  >> Launching Loan Manager...'
                   CALL 'LOANMGR'
                   DISPLAY '  >> Loan Manager complete.'
               WHEN 5
                   DISPLAY '  >> Launching Statement Generator...'
                   CALL 'STMTGEN'
                   DISPLAY '  >> Statement Generation complete.'
               WHEN 6
                   PERFORM 2300-SYSTEM-INFO
               WHEN 0
                   MOVE 'N' TO WS-CONTINUE
               WHEN OTHER
                   DISPLAY '  !! Invalid choice. Try again.'
           END-EVALUATE
           .

       2300-SYSTEM-INFO.
           DISPLAY SPACES
           DISPLAY WS-LINE-EQUALS
           DISPLAY '  SYSTEM INFORMATION'
           DISPLAY WS-LINE-EQUALS
           DISPLAY '  System:    Small Bank Finance System'
           DISPLAY '  Version:   1.0.0'
           DISPLAY '  Language:  COBOL'
           DISPLAY '  Date:      ' WS-DISPLAY-DATE
           DISPLAY '  Modules:   ACCTMGR  - Account Management'
           DISPLAY '             TRANSACT - Transaction Process'
           DISPLAY '             INTCALC  - Interest Calculator'
           DISPLAY '             LOANMGR  - Loan Management'
           DISPLAY '             STMTGEN  - Statement Generator'
           DISPLAY WS-LINE-DASH
           DISPLAY '  Architecture: Modular Batch Processing'
           DISPLAY '  Upgrade Path: -> VSAM -> DB2 -> CICS'
           DISPLAY WS-LINE-EQUALS
           DISPLAY SPACES
           .

       9000-SHUTDOWN.
           DISPLAY SPACES
           DISPLAY WS-LINE-EQUALS
           DISPLAY '  COBOL COMMUNITY BANK - SESSION ENDED'
           DISPLAY '  Thank you for using the Finance System'
           DISPLAY WS-LINE-EQUALS
           DISPLAY SPACES
           .
