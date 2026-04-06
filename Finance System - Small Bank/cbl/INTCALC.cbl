      *---------------------------------------------------------
      * INTCALC - Interest Calculator Module
      * Small Bank Finance System
      *
      * This module handles:
      * - Daily interest calculation for savings accounts
      * - Monthly interest compounding
      * - Interest rate tier processing
      * - Interest accrual reporting
      *
      * Demonstrates COBOL arithmetic, COMPUTE, and
      * ROUNDED clause for financial precision.
      *---------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    INTCALC.
       AUTHOR.        STUDENT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ACCT-FILE  ASSIGN TO ACCTFILE
                  FILE STATUS IS WS-ACCT-FS.
           SELECT RPT-FILE   ASSIGN TO RPTFILE.

       DATA DIVISION.
       FILE SECTION.

       FD  ACCT-FILE RECORDING MODE F.
       COPY ACCTDEF.

       FD  RPT-FILE RECORDING MODE F.
       01  RPT-REC             PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-ACCT-FS          PIC XX.
       01  WS-EOF-FLAG         PIC X VALUE 'N'.
           88  END-OF-FILE     VALUE 'Y'.

      * Interest calculation fields
       01  WS-DAILY-RATE       PIC 9V9(8).
       01  WS-MONTHLY-RATE     PIC 9V9(8).
       01  WS-INTEREST-AMT     PIC S9(9)V99.
       01  WS-NEW-BALANCE      PIC S9(9)V99.
       01  WS-DAYS-IN-YEAR     PIC 9(3) VALUE 365.
       01  WS-MONTHS-IN-YEAR   PIC 9(2) VALUE 12.

      * Interest rate tiers
      * Savings accounts earn more interest at higher balances
       01  WS-TIER-1-LIMIT     PIC S9(9)V99 VALUE 1000.00.
       01  WS-TIER-1-RATE      PIC 9V9(4) VALUE 0.5000.
       01  WS-TIER-2-LIMIT     PIC S9(9)V99 VALUE 10000.00.
       01  WS-TIER-2-RATE      PIC 9V9(4) VALUE 1.5000.
       01  WS-TIER-3-RATE      PIC 9V9(4) VALUE 2.5000.

      * Totals
       01  WS-ACCT-COUNT       PIC 9(5) VALUE ZEROS.
       01  WS-TOTAL-INT        PIC S9(11)V99 VALUE ZEROS.
       01  WS-APPLIED-RATE     PIC 9V9(4).

      * Report lines
       01  WS-HEADER-1.
           05  FILLER          PIC X(40)
               VALUE '======= MONTHLY INTEREST REPORT ========'.
           05  FILLER          PIC X(40)
               VALUE '========================================'.

       01  WS-HEADER-2.
           05  FILLER          PIC X(10) VALUE 'ACCOUNT   '.
           05  FILLER          PIC X(5)  VALUE 'TYPE '.
           05  FILLER          PIC X(15) VALUE '        BALANCE'.
           05  FILLER          PIC X(7)  VALUE '  RATE '.
           05  FILLER          PIC X(15) VALUE '       INTEREST'.
           05  FILLER          PIC X(15) VALUE '    NEW BALANCE'.
           05  FILLER          PIC X(13) VALUE SPACES.

       01  WS-DETAIL-LINE.
           05  WS-DET-ACCT     PIC X(10).
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-DET-TYPE     PIC X(3).
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-DET-BAL      PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-DET-RATE     PIC 9.9999.
           05  FILLER          PIC X(1)  VALUE '%'.
           05  WS-DET-INT      PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-DET-NEWBAL   PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(13) VALUE SPACES.

       01  WS-SKIP-LINE.
           05  FILLER          PIC X(10) VALUE SPACES.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  FILLER          PIC X(40)
               VALUE '  ** Skipped - not a savings account **'.
           05  FILLER          PIC X(29) VALUE SPACES.

       01  WS-TOTAL-LINE.
           05  FILLER          PIC X(30)
               VALUE 'TOTAL INTEREST ACCRUED:       '.
           05  WS-TOT-INT      PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(15) VALUE SPACES.
           05  FILLER          PIC X(20)
               VALUE '  ACCOUNTS CALC:    '.

       01  WS-TOTAL-LINE-2.
           05  FILLER          PIC X(30) VALUE SPACES.
           05  FILLER          PIC X(20) VALUE SPACES.
           05  FILLER          PIC X(25)
               VALUE '  ACCOUNTS PROCESSED:    '.
           05  WS-TOT-CT       PIC Z(4)9.

       01  WS-SEPARATOR        PIC X(80) VALUE ALL '-'.

      *---------------------------------------------------------
       PROCEDURE DIVISION.
      *---------------------------------------------------------
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-PROCESS-ACCOUNTS
               UNTIL END-OF-FILE
           PERFORM 3000-WRITE-TOTALS
           PERFORM 9000-CLEANUP
           GOBACK
           .

       1000-INIT.
           OPEN INPUT  ACCT-FILE
           OPEN OUTPUT RPT-FILE
           WRITE RPT-REC FROM WS-HEADER-1
           WRITE RPT-REC FROM WS-HEADER-2
           WRITE RPT-REC FROM WS-SEPARATOR
           PERFORM 2100-READ-ACCOUNT
           .

       2000-PROCESS-ACCOUNTS.
           ADD 1 TO WS-ACCT-COUNT
           MOVE ACCT-NUM TO WS-DET-ACCT

      *    Only calculate interest for Savings accounts
           IF ACCT-TYPE = 'S' AND ACCT-STATUS = 'A'
               PERFORM 2200-CALC-INTEREST
               PERFORM 2300-WRITE-DETAIL
           END-IF

           PERFORM 2100-READ-ACCOUNT
           .

       2100-READ-ACCOUNT.
           READ ACCT-FILE
               AT END SET END-OF-FILE TO TRUE
           END-READ
           .

       2200-CALC-INTEREST.
      *    Determine interest rate based on balance tier
           EVALUATE TRUE
               WHEN ACCT-BALANCE < WS-TIER-1-LIMIT
                   MOVE WS-TIER-1-RATE TO WS-APPLIED-RATE
               WHEN ACCT-BALANCE < WS-TIER-2-LIMIT
                   MOVE WS-TIER-2-RATE TO WS-APPLIED-RATE
               WHEN OTHER
                   MOVE WS-TIER-3-RATE TO WS-APPLIED-RATE
           END-EVALUATE

      *    Calculate monthly interest
      *    Monthly rate = Annual rate / 12
           COMPUTE WS-MONTHLY-RATE =
               WS-APPLIED-RATE / WS-MONTHS-IN-YEAR

      *    Interest = Balance * Monthly Rate / 100
      *    ROUNDED ensures proper financial rounding
           COMPUTE WS-INTEREST-AMT ROUNDED =
               ACCT-BALANCE * WS-MONTHLY-RATE / 100

           COMPUTE WS-NEW-BALANCE =
               ACCT-BALANCE + WS-INTEREST-AMT

           ADD WS-INTEREST-AMT TO WS-TOTAL-INT
           .

       2300-WRITE-DETAIL.
           MOVE 'SAV'           TO WS-DET-TYPE
           MOVE ACCT-BALANCE    TO WS-DET-BAL
           MOVE WS-APPLIED-RATE TO WS-DET-RATE
           MOVE WS-INTEREST-AMT TO WS-DET-INT
           MOVE WS-NEW-BALANCE  TO WS-DET-NEWBAL
           WRITE RPT-REC FROM WS-DETAIL-LINE
           .

       3000-WRITE-TOTALS.
           WRITE RPT-REC FROM WS-SEPARATOR
           MOVE WS-TOTAL-INT    TO WS-TOT-INT
           WRITE RPT-REC FROM WS-TOTAL-LINE
           MOVE WS-ACCT-COUNT   TO WS-TOT-CT
           WRITE RPT-REC FROM WS-TOTAL-LINE-2
           .

       9000-CLEANUP.
           CLOSE ACCT-FILE
           CLOSE RPT-FILE
           .
