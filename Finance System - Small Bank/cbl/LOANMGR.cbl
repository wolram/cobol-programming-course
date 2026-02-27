      *---------------------------------------------------------
      * LOANMGR - Loan Management Module
      * Small Bank Finance System
      *
      * This module handles:
      * - Loan amortization schedule generation
      * - Monthly payment calculation
      * - Loan balance tracking
      * - Payoff date projection
      *
      * Demonstrates advanced COBOL arithmetic with
      * compound interest and amortization formulas.
      *---------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    LOANMGR.
       AUTHOR.        STUDENT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-FILE  ASSIGN TO LOANFILE
                  FILE STATUS IS WS-LOAN-FS.
           SELECT RPT-FILE   ASSIGN TO RPTFILE.

       DATA DIVISION.
       FILE SECTION.

       FD  LOAN-FILE RECORDING MODE F.
       COPY LOANDEF.

       FD  RPT-FILE RECORDING MODE F.
       01  RPT-REC             PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-LOAN-FS          PIC XX.
       01  WS-EOF-FLAG         PIC X VALUE 'N'.
           88  END-OF-FILE     VALUE 'Y'.

      * Loan calculation fields
       01  WS-MONTHLY-RATE     PIC 9V9(8).
       01  WS-CALC-PMT         PIC S9(7)V99.
       01  WS-REMAINING-BAL    PIC S9(9)V99.
       01  WS-INTEREST-PART    PIC S9(7)V99.
       01  WS-PRINCIPAL-PART   PIC S9(7)V99.
       01  WS-TOTAL-INTEREST   PIC S9(9)V99 VALUE ZEROS.
       01  WS-TOTAL-PAID       PIC S9(9)V99 VALUE ZEROS.
       01  WS-PAYMENT-NUM      PIC 9(3).
       01  WS-REMAINING-PMTS   PIC 9(3).

      * Power calculation working fields
       01  WS-POWER-BASE       PIC 9V9(8).
       01  WS-POWER-RESULT     PIC 9(4)V9(8).
       01  WS-NUMERATOR        PIC 9(4)V9(8).
       01  WS-DENOMINATOR      PIC 9(4)V9(8).

      * Amortization display control
       01  WS-MAX-DISPLAY      PIC 9(2) VALUE 12.
       01  WS-DISPLAY-COUNT    PIC 9(2) VALUE ZEROS.

      * Report lines
       01  WS-HEADER-1.
           05  FILLER          PIC X(40)
               VALUE '======= LOAN AMORTIZATION SCHEDULE ====='.
           05  FILLER          PIC X(40)
               VALUE '========================================'.

       01  WS-LOAN-INFO-1.
           05  FILLER          PIC X(15) VALUE '  Loan Account:'.
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-INF-ACCT     PIC X(10).
           05  FILLER          PIC X(5) VALUE SPACES.
           05  FILLER          PIC X(12) VALUE '  Loan Type:'.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-INF-TYPE     PIC X(10).
           05  FILLER          PIC X(26) VALUE SPACES.

       01  WS-LOAN-INFO-2.
           05  FILLER          PIC X(15)
               VALUE '  Original Amt:'.
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-INF-ORIG     PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(5) VALUE SPACES.
           05  FILLER          PIC X(12) VALUE '  Int. Rate:'.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-INF-RATE     PIC 99.9999.
           05  FILLER          PIC X(1) VALUE '%'.
           05  FILLER          PIC X(18) VALUE SPACES.

       01  WS-LOAN-INFO-3.
           05  FILLER          PIC X(15)
               VALUE '  Current Bal: '.
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-INF-CURBAL   PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(5) VALUE SPACES.
           05  FILLER          PIC X(12)
               VALUE '  Term (mo):'.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-INF-TERM     PIC ZZ9.
           05  FILLER          PIC X(23) VALUE SPACES.

       01  WS-LOAN-INFO-4.
           05  FILLER          PIC X(15)
               VALUE '  Monthly Pmt: '.
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-INF-PMT      PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(5) VALUE SPACES.
           05  FILLER          PIC X(12)
               VALUE '  Pmts Made:'.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-INF-MADE     PIC ZZ9.
           05  FILLER          PIC X(23) VALUE SPACES.

       01  WS-AMORT-HEADER.
           05  FILLER          PIC X(5) VALUE '  Pmt'.
           05  FILLER          PIC X(15) VALUE '        Payment'.
           05  FILLER          PIC X(15) VALUE '      Principal'.
           05  FILLER          PIC X(15) VALUE '       Interest'.
           05  FILLER          PIC X(15) VALUE '        Balance'.
           05  FILLER          PIC X(15) VALUE SPACES.

       01  WS-AMORT-LINE.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-AMT-NUM      PIC ZZ9.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-AMT-PMT      PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-AMT-PRINC    PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-AMT-INT      PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-AMT-BAL      PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(15) VALUE SPACES.

       01  WS-SEPARATOR        PIC X(80) VALUE ALL '-'.
       01  WS-BLANK-LINE       PIC X(80) VALUE SPACES.

      *---------------------------------------------------------
       PROCEDURE DIVISION.
      *---------------------------------------------------------
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-PROCESS-LOANS
               UNTIL END-OF-FILE
           PERFORM 9000-CLEANUP
           GOBACK
           .

       1000-INIT.
           OPEN INPUT  LOAN-FILE
           OPEN OUTPUT RPT-FILE
           WRITE RPT-REC FROM WS-HEADER-1
           PERFORM 2100-READ-LOAN
           .

       2000-PROCESS-LOANS.
           IF LOAN-STATUS = 'A'
               PERFORM 2200-CALC-PAYMENT
               PERFORM 2300-WRITE-LOAN-INFO
               PERFORM 2400-GENERATE-AMORTIZATION
           END-IF
           PERFORM 2100-READ-LOAN
           .

       2100-READ-LOAN.
           READ LOAN-FILE
               AT END SET END-OF-FILE TO TRUE
           END-READ
           .

       2200-CALC-PAYMENT.
      *    Monthly payment = P * [r(1+r)^n] / [(1+r)^n - 1]
      *    Where: P = principal, r = monthly rate, n = term

      *    Calculate monthly rate
           COMPUTE WS-MONTHLY-RATE =
               LOAN-INT-RATE / 12 / 100

      *    Calculate (1 + r) ^ n
           COMPUTE WS-POWER-BASE = 1 + WS-MONTHLY-RATE
           MOVE 1 TO WS-POWER-RESULT
           PERFORM VARYING WS-PAYMENT-NUM FROM 1 BY 1
               UNTIL WS-PAYMENT-NUM > LOAN-TERM-MONTHS
               COMPUTE WS-POWER-RESULT =
                   WS-POWER-RESULT * WS-POWER-BASE
           END-PERFORM

      *    Numerator: P * r * (1+r)^n
           COMPUTE WS-NUMERATOR =
               LOAN-ORIG-AMT * WS-MONTHLY-RATE
                   * WS-POWER-RESULT

      *    Denominator: (1+r)^n - 1
           COMPUTE WS-DENOMINATOR =
               WS-POWER-RESULT - 1

      *    Monthly payment
           IF WS-DENOMINATOR > 0
               COMPUTE WS-CALC-PMT ROUNDED =
                   WS-NUMERATOR / WS-DENOMINATOR
           ELSE
               COMPUTE WS-CALC-PMT ROUNDED =
                   LOAN-ORIG-AMT / LOAN-TERM-MONTHS
           END-IF

           MOVE WS-CALC-PMT TO LOAN-MONTHLY-PMT
           .

       2300-WRITE-LOAN-INFO.
           WRITE RPT-REC FROM WS-SEPARATOR
           MOVE LOAN-ACCT-NUM  TO WS-INF-ACCT
           MOVE LOAN-ORIG-AMT  TO WS-INF-ORIG
           MOVE LOAN-CURR-BAL  TO WS-INF-CURBAL
           MOVE LOAN-INT-RATE  TO WS-INF-RATE
           MOVE LOAN-TERM-MONTHS TO WS-INF-TERM
           MOVE LOAN-MONTHLY-PMT TO WS-INF-PMT
           MOVE LOAN-PAYMENTS-MADE TO WS-INF-MADE

           EVALUATE LOAN-TYPE
               WHEN 'P' MOVE 'PERSONAL  ' TO WS-INF-TYPE
               WHEN 'M' MOVE 'MORTGAGE  ' TO WS-INF-TYPE
               WHEN 'A' MOVE 'AUTO      ' TO WS-INF-TYPE
               WHEN OTHER MOVE 'UNKNOWN   ' TO WS-INF-TYPE
           END-EVALUATE

           WRITE RPT-REC FROM WS-LOAN-INFO-1
           WRITE RPT-REC FROM WS-LOAN-INFO-2
           WRITE RPT-REC FROM WS-LOAN-INFO-3
           WRITE RPT-REC FROM WS-LOAN-INFO-4
           WRITE RPT-REC FROM WS-BLANK-LINE
           WRITE RPT-REC FROM WS-AMORT-HEADER
           WRITE RPT-REC FROM WS-SEPARATOR
           .

       2400-GENERATE-AMORTIZATION.
           MOVE LOAN-CURR-BAL TO WS-REMAINING-BAL
           COMPUTE WS-REMAINING-PMTS =
               LOAN-TERM-MONTHS - LOAN-PAYMENTS-MADE
           MOVE ZEROS TO WS-TOTAL-INTEREST
           MOVE ZEROS TO WS-TOTAL-PAID
           MOVE ZEROS TO WS-DISPLAY-COUNT

           PERFORM VARYING WS-PAYMENT-NUM FROM 1 BY 1
               UNTIL WS-PAYMENT-NUM > WS-REMAINING-PMTS
               OR WS-REMAINING-BAL <= 0

      *        Calculate interest portion
               COMPUTE WS-INTEREST-PART ROUNDED =
                   WS-REMAINING-BAL * WS-MONTHLY-RATE

      *        Calculate principal portion
               COMPUTE WS-PRINCIPAL-PART =
                   WS-CALC-PMT - WS-INTEREST-PART

      *        Handle final payment
               IF WS-PRINCIPAL-PART > WS-REMAINING-BAL
                   MOVE WS-REMAINING-BAL TO WS-PRINCIPAL-PART
                   COMPUTE WS-CALC-PMT =
                       WS-PRINCIPAL-PART + WS-INTEREST-PART
               END-IF

      *        Update remaining balance
               COMPUTE WS-REMAINING-BAL =
                   WS-REMAINING-BAL - WS-PRINCIPAL-PART

               ADD WS-INTEREST-PART TO WS-TOTAL-INTEREST
               ADD WS-CALC-PMT      TO WS-TOTAL-PAID

      *        Only display first 12 payments
               ADD 1 TO WS-DISPLAY-COUNT
               IF WS-DISPLAY-COUNT <= WS-MAX-DISPLAY
                   PERFORM 2410-WRITE-AMORT-LINE
               END-IF
           END-PERFORM

           WRITE RPT-REC FROM WS-SEPARATOR
           .

       2410-WRITE-AMORT-LINE.
           MOVE WS-PAYMENT-NUM    TO WS-AMT-NUM
           MOVE WS-CALC-PMT       TO WS-AMT-PMT
           MOVE WS-PRINCIPAL-PART TO WS-AMT-PRINC
           MOVE WS-INTEREST-PART  TO WS-AMT-INT
           MOVE WS-REMAINING-BAL  TO WS-AMT-BAL
           WRITE RPT-REC FROM WS-AMORT-LINE
           .

       9000-CLEANUP.
           CLOSE LOAN-FILE
           CLOSE RPT-FILE
           .
