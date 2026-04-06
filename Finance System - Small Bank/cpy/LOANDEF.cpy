      *---------------------------------------------------------
      * LOANDEF - Loan Record Definition
      * Shared copybook for the Small Bank Finance System
      *---------------------------------------------------------
      * Loan record layout - 100 bytes
       01  LOAN-REC.
           05  LOAN-ACCT-NUM       PIC X(10).
           05  LOAN-TYPE           PIC X(1).
      *        P = Personal, M = Mortgage, A = Auto
           05  LOAN-ORIG-AMT       PIC S9(9)V99.
           05  LOAN-CURR-BAL       PIC S9(9)V99.
           05  LOAN-INT-RATE       PIC 9(2)V9(4).
           05  LOAN-TERM-MONTHS    PIC 9(3).
           05  LOAN-START-DATE     PIC 9(8).
           05  LOAN-MONTHLY-PMT    PIC S9(7)V99.
           05  LOAN-PAYMENTS-MADE  PIC 9(3).
           05  LOAN-STATUS         PIC X(1).
      *        A = Active, P = Paid off, D = Default
           05  LOAN-FILLER         PIC X(21).
