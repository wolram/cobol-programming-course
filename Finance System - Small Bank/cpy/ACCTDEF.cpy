      *---------------------------------------------------------
      * ACCTDEF - Account Record Definition
      * Shared copybook for the Small Bank Finance System
      *---------------------------------------------------------
      * Account master record layout - 120 bytes
       01  ACCT-MASTER-REC.
           05  ACCT-NUM            PIC X(10).
           05  ACCT-TYPE           PIC X(1).
      *        C = Checking, S = Savings, L = Loan
           05  ACCT-STATUS         PIC X(1).
      *        A = Active, I = Inactive, F = Frozen
           05  ACCT-OPEN-DATE      PIC 9(8).
      *        Format: YYYYMMDD
           05  ACCT-HOLDER.
               10  ACCT-LAST-NAME  PIC X(20).
               10  ACCT-FIRST-NAME PIC X(15).
           05  ACCT-BALANCE        PIC S9(9)V99.
           05  ACCT-AVAIL-BAL      PIC S9(9)V99.
           05  ACCT-INT-RATE       PIC 9V9(4).
      *        Interest rate as decimal (e.g., 2.5000)
           05  ACCT-LAST-TRANS-DT  PIC 9(8).
           05  ACCT-FILLER         PIC X(21).
