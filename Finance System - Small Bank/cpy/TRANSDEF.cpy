      *---------------------------------------------------------
      * TRANSDEF - Transaction Record Definition
      * Shared copybook for the Small Bank Finance System
      *---------------------------------------------------------
      * Transaction record layout - 80 bytes
       01  TRANS-REC.
           05  TRANS-ACCT-NUM      PIC X(10).
           05  TRANS-TYPE          PIC X(1).
      *        D = Deposit, W = Withdrawal, T = Transfer
      *        I = Interest, F = Fee, P = Payment
           05  TRANS-DATE          PIC 9(8).
           05  TRANS-TIME          PIC 9(6).
           05  TRANS-AMOUNT        PIC S9(9)V99.
           05  TRANS-DESC          PIC X(30).
           05  TRANS-STATUS        PIC X(1).
      *        S = Success, F = Failed, P = Pending
           05  TRANS-FILLER        PIC X(13).
