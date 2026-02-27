      *---------------------------------------------------------
      * TRANSACT - Transaction Processing Module
      * Small Bank Finance System
      *
      * This module handles:
      * - Processing deposits
      * - Processing withdrawals
      * - Validating sufficient funds
      * - Writing transaction log
      *
      * Reads transactions, matches against account master,
      * updates balances, and writes an audit trail.
      *---------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    TRANSACT.
       AUTHOR.        STUDENT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ACCT-FILE  ASSIGN TO ACCTFILE
                  FILE STATUS IS WS-ACCT-FS.
           SELECT TRANS-FILE ASSIGN TO TRANSFILE
                  FILE STATUS IS WS-TRANS-FS.
           SELECT RPT-FILE   ASSIGN TO RPTFILE.

       DATA DIVISION.
       FILE SECTION.

       FD  ACCT-FILE RECORDING MODE F.
       COPY ACCTDEF.

       FD  TRANS-FILE RECORDING MODE F.
       COPY TRANSDEF.

       FD  RPT-FILE RECORDING MODE F.
       01  RPT-REC             PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-ACCT-FS          PIC XX.
       01  WS-TRANS-FS         PIC XX.

       01  WS-EOF-TRANS        PIC X VALUE 'N'.
           88  END-OF-TRANS    VALUE 'Y'.
       01  WS-EOF-ACCT         PIC X VALUE 'N'.
           88  END-OF-ACCT     VALUE 'Y'.

      * Counters and totals
       01  WS-TRANS-COUNT      PIC 9(5) VALUE ZEROS.
       01  WS-DEPOSIT-COUNT    PIC 9(5) VALUE ZEROS.
       01  WS-WITHDRAW-COUNT   PIC 9(5) VALUE ZEROS.
       01  WS-REJECT-COUNT     PIC 9(5) VALUE ZEROS.
       01  WS-TOTAL-DEPOSITS   PIC S9(11)V99 VALUE ZEROS.
       01  WS-TOTAL-WITHDRAWS  PIC S9(11)V99 VALUE ZEROS.

      * Working fields
       01  WS-NEW-BALANCE      PIC S9(9)V99.
       01  WS-RESULT-MSG       PIC X(30).

      * Report lines
       01  WS-HEADER-1.
           05  FILLER          PIC X(40)
               VALUE '======= TRANSACTION PROCESSING LOG ====='.
           05  FILLER          PIC X(40)
               VALUE '========================================'.

       01  WS-HEADER-2.
           05  FILLER          PIC X(10) VALUE 'ACCOUNT   '.
           05  FILLER          PIC X(5)  VALUE 'TYPE '.
           05  FILLER          PIC X(15) VALUE '         AMOUNT'.
           05  FILLER          PIC X(20) VALUE '  DESCRIPTION       '.
           05  FILLER          PIC X(15) VALUE '  NEW BALANCE  '.
           05  FILLER          PIC X(8)  VALUE '  RESULT'.
           05  FILLER          PIC X(7)  VALUE SPACES.

       01  WS-DETAIL-LINE.
           05  WS-DET-ACCT     PIC X(10).
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-DET-TYPE     PIC X(3).
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-DET-AMT      PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(2)  VALUE SPACES.
           05  WS-DET-DESC     PIC X(20).
           05  WS-DET-NEWBAL   PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(2)  VALUE SPACES.
           05  WS-DET-RESULT   PIC X(6).

       01  WS-SUMMARY.
           05  FILLER          PIC X(40)
               VALUE '======= TRANSACTION SUMMARY ============'.
           05  FILLER          PIC X(40)
               VALUE '========================================'.

       01  WS-SUM-LINE-1.
           05  FILLER          PIC X(25)
               VALUE '  TRANSACTIONS PROCESSED:'.
           05  WS-SUM-TOTAL    PIC Z(4)9.
           05  FILLER          PIC X(50) VALUE SPACES.

       01  WS-SUM-LINE-2.
           05  FILLER          PIC X(25)
               VALUE '  DEPOSITS:              '.
           05  WS-SUM-DEP-CT   PIC Z(4)9.
           05  FILLER          PIC X(10) VALUE '   TOTAL: '.
           05  WS-SUM-DEP-AMT  PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(25) VALUE SPACES.

       01  WS-SUM-LINE-3.
           05  FILLER          PIC X(25)
               VALUE '  WITHDRAWALS:           '.
           05  WS-SUM-WIT-CT   PIC Z(4)9.
           05  FILLER          PIC X(10) VALUE '   TOTAL: '.
           05  WS-SUM-WIT-AMT  PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(25) VALUE SPACES.

       01  WS-SUM-LINE-4.
           05  FILLER          PIC X(25)
               VALUE '  REJECTED:              '.
           05  WS-SUM-REJ-CT   PIC Z(4)9.
           05  FILLER          PIC X(50) VALUE SPACES.

       01  WS-SEPARATOR        PIC X(80) VALUE ALL '-'.

      *---------------------------------------------------------
       PROCEDURE DIVISION.
      *---------------------------------------------------------
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-PROCESS-TRANSACTIONS
               UNTIL END-OF-TRANS
           PERFORM 3000-WRITE-SUMMARY
           PERFORM 9000-CLEANUP
           GOBACK
           .

       1000-INIT.
           OPEN INPUT  ACCT-FILE
           OPEN INPUT  TRANS-FILE
           OPEN OUTPUT RPT-FILE
           WRITE RPT-REC FROM WS-HEADER-1
           WRITE RPT-REC FROM WS-HEADER-2
           WRITE RPT-REC FROM WS-SEPARATOR
           PERFORM 2100-READ-TRANSACTION
           .

       2000-PROCESS-TRANSACTIONS.
           ADD 1 TO WS-TRANS-COUNT

           EVALUATE TRANS-TYPE
               WHEN 'D'
                   PERFORM 2200-PROCESS-DEPOSIT
               WHEN 'W'
                   PERFORM 2300-PROCESS-WITHDRAWAL
               WHEN 'F'
                   PERFORM 2400-PROCESS-FEE
               WHEN OTHER
                   MOVE 'REJECT' TO WS-DET-RESULT
                   MOVE 'UNKNOWN TRANS TYPE'
                       TO WS-RESULT-MSG
                   ADD 1 TO WS-REJECT-COUNT
           END-EVALUATE

           PERFORM 2500-WRITE-DETAIL
           PERFORM 2100-READ-TRANSACTION
           .

       2100-READ-TRANSACTION.
           READ TRANS-FILE
               AT END SET END-OF-TRANS TO TRUE
           END-READ
           .

       2200-PROCESS-DEPOSIT.
           COMPUTE WS-NEW-BALANCE =
               ACCT-BALANCE + TRANS-AMOUNT
           MOVE WS-NEW-BALANCE TO ACCT-BALANCE
           MOVE 'DEP'      TO WS-DET-TYPE
           MOVE 'OK'       TO WS-DET-RESULT
           ADD 1            TO WS-DEPOSIT-COUNT
           ADD TRANS-AMOUNT  TO WS-TOTAL-DEPOSITS
           .

       2300-PROCESS-WITHDRAWAL.
      *    Check for sufficient funds
           IF TRANS-AMOUNT > ACCT-BALANCE
               MOVE 'NSF'    TO WS-DET-RESULT
               MOVE ACCT-BALANCE TO WS-NEW-BALANCE
               ADD 1 TO WS-REJECT-COUNT
           ELSE
               COMPUTE WS-NEW-BALANCE =
                   ACCT-BALANCE - TRANS-AMOUNT
               MOVE WS-NEW-BALANCE TO ACCT-BALANCE
               MOVE 'OK'    TO WS-DET-RESULT
               ADD 1         TO WS-WITHDRAW-COUNT
               ADD TRANS-AMOUNT TO WS-TOTAL-WITHDRAWS
           END-IF
           MOVE 'WDR'       TO WS-DET-TYPE
           .

       2400-PROCESS-FEE.
           COMPUTE WS-NEW-BALANCE =
               ACCT-BALANCE - TRANS-AMOUNT
           MOVE WS-NEW-BALANCE TO ACCT-BALANCE
           MOVE 'FEE'      TO WS-DET-TYPE
           MOVE 'OK'       TO WS-DET-RESULT
           ADD 1            TO WS-WITHDRAW-COUNT
           ADD TRANS-AMOUNT  TO WS-TOTAL-WITHDRAWS
           .

       2500-WRITE-DETAIL.
           MOVE TRANS-ACCT-NUM  TO WS-DET-ACCT
           MOVE TRANS-AMOUNT    TO WS-DET-AMT
           MOVE TRANS-DESC      TO WS-DET-DESC
           MOVE WS-NEW-BALANCE  TO WS-DET-NEWBAL
           WRITE RPT-REC FROM WS-DETAIL-LINE
           .

       3000-WRITE-SUMMARY.
           WRITE RPT-REC FROM WS-SEPARATOR
           WRITE RPT-REC FROM WS-SUMMARY
           MOVE WS-TRANS-COUNT    TO WS-SUM-TOTAL
           WRITE RPT-REC FROM WS-SUM-LINE-1
           MOVE WS-DEPOSIT-COUNT  TO WS-SUM-DEP-CT
           MOVE WS-TOTAL-DEPOSITS TO WS-SUM-DEP-AMT
           WRITE RPT-REC FROM WS-SUM-LINE-2
           MOVE WS-WITHDRAW-COUNT TO WS-SUM-WIT-CT
           MOVE WS-TOTAL-WITHDRAWS TO WS-SUM-WIT-AMT
           WRITE RPT-REC FROM WS-SUM-LINE-3
           MOVE WS-REJECT-COUNT   TO WS-SUM-REJ-CT
           WRITE RPT-REC FROM WS-SUM-LINE-4
           .

       9000-CLEANUP.
           CLOSE ACCT-FILE
           CLOSE TRANS-FILE
           CLOSE RPT-FILE
           .
