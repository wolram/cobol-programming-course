      *---------------------------------------------------------
      * STMTGEN - Statement Generator Module
      * Small Bank Finance System
      *
      * This module handles:
      * - Generating monthly account statements
      * - Listing all transactions for a period
      * - Calculating period totals (debits/credits)
      * - Producing a formatted bank statement
      *
      * Demonstrates report generation, control breaks,
      * and formatted output - key skills for batch COBOL.
      *---------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    STMTGEN.
       AUTHOR.        STUDENT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ACCT-FILE  ASSIGN TO ACCTFILE
                  FILE STATUS IS WS-ACCT-FS.
           SELECT TRANS-FILE ASSIGN TO TRANSFILE
                  FILE STATUS IS WS-TRANS-FS.
           SELECT STMT-FILE  ASSIGN TO STMTFILE.

       DATA DIVISION.
       FILE SECTION.

       FD  ACCT-FILE RECORDING MODE F.
       COPY ACCTDEF.

       FD  TRANS-FILE RECORDING MODE F.
       COPY TRANSDEF.

       FD  STMT-FILE RECORDING MODE F.
       01  STMT-REC            PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-ACCT-FS          PIC XX.
       01  WS-TRANS-FS         PIC XX.
       01  WS-EOF-ACCT         PIC X VALUE 'N'.
           88  END-OF-ACCT     VALUE 'Y'.
       01  WS-EOF-TRANS        PIC X VALUE 'N'.
           88  END-OF-TRANS    VALUE 'Y'.

      * Statement period
       01  WS-STMT-DATE        PIC 9(8).
       01  WS-FORMATTED-DATE   PIC X(10).

      * Period totals
       01  WS-TOTAL-CREDITS    PIC S9(9)V99 VALUE ZEROS.
       01  WS-TOTAL-DEBITS     PIC S9(9)V99 VALUE ZEROS.
       01  WS-TRANS-COUNT      PIC 9(5) VALUE ZEROS.
       01  WS-OPEN-BALANCE     PIC S9(9)V99.
       01  WS-CLOSE-BALANCE    PIC S9(9)V99.

      * Statement layout
       01  WS-BANNER-TOP.
           05  FILLER          PIC X(80)
               VALUE ALL '='.

       01  WS-BANK-NAME.
           05  FILLER          PIC X(20) VALUE SPACES.
           05  FILLER          PIC X(40)
               VALUE '*** COBOL COMMUNITY BANK ***            '.
           05  FILLER          PIC X(20) VALUE SPACES.

       01  WS-BANK-ADDR.
           05  FILLER          PIC X(20) VALUE SPACES.
           05  FILLER          PIC X(40)
               VALUE '    123 Mainframe Street                '.
           05  FILLER          PIC X(20) VALUE SPACES.

       01  WS-BANK-CITY.
           05  FILLER          PIC X(20) VALUE SPACES.
           05  FILLER          PIC X(40)
               VALUE '    COBOL City, ZO 10110               '.
           05  FILLER          PIC X(20) VALUE SPACES.

       01  WS-STMT-TITLE.
           05  FILLER          PIC X(25) VALUE SPACES.
           05  FILLER          PIC X(30)
               VALUE 'MONTHLY ACCOUNT STATEMENT     '.
           05  FILLER          PIC X(25) VALUE SPACES.

       01  WS-ACCT-INFO-1.
           05  FILLER          PIC X(15)
               VALUE '  Account:     '.
           05  WS-SI-ACCT      PIC X(10).
           05  FILLER          PIC X(20) VALUE SPACES.
           05  FILLER          PIC X(15)
               VALUE '  Statement Dt:'.
           05  WS-SI-DATE      PIC X(10).
           05  FILLER          PIC X(10) VALUE SPACES.

       01  WS-ACCT-INFO-2.
           05  FILLER          PIC X(15)
               VALUE '  Name:        '.
           05  WS-SI-FNAME     PIC X(15).
           05  WS-SI-LNAME     PIC X(20).
           05  FILLER          PIC X(15)
               VALUE '  Acct Type:   '.
           05  WS-SI-TYPE      PIC X(8).
           05  FILLER          PIC X(7) VALUE SPACES.

       01  WS-OPEN-BAL-LINE.
           05  FILLER          PIC X(40)
               VALUE '  OPENING BALANCE:                      '.
           05  WS-SI-OPENBAL   PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(25) VALUE SPACES.

       01  WS-TRANS-HEADER.
           05  FILLER          PIC X(10) VALUE '  DATE    '.
           05  FILLER          PIC X(6)  VALUE '  TYPE'.
           05  FILLER          PIC X(30)
               VALUE '  DESCRIPTION                 '.
           05  FILLER          PIC X(15) VALUE '         AMOUNT'.
           05  FILLER          PIC X(15) VALUE '        BALANCE'.
           05  FILLER          PIC X(4) VALUE SPACES.

       01  WS-TRANS-LINE.
           05  FILLER          PIC X(2) VALUE SPACES.
           05  WS-TL-DATE      PIC X(8).
           05  FILLER          PIC X(2) VALUE SPACES.
           05  WS-TL-TYPE      PIC X(4).
           05  FILLER          PIC X(2) VALUE SPACES.
           05  WS-TL-DESC      PIC X(28).
           05  WS-TL-AMT       PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(1) VALUE SPACE.
           05  WS-TL-BAL       PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(4) VALUE SPACES.

       01  WS-CLOSE-BAL-LINE.
           05  FILLER          PIC X(40)
               VALUE '  CLOSING BALANCE:                      '.
           05  WS-SI-CLOSEBAL  PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(25) VALUE SPACES.

       01  WS-SUMMARY-1.
           05  FILLER          PIC X(25)
               VALUE '  Total Credits:         '.
           05  WS-SI-CREDITS   PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(40) VALUE SPACES.

       01  WS-SUMMARY-2.
           05  FILLER          PIC X(25)
               VALUE '  Total Debits:          '.
           05  WS-SI-DEBITS    PIC $$$,$$$,$$9.99.
           05  FILLER          PIC X(40) VALUE SPACES.

       01  WS-SUMMARY-3.
           05  FILLER          PIC X(25)
               VALUE '  Transactions:          '.
           05  WS-SI-TRCOUNT   PIC Z(4)9.
           05  FILLER          PIC X(40) VALUE SPACES.

       01  WS-FOOTER.
           05  FILLER          PIC X(80)
               VALUE '  Thank you for banking with us!        '.

       01  WS-SEPARATOR        PIC X(80) VALUE ALL '-'.
       01  WS-BLANK-LINE       PIC X(80) VALUE SPACES.

       01  WS-RUNNING-BAL      PIC S9(9)V99.

      *---------------------------------------------------------
       PROCEDURE DIVISION.
      *---------------------------------------------------------
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-PROCESS-STATEMENT
               UNTIL END-OF-ACCT
           PERFORM 9000-CLEANUP
           GOBACK
           .

       1000-INIT.
           OPEN INPUT  ACCT-FILE
           OPEN INPUT  TRANS-FILE
           OPEN OUTPUT STMT-FILE
           ACCEPT WS-STMT-DATE FROM DATE YYYYMMDD
           PERFORM 1100-FORMAT-DATE
           PERFORM 2100-READ-ACCOUNT
           .

       1100-FORMAT-DATE.
      *    Format YYYYMMDD to MM/DD/YYYY
           STRING WS-STMT-DATE(5:2)
                  '/'
                  WS-STMT-DATE(7:2)
                  '/'
                  WS-STMT-DATE(1:4)
                  DELIMITED BY SIZE
                  INTO WS-FORMATTED-DATE
           END-STRING
           .

       2000-PROCESS-STATEMENT.
      *    Generate statement for each active account
           IF ACCT-STATUS = 'A'
               PERFORM 2200-WRITE-HEADER
               PERFORM 2300-PROCESS-TRANSACTIONS
               PERFORM 2400-WRITE-SUMMARY
           END-IF
           PERFORM 2100-READ-ACCOUNT
           .

       2100-READ-ACCOUNT.
           READ ACCT-FILE
               AT END SET END-OF-ACCT TO TRUE
           END-READ
           .

       2200-WRITE-HEADER.
           WRITE STMT-REC FROM WS-BANNER-TOP
           WRITE STMT-REC FROM WS-BANK-NAME
           WRITE STMT-REC FROM WS-BANK-ADDR
           WRITE STMT-REC FROM WS-BANK-CITY
           WRITE STMT-REC FROM WS-BANNER-TOP
           WRITE STMT-REC FROM WS-BLANK-LINE
           WRITE STMT-REC FROM WS-STMT-TITLE
           WRITE STMT-REC FROM WS-BLANK-LINE

           MOVE ACCT-NUM        TO WS-SI-ACCT
           MOVE WS-FORMATTED-DATE TO WS-SI-DATE
           MOVE ACCT-FIRST-NAME TO WS-SI-FNAME
           MOVE ACCT-LAST-NAME  TO WS-SI-LNAME

           EVALUATE ACCT-TYPE
               WHEN 'C' MOVE 'CHECKING' TO WS-SI-TYPE
               WHEN 'S' MOVE 'SAVINGS ' TO WS-SI-TYPE
               WHEN OTHER MOVE 'OTHER   ' TO WS-SI-TYPE
           END-EVALUATE

           WRITE STMT-REC FROM WS-ACCT-INFO-1
           WRITE STMT-REC FROM WS-ACCT-INFO-2
           WRITE STMT-REC FROM WS-SEPARATOR

           MOVE ACCT-BALANCE TO WS-OPEN-BALANCE
           MOVE ACCT-BALANCE TO WS-RUNNING-BAL
           MOVE ACCT-BALANCE TO WS-SI-OPENBAL
           WRITE STMT-REC FROM WS-OPEN-BAL-LINE
           WRITE STMT-REC FROM WS-BLANK-LINE
           WRITE STMT-REC FROM WS-TRANS-HEADER
           WRITE STMT-REC FROM WS-SEPARATOR

           MOVE ZEROS TO WS-TOTAL-CREDITS
           MOVE ZEROS TO WS-TOTAL-DEBITS
           MOVE ZEROS TO WS-TRANS-COUNT
           .

       2300-PROCESS-TRANSACTIONS.
           MOVE 'N' TO WS-EOF-TRANS
           PERFORM 2310-READ-TRANS
           PERFORM UNTIL END-OF-TRANS
               IF TRANS-ACCT-NUM = ACCT-NUM
                   PERFORM 2320-FORMAT-TRANS-LINE
                   WRITE STMT-REC FROM WS-TRANS-LINE
                   ADD 1 TO WS-TRANS-COUNT
               END-IF
               PERFORM 2310-READ-TRANS
           END-PERFORM
           .

       2310-READ-TRANS.
           READ TRANS-FILE
               AT END SET END-OF-TRANS TO TRUE
           END-READ
           .

       2320-FORMAT-TRANS-LINE.
           MOVE TRANS-DATE TO WS-TL-DATE
           MOVE TRANS-DESC TO WS-TL-DESC
           MOVE TRANS-AMOUNT TO WS-TL-AMT

           EVALUATE TRANS-TYPE
               WHEN 'D'
                   MOVE 'DEP ' TO WS-TL-TYPE
                   ADD TRANS-AMOUNT TO WS-RUNNING-BAL
                   ADD TRANS-AMOUNT TO WS-TOTAL-CREDITS
               WHEN 'W'
                   MOVE 'WDR ' TO WS-TL-TYPE
                   SUBTRACT TRANS-AMOUNT FROM WS-RUNNING-BAL
                   ADD TRANS-AMOUNT TO WS-TOTAL-DEBITS
               WHEN 'T'
                   MOVE 'TFR ' TO WS-TL-TYPE
                   SUBTRACT TRANS-AMOUNT FROM WS-RUNNING-BAL
                   ADD TRANS-AMOUNT TO WS-TOTAL-DEBITS
               WHEN 'I'
                   MOVE 'INT ' TO WS-TL-TYPE
                   ADD TRANS-AMOUNT TO WS-RUNNING-BAL
                   ADD TRANS-AMOUNT TO WS-TOTAL-CREDITS
               WHEN 'F'
                   MOVE 'FEE ' TO WS-TL-TYPE
                   SUBTRACT TRANS-AMOUNT FROM WS-RUNNING-BAL
                   ADD TRANS-AMOUNT TO WS-TOTAL-DEBITS
               WHEN 'P'
                   MOVE 'PMT ' TO WS-TL-TYPE
                   SUBTRACT TRANS-AMOUNT FROM WS-RUNNING-BAL
                   ADD TRANS-AMOUNT TO WS-TOTAL-DEBITS
           END-EVALUATE

           MOVE WS-RUNNING-BAL TO WS-TL-BAL
           .

       2400-WRITE-SUMMARY.
           WRITE STMT-REC FROM WS-SEPARATOR
           MOVE WS-RUNNING-BAL  TO WS-CLOSE-BALANCE
           MOVE WS-CLOSE-BALANCE TO WS-SI-CLOSEBAL
           WRITE STMT-REC FROM WS-CLOSE-BAL-LINE
           WRITE STMT-REC FROM WS-BLANK-LINE
           MOVE WS-TOTAL-CREDITS TO WS-SI-CREDITS
           WRITE STMT-REC FROM WS-SUMMARY-1
           MOVE WS-TOTAL-DEBITS TO WS-SI-DEBITS
           WRITE STMT-REC FROM WS-SUMMARY-2
           MOVE WS-TRANS-COUNT  TO WS-SI-TRCOUNT
           WRITE STMT-REC FROM WS-SUMMARY-3
           WRITE STMT-REC FROM WS-BLANK-LINE
           WRITE STMT-REC FROM WS-FOOTER
           WRITE STMT-REC FROM WS-BANNER-TOP
           .

       9000-CLEANUP.
           CLOSE ACCT-FILE
           CLOSE TRANS-FILE
           CLOSE STMT-FILE
           .
