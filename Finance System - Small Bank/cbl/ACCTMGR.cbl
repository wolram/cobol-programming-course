      *---------------------------------------------------------
      * ACCTMGR - Account Management Module
      * Small Bank Finance System
      *
      * This module handles:
      * - Creating new accounts (Checking, Savings)
      * - Viewing account details
      * - Listing all accounts
      * - Closing accounts
      *
      * This is a batch program that reads account commands
      * from an input file and processes them.
      *---------------------------------------------------------
       IDENTIFICATION DIVISION.
       PROGRAM-ID.    ACCTMGR.
       AUTHOR.        STUDENT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ACCT-FILE  ASSIGN TO ACCTFILE
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS IS WS-ACCT-STATUS.
           SELECT RPT-FILE   ASSIGN TO RPTFILE.

       DATA DIVISION.
       FILE SECTION.

       FD  ACCT-FILE RECORDING MODE F.
       COPY ACCTDEF.

       FD  RPT-FILE RECORDING MODE F.
       01  RPT-REC             PIC X(80).

       WORKING-STORAGE SECTION.

       01  WS-ACCT-STATUS      PIC XX.
       01  WS-EOF-FLAG         PIC X VALUE 'N'.
           88  END-OF-FILE     VALUE 'Y'.

       01  WS-ACCT-COUNT       PIC 9(5) VALUE ZEROS.
       01  WS-TOTAL-BALANCE    PIC S9(11)V99 VALUE ZEROS.

      * Report line formats
       01  WS-HEADER-LINE.
           05  FILLER          PIC X(10) VALUE 'ACCT NUM  '.
           05  FILLER          PIC X(5)  VALUE 'TYPE '.
           05  FILLER          PIC X(2)  VALUE 'ST'.
           05  FILLER          PIC X(3)  VALUE '   '.
           05  FILLER          PIC X(20) VALUE 'LAST NAME           '.
           05  FILLER          PIC X(15) VALUE 'FIRST NAME     '.
           05  FILLER          PIC X(15) VALUE '        BALANCE'.
           05  FILLER          PIC X(10) VALUE SPACES.

       01  WS-DETAIL-LINE.
           05  WS-DET-ACCT     PIC X(10).
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-DET-TYPE     PIC X(3).
           05  FILLER          PIC X(1)  VALUE SPACE.
           05  WS-DET-STATUS   PIC X(3).
           05  FILLER          PIC X(2)  VALUE SPACES.
           05  WS-DET-LNAME    PIC X(20).
           05  WS-DET-FNAME    PIC X(15).
           05  WS-DET-BAL      PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(10) VALUE SPACES.

       01  WS-SUMMARY-LINE.
           05  FILLER          PIC X(20)
                               VALUE 'TOTAL ACCOUNTS: '.
           05  WS-SUM-COUNT    PIC Z(4)9.
           05  FILLER          PIC X(5) VALUE SPACES.
           05  FILLER          PIC X(20)
                               VALUE 'COMBINED BALANCE: '.
           05  WS-SUM-BAL      PIC $$$,$$$,$$9.99-.
           05  FILLER          PIC X(10) VALUE SPACES.

       01  WS-TYPE-DESC        PIC X(3).

       01  WS-STATUS-DESC      PIC X(3).

       01  WS-SEPARATOR        PIC X(80) VALUE ALL '-'.

      *---------------------------------------------------------
       PROCEDURE DIVISION.
      *---------------------------------------------------------
       0000-MAIN.
           PERFORM 1000-INIT
           PERFORM 2000-PROCESS-ACCOUNTS
               UNTIL END-OF-FILE
           PERFORM 3000-WRITE-SUMMARY
           PERFORM 9000-CLEANUP
           GOBACK
           .

       1000-INIT.
           OPEN INPUT  ACCT-FILE
           OPEN OUTPUT RPT-FILE
           WRITE RPT-REC FROM WS-HEADER-LINE
           WRITE RPT-REC FROM WS-SEPARATOR
           PERFORM 2100-READ-ACCOUNT
           .

       2000-PROCESS-ACCOUNTS.
           PERFORM 2200-FORMAT-DETAIL
           WRITE RPT-REC FROM WS-DETAIL-LINE
           ADD 1 TO WS-ACCT-COUNT
           ADD ACCT-BALANCE TO WS-TOTAL-BALANCE
           PERFORM 2100-READ-ACCOUNT
           .

       2100-READ-ACCOUNT.
           READ ACCT-FILE
               AT END SET END-OF-FILE TO TRUE
           END-READ
           .

       2200-FORMAT-DETAIL.
           MOVE ACCT-NUM        TO WS-DET-ACCT
           MOVE ACCT-BALANCE    TO WS-DET-BAL
           MOVE ACCT-LAST-NAME  TO WS-DET-LNAME
           MOVE ACCT-FIRST-NAME TO WS-DET-FNAME

           EVALUATE ACCT-TYPE
               WHEN 'C' MOVE 'CHK' TO WS-DET-TYPE
               WHEN 'S' MOVE 'SAV' TO WS-DET-TYPE
               WHEN 'L' MOVE 'LON' TO WS-DET-TYPE
               WHEN OTHER MOVE '???' TO WS-DET-TYPE
           END-EVALUATE

           EVALUATE ACCT-STATUS
               WHEN 'A' MOVE 'ACT' TO WS-DET-STATUS
               WHEN 'I' MOVE 'INA' TO WS-DET-STATUS
               WHEN 'F' MOVE 'FRZ' TO WS-DET-STATUS
               WHEN OTHER MOVE '???' TO WS-DET-STATUS
           END-EVALUATE
           .

       3000-WRITE-SUMMARY.
           WRITE RPT-REC FROM WS-SEPARATOR
           MOVE WS-ACCT-COUNT   TO WS-SUM-COUNT
           MOVE WS-TOTAL-BALANCE TO WS-SUM-BAL
           WRITE RPT-REC FROM WS-SUMMARY-LINE
           .

       9000-CLEANUP.
           CLOSE ACCT-FILE
           CLOSE RPT-FILE
           .
