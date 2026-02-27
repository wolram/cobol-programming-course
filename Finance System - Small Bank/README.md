# Small Bank Finance System

A modular COBOL finance system built as a learning project alongside the
COBOL Programming Course. Designed like a classic 1980s bank batch processing
system, with a clear upgrade path to modern technologies.

## Architecture Overview

```
                    +------------+
                    |  MAINMENU  |  Interactive entry point
                    +-----+------+
                          |
          +------+--------+--------+--------+------+
          |      |        |        |        |      |
      +---v--+--v---+--v----+--v----+--v----+--v---+
      |ACCT  |TRANS |INT   |LOAN  |STMT  |System|
      |MGR   |ACT   |CALC  |MGR   |GEN   |Info  |
      +---+--+--+---+--+---+--+---+--+---+------+
          |      |      |      |      |
      +---v------v------v------v------v---+
      |       Shared Copybooks (CPY)      |
      |  ACCTDEF  |  TRANSDEF  |  LOANDEF |
      +---+-------+------+----+---+-------+
          |              |        |
      +---v---+  +-------v--+ +--v------+
      |ACCOUNTS| |TRANSACTIONS| | LOANS  |
      |  .dat  | |   .dat   | |  .dat   |
      +--------+ +----------+ +---------+
```

## Modules

| Module     | Program    | Description                                  |
|------------|------------|----------------------------------------------|
| **MAINMENU** | MAINMENU.cbl | System entry point, menu-driven navigation |
| **ACCTMGR**  | ACCTMGR.cbl  | Account listing, balance reports           |
| **TRANSACT** | TRANSACT.cbl | Deposit/withdrawal processing, NSF checks  |
| **INTCALC**  | INTCALC.cbl  | Interest calculation with tiered rates      |
| **LOANMGR**  | LOANMGR.cbl | Loan amortization schedules                |
| **STMTGEN**  | STMTGEN.cbl  | Monthly bank statement generation          |

## COBOL Concepts Demonstrated

Each module teaches specific COBOL concepts:

- **ACCTMGR** - File I/O, EVALUATE, record formatting, report totals
- **TRANSACT** - Conditional logic, NSF validation, audit trail, counters
- **INTCALC** - COMPUTE with ROUNDED, tiered rate logic, financial math
- **LOANMGR** - Amortization formula, iterative PERFORM, compound interest
- **STMTGEN** - Control breaks, STRING function, multi-file processing
- **MAINMENU** - CALL statement, ACCEPT/DISPLAY, program flow control

## Shared Copybooks

Located in `cpy/` - these define shared data structures (like header files):

- `ACCTDEF.cpy` - Account master record (120 bytes)
- `TRANSDEF.cpy` - Transaction record (80 bytes)
- `LOANDEF.cpy` - Loan record (100 bytes)

## Directory Structure

```
Finance System - Small Bank/
├── cbl/                    COBOL source programs
│   ├── MAINMENU.cbl        Main menu / system entry
│   ├── ACCTMGR.cbl         Account management
│   ├── TRANSACT.cbl         Transaction processing
│   ├── INTCALC.cbl          Interest calculator
│   ├── LOANMGR.cbl          Loan management
│   └── STMTGEN.cbl          Statement generator
├── cpy/                    Copybooks (shared data definitions)
│   ├── ACCTDEF.cpy          Account record layout
│   ├── TRANSDEF.cpy         Transaction record layout
│   └── LOANDEF.cpy          Loan record layout
├── data/                   Sample data files
│   ├── ACCOUNTS.dat         Account master file
│   ├── TRANSACTIONS.dat     Transaction log
│   └── LOANS.dat            Loan records
├── jcl/                    JCL for z/OS compilation & execution
│   ├── ACCTMGRJ.jcl
│   ├── TRANSCTJ.jcl
│   ├── INTCALCJ.jcl
│   ├── LOANMGRJ.jcl
│   └── STMTGENJ.jcl
└── README.md               This file
```

## Upgrade Path

This system is designed to evolve. Here's the classic mainframe modernization
journey you can follow:

### Phase 1: Sequential Files (Current - "1980s Style")
- Flat sequential files for data storage
- Batch processing with JCL
- Report generation to SYSOUT
- **You are here!**

### Phase 2: VSAM Files ("1990s Style")
- Convert sequential files to VSAM KSDS (Key-Sequenced Data Sets)
- Add indexed access for faster lookups
- Implement VSAM alternate indexes
- Add online record updates (not just batch)

### Phase 3: DB2 Database ("2000s Style")
- Migrate data to DB2 relational tables
- Replace file I/O with embedded SQL (EXEC SQL)
- Add referential integrity and constraints
- Use cursors for result set processing
- (Course #3 covers DB2 basics!)

### Phase 4: CICS Online ("Modern Mainframe")
- Add CICS transaction processing
- Build BMS screen maps for interactive terminals
- Real-time transaction processing (not just batch)
- Multi-user concurrent access
- Online inquiry and update capability

### Phase 5: API Modernization ("Today")
- Expose COBOL programs as REST APIs via z/OS Connect
- Add JSON data interchange
- Integration with web and mobile front-ends
- Microservices wrapper around existing COBOL logic

## Getting Started

### On z/OS (Mainframe)
1. Upload COBOL sources to `YOUR.ID.CBL` PDS
2. Upload copybooks to `YOUR.ID.CPY` PDS
3. Upload data files to `YOUR.ID.FINANCE.ACCOUNTS`, etc.
4. Submit JCL to compile and run each module
5. View output in SDSF

### Locally (with GnuCOBOL)
```bash
# Install GnuCOBOL
# Ubuntu/Debian: sudo apt install gnucobol
# macOS: brew install gnucobol

# Compile a module (example: ACCTMGR)
cobc -x -I cpy cbl/ACCTMGR.cbl

# Run with data files
export DD_ACCTFILE=data/ACCOUNTS.dat
export DD_RPTFILE=/dev/stdout
./ACCTMGR
```

## Sample Output

### Account Report (ACCTMGR)
```
ACCT NUM  TYPE ST   LAST NAME           FIRST NAME            BALANCE
--------------------------------------------------------------------------------
ACT0001001 CHK ACT  Martinez            Maria             $5,002.50
ACT0001002 SAV ACT  Johnson             Robert          $125,089.99
...
--------------------------------------------------------------------------------
TOTAL ACCOUNTS:     8     COMBINED BALANCE:   $531,906.62
```

### Transaction Log (TRANSACT)
```
======= TRANSACTION PROCESSING LOG ========================================
ACCOUNT    TYPE          AMOUNT  DESCRIPTION           NEW BALANCE  RESULT
--------------------------------------------------------------------------------
ACT0001001 DEP     $2,500.00  Payroll Direct Deposit   $7,502.50  OK
ACT0001001 WDR       $750.00  ATM Withdrawal           $6,752.50  OK
ACT0001005 WDR     $9,999.00  Rent Payment - DECLINED  $1,200.00  NSF
```

## Learning Exercises

Try these modifications to deepen your COBOL skills:

1. **Add a transfer module** - Move money between two accounts
2. **Add overdraft protection** - Link checking to savings for NSF coverage
3. **Add date validation** - Verify transaction dates are valid
4. **Add a customer search** - Find accounts by name (partial match)
5. **Convert to VSAM** - Phase 2 of the upgrade path
6. **Add unit tests** - Use the testing patterns from Course #4
