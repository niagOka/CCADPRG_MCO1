/*
********************
Last names: Borbe, Caibigan, Sering, Won
Language: C
Paradigm(s): Procedural
********************
 */

/*
MP_7_C.c
Banking and currency exchange app with CSV storage and report generation:
register accounts, deposit, withdraw, convert currencies, record exchange
rates, show interest, and export banking reports.
*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <time.h>

#define CSV_FILENAME         "bank_transactions.csv"
#define REPORT1_FILENAME     "report1_banking_privilege_tiers.csv"
#define REPORT2_FILENAME     "report2_interest_expense_projection.csv"
#define REPORT3_FILENAME     "report3_suspicious_client_behavior.csv"
#define REPORT4_FILENAME     "report4_high_value_transactions.csv"
#define SUMMARY_FILENAME     "summary.json"

#define NUM_CURRENCIES       6
#define BASE_CURRENCY        0
#define LINE_SIZE            256
#define NAME_MAX_LEN         60
#define MIN_AMOUNT           0.01
#define MIN_INIT_DEPOSIT     5000.00
#define MIN_RATE             0.000001
#define MAX_AMOUNT           1000000000000.0
#define MAX_DAYS             36500

#define ANNUAL_INTEREST_RATE 0.05
#define DAYS_IN_YEAR         365.0
#define PROJECTION_DAYS      30

#define PRIV_MIN_ADB         100000.00
#define PRIV_SILVER_MAX      500000.00
#define PRIV_GOLD_MAX        1000000.00
#define INTEREST_MIN_BAL     10000.00
#define SUSPICIOUS_WITHDRAW  500000.00
#define SUSPICIOUS_VELOCITY  90.0
#define HIGH_VALUE_THRESHOLD 500000.00

typedef struct {
    const char *name;
    const char *code;
} Currency;

typedef struct {
    char      accountName[NAME_MAX_LEN + 1];
    long long accountNumber;
    int       day;
    int       month;
    int       year;
    int       hour;
    int       minute;
    int       second;
    char      currency[8];
    double    amount;
    int       isDeposit;           // 1 = deposit, 0 = withdrawal
    double    currentBalance;
} Transaction;

typedef struct {
    char   accountName[NAME_MAX_LEN + 1];
    long   accountAge;
    double currentBalance;
    double averageDailyBalance;
    char   privilegeTier[16];
} Report1Row;

typedef struct {
    char   accountName[NAME_MAX_LEN + 1];
    double currentBalance;
    double expectedInterest;
} Report2Row;

typedef struct {
    char      accountName[NAME_MAX_LEN + 1];
    long long accountNumber;
    int       day;
    int       month;
    int       year;
    long      dateSerial;
    double    totalWithdrawals;
    int       numDeposits;
    double    totalDeposits;
    double    turnoverVelocity;
    int       isSuspicious;        // 1 = Suspicious, 0 = Normal
} Report3Row;

static const Currency currencies[NUM_CURRENCIES] = {
    { "Philippine Peso",        "PHP" },
    { "United States Dollar",   "USD" },
    { "Japanese Yen",           "JPY" },
    { "British Pound Sterling", "GBP" },
    { "Euro",                   "EUR" },
    { "Chinese Yuan Renminbi",  "CNY" }
};

/*
Rates are how many pesos one unit of each currency is worth.
PHP is the base so it's always 1. The rest start at 0, meaning
"not recorded yet" (C zero-fills whatever we don't list).
*/
static double rates[NUM_CURRENCIES] = { 1.0 };

static Transaction *txList    = NULL;
static size_t       txCount   = 0;
static size_t       txCap     = 0;
static int          csvLoaded = 0;

// ---------- input helpers ----------

// Strips spaces and newlines from both ends of a string
static void trim(char *s)
{
    char  *start = s;
    size_t len;

    while (isspace((unsigned char)*start)) {
        start++;
    }
    len = strlen(start);
    while (len > 0 && isspace((unsigned char)start[len - 1])) {
        len--;
    }
    memmove(s, start, len);
    s[len] = '\0';
}

/*
Reads one whole line. Reading the full line first means bad input
like letters can't get stuck in the buffer and loop forever.
Returns 0 if the line was too long to be sensible.
*/
static int readLine(const char *prompt, char *buf, size_t size)
{
    size_t len;
    int    ch;

    printf("%s", prompt);
    fflush(stdout);

    // If the input is closed (Ctrl+D), just quit nicely
    if (fgets(buf, (int)size, stdin) == NULL) {
        printf("\nInput closed. Goodbye!\n");
        free(txList);
        exit(0);
    }

    len = strlen(buf);
    if (len > 0 && buf[len - 1] == '\n') {
        buf[len - 1] = '\0';
    } else if (!feof(stdin)) {
        // No newline means the line didn't fit, so throw away the rest
        while ((ch = getchar()) != '\n' && ch != EOF) {
            ;
        }
        buf[0] = '\0';
        return 0;
    }

    trim(buf);
    return 1;
}

// Keeps asking until the user types a valid number between min and max
static double readAmount(const char *prompt, double min, double max)
{
    char   line[LINE_SIZE];
    char  *end;
    double value;

    for (;;) {
        if (readLine(prompt, line, sizeof line)) {
            if (strspn(line, "0123456789.") != strlen(line)) {
                printf("Please type a valid amount (minimum %.2f).\n\n", min);
                continue;
            }
            value = strtod(line, &end);
            if (end != line && *end == '\0' && value >= min && value <= max) {
                return value;
            }
        }
        printf("Please type a valid amount (minimum %.2f).\n\n", min);
    }
}

/*
Same idea for menu choices. If defaultValue isn't 0, pressing Enter
on its own picks it.
*/
static int readChoice(const char *prompt, int low, int high, int defaultValue)
{
    char  line[LINE_SIZE];
    char *end;
    long  value;

    for (;;) {
        if (readLine(prompt, line, sizeof line)) {
            if (line[0] == '\0' && defaultValue != 0) {
                return defaultValue;
            }
            if (strspn(line, "0123456789") != strlen(line)) {
                printf("Please type just a number from %d to %d.\n\n", low, high);
                continue;
            }
            value = strtol(line, &end, 10);
            if (end != line && *end == '\0' && value >= low && value <= high) {
                return (int)value;
            }
        }
        printf("Please type just a number from %d to %d.\n\n", low, high);
    }
}

static int readYesNo(const char *prompt)
{
    char line[LINE_SIZE];

    for (;;) {
        if (readLine(prompt, line, sizeof line) && strlen(line) == 1) {
            if (tolower((unsigned char)line[0]) == 'y') {
                return 1;
            }
            if (tolower((unsigned char)line[0]) == 'n') {
                return 0;
            }
        }
        printf("Please type Y or N.\n\n");
    }
}

// ---------- small utilities ----------

static double roundToCents(double x)
{
    if (x < 0.0) {
        return -(double)(long long)(-x * 100.0 + 0.5) / 100.0;
    }
    return (double)(long long)(x * 100.0 + 0.5) / 100.0;
}

static int equalsIgnoreCase(const char *a, const char *b)
{
    while (*a && *b) {
        if (tolower((unsigned char)*a) != tolower((unsigned char)*b)) {
            return 0;
        }
        a++;
        b++;
    }
    return *a == '\0' && *b == '\0';
}

// Formats a number with commas and 2 decimals (e.g. 1234567.89 -> "1,234,567.89")
static void formatMoney(double val, char *out, size_t size)
{
    char   raw[64];
    char  *dot;
    size_t intLen, i, j = 0;
    int    neg = 0;

    val = roundToCents(val);
    if (val < 0.0) {
        neg = 1;
        val = -val;
    }

    snprintf(raw, sizeof raw, "%.2f", val);
    dot    = strchr(raw, '.');
    intLen = (size_t)(dot - raw);

    if (neg && j + 1 < size) {
        out[j++] = '-';
    }
    for (i = 0; i < intLen && j + 1 < size; i++) {
        if (i > 0 && (intLen - i) % 3 == 0 && j + 1 < size) {
            out[j++] = ',';
        }
        out[j++] = raw[i];
    }
    while (*dot && j + 1 < size) {
        out[j++] = *dot++;
    }
    out[j] = '\0';
}

static int isLeapYear(int y)
{
    return (y % 4 == 0 && y % 100 != 0) || (y % 400 == 0);
}

static int daysInMonth(int y, int m)
{
    static const int days[12] = { 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31 };

    if (m < 1 || m > 12) {
        return 0;
    }
    if (m == 2 && isLeapYear(y)) {
        return 29;
    }
    return days[m - 1];
}

/*
Turns a date into a single day count so subtracting two dates is exact
without dealing with mktime() timezone quirks.
*/
static long dateToSerial(int y, int m, int d)
{
    long yr  = y - (m <= 2);
    long era = (yr >= 0 ? yr : yr - 399) / 400;
    long yoe = yr - era * 400;
    long doy = (153 * (m + (m > 2 ? -3 : 9)) + 2) / 5 + d - 1;
    long doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    return era * 146097 + doe - 719468;
}

static void printCurrencyList(const char *heading)
{
    int i;

    printf("%s\n", heading);
    for (i = 0; i < NUM_CURRENCIES; i++) {
        printf("[%d] %s (%s)\n", i + 1, currencies[i].name, currencies[i].code);
    }
    printf("\n");
}

static int rateRecorded(int index)
{
    return rates[index] > 0.0;
}

static void printNoRate(int index)
{
    printf("No exchange rate recorded for %s yet. Use [5] Record Exchange Rates first.\n",
           currencies[index].code);
}

// ---------- csv helpers ----------

static int appendTxToMemory(const Transaction *tx)
{
    Transaction *grown;
    size_t       newCap;

    if (txCount == txCap) {
        newCap = (txCap == 0) ? 1024 : txCap * 2;
        grown  = (Transaction *)realloc(txList, newCap * sizeof(Transaction));
        if (grown == NULL) {
            printf("Out of memory while loading transactions.\n");
            return 0;
        }
        txList = grown;
        txCap  = newCap;
    }
    txList[txCount++] = *tx;
    return 1;
}

// Splits a CSV line in-place into up to maxFields columns
static int splitCsvLine(char *line, char *fields[], int maxFields)
{
    int   count = 0;
    char *p     = line;

    while (count < maxFields) {
        fields[count++] = p;
        p = strchr(p, ',');
        if (p == NULL) {
            break;
        }
        *p = '\0';
        p++;
    }
    return count;
}

static int parseDate(const char *s, int *d, int *m, int *y)
{
    if (sscanf(s, "%d/%d/%d", d, m, y) != 3) {
        return 0;
    }
    if (*y < 1900 || *y > 2100 || *m < 1 || *m > 12) {
        return 0;
    }
    if (*d < 1 || *d > daysInMonth(*y, *m)) {
        return 0;
    }
    return 1;
}

static int parseTime(const char *s, int *h, int *mi, int *sec)
{
    if (sscanf(s, "%d:%d:%d", h, mi, sec) != 3) {
        return 0;
    }
    if (*h < 0 || *h > 23 || *mi < 0 || *mi > 59 || *sec < 0 || *sec > 59) {
        return 0;
    }
    return 1;
}

/*
Reads bank_transactions.csv, keeps PHP rows only, and skips any
malformed lines. Prints the row counts when verbose is set.
*/
static int loadCsvFile(int verbose)
{
    FILE  *fp;
    char   line[LINE_SIZE];
    char  *fields[8];
    size_t totalRows = 0, phpRows = 0, invalidRows = 0;

    fp = fopen(CSV_FILENAME, "r");
    if (fp == NULL) {
        if (verbose) {
            printf("Could not open %s.\n", CSV_FILENAME);
        }
        return 0;
    }

    txCount = 0;

    // Skip the header row
    if (fgets(line, sizeof line, fp) == NULL) {
        fclose(fp);
        csvLoaded = 1;
        return 1;
    }

    while (fgets(line, sizeof line, fp) != NULL) {
        Transaction tx;
        char       *end1, *end2, *end3;
        int         nFields;

        trim(line);
        if (line[0] == '\0') {
            continue;
        }
        totalRows++;

        nFields = splitCsvLine(line, fields, 8);
        if (nFields != 8) {
            invalidRows++;
            continue;
        }

        trim(fields[0]); // account_name
        trim(fields[1]); // account_number
        trim(fields[2]); // date
        trim(fields[3]); // time
        trim(fields[4]); // currency
        trim(fields[5]); // amount
        trim(fields[6]); // type
        trim(fields[7]); // current_balance

        if (fields[0][0] == '\0' || fields[4][0] == '\0') {
            invalidRows++;
            continue;
        }

        // Only keep PHP transactions
        if (!equalsIgnoreCase(fields[4], "PHP")) {
            continue;
        }

        memset(&tx, 0, sizeof tx);
        strncpy(tx.accountName, fields[0], NAME_MAX_LEN);
        tx.accountName[NAME_MAX_LEN] = '\0';

        tx.accountNumber = strtoll(fields[1], &end1, 10);
        if (end1 == fields[1] || *end1 != '\0') {
            invalidRows++;
            continue;
        }

        if (!parseDate(fields[2], &tx.day, &tx.month, &tx.year)) {
            invalidRows++;
            continue;
        }
        if (!parseTime(fields[3], &tx.hour, &tx.minute, &tx.second)) {
            invalidRows++;
            continue;
        }

        strncpy(tx.currency, "PHP", sizeof tx.currency - 1);

        tx.amount = strtod(fields[5], &end2);
        tx.currentBalance = strtod(fields[7], &end3);
        if (end2 == fields[5] || *end2 != '\0' || tx.amount <= 0.0
            || end3 == fields[7] || *end3 != '\0') {
            invalidRows++;
            continue;
        }

        if (equalsIgnoreCase(fields[6], "deposit")) {
            tx.isDeposit = 1;
        } else if (equalsIgnoreCase(fields[6], "withdrawal")) {
            tx.isDeposit = 0;
        } else {
            invalidRows++;
            continue;
        }

        if (!appendTxToMemory(&tx)) {
            fclose(fp);
            return 0;
        }
        phpRows++;
    }

    fclose(fp);
    csvLoaded = 1;

    if (verbose) {
        printf("Processing dataset... (%zu rows loaded, %zu filtered for PHP currency",
               totalRows, phpRows);
        if (invalidRows > 0) {
            printf(", %zu invalid rows skipped", invalidRows);
        }
        printf(")\n");
    }
    return 1;
}

static int appendTxToCsv(const Transaction *tx)
{
    FILE *fp;
    int   needHeader = 0;

    fp = fopen(CSV_FILENAME, "r");
    if (fp == NULL) {
        needHeader = 1;
    } else {
        fclose(fp);
    }

    fp = fopen(CSV_FILENAME, "a");
    if (fp == NULL) {
        printf("Error: could not open %s for writing.\n", CSV_FILENAME);
        return 0;
    }

    if (needHeader) {
        fprintf(fp, "account_name,account_number,date,time,currency,amount,type,current_balance\n");
    }

    fprintf(fp, "%s,%lld,%02d/%02d/%04d,%02d:%02d:%02d,%s,%.2f,%s,%.2f\n",
            tx->accountName,
            tx->accountNumber,
            tx->day, tx->month, tx->year,
            tx->hour, tx->minute, tx->second,
            tx->currency,
            tx->amount,
            tx->isDeposit ? "deposit" : "withdrawal",
            tx->currentBalance);

    fclose(fp);
    return 1;
}

static void getCurrentDateTime(Transaction *tx)
{
    time_t     now = time(NULL);
    struct tm *lt  = localtime(&now);

    tx->day    = lt->tm_mday;
    tx->month  = lt->tm_mon + 1;
    tx->year   = lt->tm_year + 1900;
    tx->hour   = lt->tm_hour;
    tx->minute = lt->tm_min;
    tx->second = lt->tm_sec;
}

static long long getNextAccountNumber(void)
{
    long long maxNum = 1092000000LL;
    size_t    i;

    for (i = 0; i < txCount; i++) {
        if (txList[i].accountNumber > maxNum) {
            maxNum = txList[i].accountNumber;
        }
    }
    return maxNum + 1;
}

/*
Looks up the latest transaction for an account name (case-insensitive)
and fills in its account number, stored name, and current balance.
*/
static int findAccountByName(const char *name, long long *outNum,
                             char *outName, double *outBalance)
{
    size_t i;
    int    found       = 0;
    long   bestSerial  = -1;
    int    bestTimeSec = -1;

    for (i = 0; i < txCount; i++) {
        if (equalsIgnoreCase(txList[i].accountName, name)) {
            long ser = dateToSerial(txList[i].year, txList[i].month, txList[i].day);
            int  sec = txList[i].hour * 3600 + txList[i].minute * 60 + txList[i].second;

            if (!found || ser > bestSerial || (ser == bestSerial && sec >= bestTimeSec)) {
                found       = 1;
                bestSerial  = ser;
                bestTimeSec = sec;
                *outNum     = txList[i].accountNumber;
                *outBalance = txList[i].currentBalance;
                strncpy(outName, txList[i].accountName, NAME_MAX_LEN);
                outName[NAME_MAX_LEN] = '\0';
            }
        }
    }
    return found;
}

// ---------- transactions ----------

static void registerAccount(void)
{
    char        name[LINE_SIZE];
    long long   dummyNum;
    char        dummyName[NAME_MAX_LEN + 1];
    double      dummyBal;
    Transaction tx;

    if (!csvLoaded) {
        loadCsvFile(0);
    }

    do {
        printf("\nRegister Account\n");

        for (;;) {
            if (readLine("Account Name: ", name, sizeof name)
                && name[0] != '\0' && strlen(name) <= NAME_MAX_LEN) {
                if (strchr(name, ',') != NULL) {
                    printf("Name can't contain commas.\n\n");
                    continue;
                }
                if (findAccountByName(name, &dummyNum, dummyName, &dummyBal)) {
                    printf("An account with that name already exists.\n\n");
                    continue;
                }
                break;
            }
            printf("Name can't be empty or longer than %d characters.\n\n", NAME_MAX_LEN);
        }

        memset(&tx, 0, sizeof tx);
        strncpy(tx.accountName, name, NAME_MAX_LEN);
        tx.accountNumber  = getNextAccountNumber();
        tx.amount         = roundToCents(readAmount("Initial Deposit: ", MIN_INIT_DEPOSIT, MAX_AMOUNT));
        tx.currentBalance = tx.amount;
        tx.isDeposit      = 1;
        strncpy(tx.currency, "PHP", sizeof tx.currency - 1);
        getCurrentDateTime(&tx);

        if (appendTxToCsv(&tx) && appendTxToMemory(&tx)) {
            printf("Account created successfully! (Account Number: %lld)\n", tx.accountNumber);
        }
    } while (readYesNo("Register another account? (Y/N): "));
}

// Deposit and withdraw are almost identical, so they share this one
static void transact(int isDeposit)
{
    const char *title = isDeposit ? "Deposit" : "Withdraw";
    char        prompt[LINE_SIZE];
    char        againPrompt[LINE_SIZE];
    char        nameInput[LINE_SIZE];
    char        foundName[NAME_MAX_LEN + 1];
    long long   accNum;
    double      balance, amount, newBalance;
    Transaction tx;

    if (!csvLoaded) {
        loadCsvFile(0);
    }

    snprintf(againPrompt, sizeof againPrompt, "%s another amount? (Y/N): ", title);

    do {
        printf("\n%s Amount\n", title);

        if (!readLine("Account Name: ", nameInput, sizeof nameInput) || nameInput[0] == '\0') {
            printf("Invalid account name.\n");
            continue;
        }

        if (!findAccountByName(nameInput, &accNum, foundName, &balance)) {
            printf("Account \"%s\" not found. Please register first.\n", nameInput);
            continue;
        }

        printf("Current Balance: %.2f\n", balance);
        printf("Currency: %s\n", currencies[BASE_CURRENCY].code);

        snprintf(prompt, sizeof prompt, "%s Amount: ", title);
        amount = roundToCents(readAmount(prompt, MIN_AMOUNT, MAX_AMOUNT));

        if (isDeposit) {
            newBalance = roundToCents(balance + amount);
            if (newBalance > MAX_AMOUNT) {
                printf("This deposit would push the balance over the limit.\n");
                continue;
            }
        } else {
            if (amount > balance) {
                printf("Insufficient balance.\n");
                continue;
            }
            newBalance = roundToCents(balance - amount);
        }

        memset(&tx, 0, sizeof tx);
        snprintf(tx.accountName, sizeof tx.accountName, "%s", foundName);
        tx.accountNumber  = accNum;
        tx.amount         = amount;
        tx.currentBalance = newBalance;
        tx.isDeposit      = isDeposit;
        strncpy(tx.currency, "PHP", sizeof tx.currency - 1);
        getCurrentDateTime(&tx);

        if (appendTxToCsv(&tx) && appendTxToMemory(&tx)) {
            printf("Updated Balance: %.2f\n", newBalance);
        }
    } while (readYesNo(againPrompt));
}

static void currencyExchange(void)
{
    int    src, dst;
    double amount;

    do {
        printf("\nForeign Currency Exchange\n");
        printCurrencyList("Source Currency Option:");
        src = readChoice("Source Currency: ", 1, NUM_CURRENCIES, 0) - 1;

        if (!rateRecorded(src)) {
            printNoRate(src);
            continue;
        }

        amount = readAmount("Source Amount: ", MIN_AMOUNT, MAX_AMOUNT);

        // Default target currency is always PHP
        printf("\nDefault Target Currency = %s (%s)\n",
               currencies[BASE_CURRENCY].name,
               currencies[BASE_CURRENCY].code);
        printf("Source Amount (%s) = %.2f\n\n",
               currencies[BASE_CURRENCY].code,
               amount * rates[src]);

        printCurrencyList("Exchanged Currency Options:");
        dst = readChoice("Exchange Currency (Enter for PHP): ",
                         1, NUM_CURRENCIES, BASE_CURRENCY + 1) - 1;

        if (!rateRecorded(dst)) {
            printNoRate(dst);
            continue;
        }

        // Go through PHP: source -> pesos -> target
        printf("Exchange Amount: %.2f\n", amount * rates[src] / rates[dst]);
    } while (readYesNo("\nConvert another currency (Y/N)? "));
}

static void recordExchangeRate(void)
{
    int index;

    printf("\nRecord Exchange Rate\n\n");
    printCurrencyList("Currency Options:");

    index = readChoice("Select Foreign Currency: ", 1, NUM_CURRENCIES, 0) - 1;

    if (index == BASE_CURRENCY) {
        printf("%s is the base currency, its rate is fixed at 1.00.\n",
               currencies[BASE_CURRENCY].code);
        return;
    }

    printf("Type how many %s one %s is worth.\n",
           currencies[BASE_CURRENCY].code, currencies[index].code);
    rates[index] = readAmount("Exchange Rate: ", MIN_RATE, MAX_AMOUNT);
}

static void showInterest(void)
{
    char      nameInput[LINE_SIZE];
    char      foundName[NAME_MAX_LEN + 1];
    long long accNum;
    int       days, day;
    double    balance, interest;

    if (!csvLoaded) {
        loadCsvFile(0);
    }

    printf("\nShow Interest Amount\n");
    if (!readLine("Account Name: ", nameInput, sizeof nameInput) || nameInput[0] == '\0') {
        printf("Invalid account name.\n");
        return;
    }

    if (!findAccountByName(nameInput, &accNum, foundName, &balance)) {
        printf("Account \"%s\" not found.\n", nameInput);
        return;
    }

    printf("Account Name: %s\n", foundName);
    printf("Current Balance: %.2f\n", balance);
    printf("Currency: %s\n", currencies[BASE_CURRENCY].code);
    printf("Interest Rate: %.0f%%\n\n", ANNUAL_INTEREST_RATE * 100.0);

    days = readChoice("Total Number of Days: ", 1, MAX_DAYS, 0);

    /*
    Each day: interest = end-of-day balance x (annual rate / 365),
    rounded to the centavo and added to the balance. This is only a
    preview, the real balance doesn't change.
    */
    printf("\nDay | Interest | Balance |\n");
    for (day = 1; day <= days; day++) {
        interest = roundToCents(balance * ANNUAL_INTEREST_RATE / DAYS_IN_YEAR);
        balance  = roundToCents(balance + interest);
        printf("%-3d | %-8.2f | %-7.2f |\n", day, interest, balance);
    }
}

// ---------- reports ----------

static int cmpTxChrono(const void *a, const void *b)
{
    const Transaction *ta = (const Transaction *)a;
    const Transaction *tb = (const Transaction *)b;
    long               sa, sb;
    int                secA, secB;

    if (ta->accountNumber != tb->accountNumber) {
        return (ta->accountNumber < tb->accountNumber) ? -1 : 1;
    }
    sa = dateToSerial(ta->year, ta->month, ta->day);
    sb = dateToSerial(tb->year, tb->month, tb->day);
    if (sa != sb) {
        return (sa < sb) ? -1 : 1;
    }
    secA = ta->hour * 3600 + ta->minute * 60 + ta->second;
    secB = tb->hour * 3600 + tb->minute * 60 + tb->second;
    if (secA != secB) {
        return (secA < secB) ? -1 : 1;
    }
    return 0;
}

static int cmpReport1(const void *a, const void *b)
{
    const Report1Row *ra = (const Report1Row *)a;
    const Report1Row *rb = (const Report1Row *)b;

    if (ra->averageDailyBalance != rb->averageDailyBalance) {
        return (ra->averageDailyBalance > rb->averageDailyBalance) ? -1 : 1;
    }
    return strcmp(ra->accountName, rb->accountName);
}

static int cmpReport2(const void *a, const void *b)
{
    const Report2Row *ra = (const Report2Row *)a;
    const Report2Row *rb = (const Report2Row *)b;

    if (ra->expectedInterest != rb->expectedInterest) {
        return (ra->expectedInterest > rb->expectedInterest) ? -1 : 1;
    }
    return strcmp(ra->accountName, rb->accountName);
}

// Ascending by date, then Suspicious before Normal
static int cmpReport3(const void *a, const void *b)
{
    const Report3Row *ra = (const Report3Row *)a;
    const Report3Row *rb = (const Report3Row *)b;

    if (ra->dateSerial != rb->dateSerial) {
        return (ra->dateSerial < rb->dateSerial) ? -1 : 1;
    }
    if (ra->isSuspicious != rb->isSuspicious) {
        return (ra->isSuspicious > rb->isSuspicious) ? -1 : 1;
    }
    return strcmp(ra->accountName, rb->accountName);
}

static int cmpReport4(const void *a, const void *b)
{
    const Transaction *ta = *(const Transaction *const *)a;
    const Transaction *tb = *(const Transaction *const *)b;

    if (ta->amount != tb->amount) {
        return (ta->amount > tb->amount) ? -1 : 1;
    }
    return strcmp(ta->accountName, tb->accountName);
}

static void generateAllReports(void)
{
    Transaction        *sorted   = NULL;
    Report1Row         *r1Rows   = NULL;
    Report2Row         *r2Rows   = NULL;
    Report3Row         *r3Rows   = NULL;
    const Transaction **r4Ptrs   = NULL;

    size_t accCount = 0, r1Count = 0, r2Count = 0, r3Count = 0, r4Count = 0;
    size_t i, start, end;
    int    latestYear = 0, latestMonth = 0;
    long   latestSerial = -1;
    int    lastMonthDays;
    long   monthStartSerial;

    double totalDeposits        = 0.0;
    double totalWithdrawals     = 0.0;
    double totalBalance         = 0.0;
    double totalInterestExpense = 0.0;

    FILE *fp;
    char  buf1[64], buf2[64], buf3[64];

    if (!csvLoaded || txCount == 0) {
        printf("No data loaded yet. Please choose [1] Load the file first.\n");
        return;
    }

    printf("Generating reports...\n");

    // Sort a copy by (accountNumber, date, time) so each account is grouped together
    sorted = (Transaction *)malloc(txCount * sizeof(Transaction));
    if (sorted == NULL) {
        printf("Out of memory.\n");
        return;
    }
    memcpy(sorted, txList, txCount * sizeof(Transaction));
    qsort(sorted, txCount, sizeof(Transaction), cmpTxChrono);

    for (i = 0; i < txCount; i++) {
        long ser = dateToSerial(sorted[i].year, sorted[i].month, sorted[i].day);
        if (ser > latestSerial) {
            latestSerial = ser;
            latestYear   = sorted[i].year;
            latestMonth  = sorted[i].month;
        }
        if (sorted[i].isDeposit) {
            totalDeposits += sorted[i].amount;
        } else {
            totalWithdrawals += sorted[i].amount;
        }
    }

    lastMonthDays    = daysInMonth(latestYear, latestMonth);
    monthStartSerial = dateToSerial(latestYear, latestMonth, 1);

    r1Rows = (Report1Row *)malloc(txCount * sizeof(Report1Row));
    r2Rows = (Report2Row *)malloc(txCount * sizeof(Report2Row));
    r3Rows = (Report3Row *)malloc(txCount * sizeof(Report3Row));
    r4Ptrs = (const Transaction **)malloc(txCount * sizeof(const Transaction *));

    if (!r1Rows || !r2Rows || !r3Rows || !r4Ptrs) {
        printf("Out of memory while preparing reports.\n");
        free(sorted);
        free(r1Rows);
        free(r2Rows);
        free(r3Rows);
        free(r4Ptrs);
        return;
    }

    start = 0;
    while (start < txCount) {
        const char *accName;
        long long   accNum;
        long        openSer;
        double      curBal;
        double      carryBal = 0.0;
        double      eodSum   = 0.0;
        int         d;
        size_t      ptr;

        end = start;
        while (end < txCount && sorted[end].accountNumber == sorted[start].accountNumber) {
            end++;
        }

        accName = sorted[start].accountName;
        accNum  = sorted[start].accountNumber;
        openSer = dateToSerial(sorted[start].year, sorted[start].month, sorted[start].day);
        curBal  = sorted[end - 1].currentBalance;
        accCount++;
        totalBalance += curBal;

        // Report 1: average daily balance over the latest month
        ptr = start;
        while (ptr < end && dateToSerial(sorted[ptr].year, sorted[ptr].month, sorted[ptr].day) < monthStartSerial) {
            carryBal = sorted[ptr].currentBalance;
            ptr++;
        }
        for (d = 0; d < lastMonthDays; d++) {
            long daySer = monthStartSerial + d;
            while (ptr < end && dateToSerial(sorted[ptr].year, sorted[ptr].month, sorted[ptr].day) == daySer) {
                carryBal = sorted[ptr].currentBalance;
                ptr++;
            }
            eodSum += carryBal;
        }

        {
            double adb = roundToCents(eodSum / (double)lastMonthDays);
            if (adb >= PRIV_MIN_ADB) {
                Report1Row r1;
                snprintf(r1.accountName, sizeof r1.accountName, "%s", accName);
                r1.accountAge          = latestSerial - openSer;
                r1.currentBalance      = curBal;
                r1.averageDailyBalance = adb;

                if (adb < PRIV_SILVER_MAX) {
                    strcpy(r1.privilegeTier, "Silver");
                } else if (adb < PRIV_GOLD_MAX) {
                    strcpy(r1.privilegeTier, "Gold");
                } else {
                    strcpy(r1.privilegeTier, "Platinum");
                }
                r1Rows[r1Count++] = r1;
            }
        }

        // Report 2: 30-day interest projection
        if (curBal >= INTEREST_MIN_BAL) {
            double simBal   = curBal;
            double totalInt = 0.0;
            int    dayIdx;

            for (dayIdx = 0; dayIdx < PROJECTION_DAYS; dayIdx++) {
                double dailyInt = roundToCents(simBal * ANNUAL_INTEREST_RATE / DAYS_IN_YEAR);
                simBal   = roundToCents(simBal + dailyInt);
                totalInt = roundToCents(totalInt + dailyInt);
            }

            Report2Row r2;
            snprintf(r2.accountName, sizeof r2.accountName, "%s", accName);
            r2.currentBalance   = curBal;
            r2.expectedInterest = totalInt;
            r2Rows[r2Count++]   = r2;
            totalInterestExpense = roundToCents(totalInterestExpense + totalInt);
        }

        // Report 3: daily totals and suspicious flag
        ptr = start;
        while (ptr < end) {
            long       curSer = dateToSerial(sorted[ptr].year, sorted[ptr].month, sorted[ptr].day);
            Report3Row r3;

            memset(&r3, 0, sizeof r3);
            snprintf(r3.accountName, sizeof r3.accountName, "%s", accName);
            r3.accountNumber = accNum;
            r3.day           = sorted[ptr].day;
            r3.month         = sorted[ptr].month;
            r3.year          = sorted[ptr].year;
            r3.dateSerial    = curSer;

            while (ptr < end && dateToSerial(sorted[ptr].year, sorted[ptr].month, sorted[ptr].day) == curSer) {
                if (sorted[ptr].isDeposit) {
                    r3.numDeposits++;
                    r3.totalDeposits += sorted[ptr].amount;
                } else {
                    r3.totalWithdrawals += sorted[ptr].amount;
                }
                ptr++;
            }

            r3.totalDeposits    = roundToCents(r3.totalDeposits);
            r3.totalWithdrawals = roundToCents(r3.totalWithdrawals);

            // Avoid dividing by zero if the account only withdrew that day
            if (r3.totalDeposits > 0.0) {
                r3.turnoverVelocity = roundToCents((r3.totalWithdrawals / r3.totalDeposits) * 100.0);
            } else {
                r3.turnoverVelocity = 0.0;
            }

            r3.isSuspicious = (r3.totalWithdrawals >= SUSPICIOUS_WITHDRAW
                               || r3.turnoverVelocity >= SUSPICIOUS_VELOCITY) ? 1 : 0;
            r3Rows[r3Count++] = r3;
        }

        // Report 4: single transactions >= 500,000.00 PHP
        for (i = start; i < end; i++) {
            if (sorted[i].amount >= HIGH_VALUE_THRESHOLD) {
                r4Ptrs[r4Count++] = &sorted[i];
            }
        }

        start = end;
    }

    qsort(r1Rows, r1Count, sizeof(Report1Row), cmpReport1);
    qsort(r2Rows, r2Count, sizeof(Report2Row), cmpReport2);
    qsort(r3Rows, r3Count, sizeof(Report3Row), cmpReport3);
    qsort(r4Ptrs, r4Count, sizeof(const Transaction *), cmpReport4);

    printf("Outputs saved to individual files...\n\n");

    fp = fopen(REPORT1_FILENAME, "w");
    if (fp != NULL) {
        fprintf(fp, "AccountName,AccountAge,CurrentBalance,AverageDailyBalance,PrivilegeTier\n");
        for (i = 0; i < r1Count; i++) {
            formatMoney(r1Rows[i].currentBalance, buf1, sizeof buf1);
            formatMoney(r1Rows[i].averageDailyBalance, buf2, sizeof buf2);
            fprintf(fp, "%s,%ld,\"%s\",\"%s\",%s\n",
                    r1Rows[i].accountName, r1Rows[i].accountAge,
                    buf1, buf2, r1Rows[i].privilegeTier);
        }
        fclose(fp);
    }

    printf("Report 1: Banking Privilege Tiers\n");
    printf("%-22s | %-5s | %-14s | %-14s | %-10s\n",
           "AccountName", "Age", "CurrentBalance", "AvgDailyBal", "Tier");
    for (i = 0; i < r1Count && i < 2; i++) {
        formatMoney(r1Rows[i].currentBalance, buf1, sizeof buf1);
        formatMoney(r1Rows[i].averageDailyBalance, buf2, sizeof buf2);
        printf("%-22s | %-5ld | %-14s | %-14s | %-10s\n",
               r1Rows[i].accountName, r1Rows[i].accountAge,
               buf1, buf2, r1Rows[i].privilegeTier);
    }
    printf("(Full table of %zu rows exported to %s)\n\n", r1Count, REPORT1_FILENAME);

    fp = fopen(REPORT2_FILENAME, "w");
    if (fp != NULL) {
        fprintf(fp, "AccountName,CurrentBalance,ExpectedInterest\n");
        for (i = 0; i < r2Count; i++) {
            formatMoney(r2Rows[i].currentBalance, buf1, sizeof buf1);
            formatMoney(r2Rows[i].expectedInterest, buf2, sizeof buf2);
            fprintf(fp, "%s,\"%s\",\"%s\"\n", r2Rows[i].accountName, buf1, buf2);
        }
        fclose(fp);
    }

    printf("Report 2: Interest Expense Projection\n");
    printf("%-22s | %-14s | %-16s\n", "AccountName", "CurrentBalance", "ExpectedInterest");
    for (i = 0; i < r2Count && i < 2; i++) {
        formatMoney(r2Rows[i].currentBalance, buf1, sizeof buf1);
        formatMoney(r2Rows[i].expectedInterest, buf2, sizeof buf2);
        printf("%-22s | %-14s | %-16s\n", r2Rows[i].accountName, buf1, buf2);
    }
    printf("(Full table of %zu rows exported to %s)\n\n", r2Count, REPORT2_FILENAME);

    fp = fopen(REPORT3_FILENAME, "w");
    if (fp != NULL) {
        fprintf(fp, "AccountName,Date,TotalWithdrawalAmounts,NumberOfDeposits,TotalDepositAmounts,TurnoverVelocity,RiskFlagLevel\n");
        for (i = 0; i < r3Count; i++) {
            formatMoney(r3Rows[i].totalWithdrawals, buf1, sizeof buf1);
            formatMoney(r3Rows[i].totalDeposits, buf2, sizeof buf2);
            formatMoney(r3Rows[i].turnoverVelocity, buf3, sizeof buf3);
            fprintf(fp, "%s,%02d/%02d/%04d,\"%s\",%d,\"%s\",\"%s\",%s\n",
                    r3Rows[i].accountName,
                    r3Rows[i].day, r3Rows[i].month, r3Rows[i].year,
                    buf1, r3Rows[i].numDeposits, buf2, buf3,
                    r3Rows[i].isSuspicious ? "Suspicious" : "Normal");
        }
        fclose(fp);
    }

    printf("Report 3: Suspicious Client Behavior\n");
    printf("%-20s | %-10s | %-12s | %-4s | %-12s | %-8s | %-10s\n",
           "AccountName", "Date", "Withdrawals", "Deps", "Deposits", "Vel(%)", "Risk");
    for (i = 0; i < r3Count && i < 2; i++) {
        formatMoney(r3Rows[i].totalWithdrawals, buf1, sizeof buf1);
        formatMoney(r3Rows[i].totalDeposits, buf2, sizeof buf2);
        printf("%-20s | %02d/%02d/%04d | %-12s | %-4d | %-12s | %-8.2f | %-10s\n",
               r3Rows[i].accountName,
               r3Rows[i].day, r3Rows[i].month, r3Rows[i].year,
               buf1, r3Rows[i].numDeposits, buf2, r3Rows[i].turnoverVelocity,
               r3Rows[i].isSuspicious ? "Suspicious" : "Normal");
    }
    printf("(Full table of %zu rows exported to %s)\n\n", r3Count, REPORT3_FILENAME);

    fp = fopen(REPORT4_FILENAME, "w");
    if (fp != NULL) {
        fprintf(fp, "AccountName,AccountNumber,Date,TransactionType,Amount,CurrentBalance\n");
        for (i = 0; i < r4Count; i++) {
            formatMoney(r4Ptrs[i]->amount, buf1, sizeof buf1);
            formatMoney(r4Ptrs[i]->currentBalance, buf2, sizeof buf2);
            fprintf(fp, "%s,%lld,%02d/%02d/%04d,%s,\"%s\",\"%s\"\n",
                    r4Ptrs[i]->accountName,
                    r4Ptrs[i]->accountNumber,
                    r4Ptrs[i]->day, r4Ptrs[i]->month, r4Ptrs[i]->year,
                    r4Ptrs[i]->isDeposit ? "deposit" : "withdrawal",
                    buf1, buf2);
        }
        fclose(fp);
    }

    printf("Report 4: High-Value Transactions Audit (>= 500,000.00 PHP)\n");
    printf("%-20s | %-10s | %-10s | %-10s | %-12s\n",
           "AccountName", "AcctNum", "Date", "Type", "Amount");
    for (i = 0; i < r4Count && i < 2; i++) {
        formatMoney(r4Ptrs[i]->amount, buf1, sizeof buf1);
        printf("%-20s | %-10lld | %02d/%02d/%04d | %-10s | %-12s\n",
               r4Ptrs[i]->accountName,
               r4Ptrs[i]->accountNumber,
               r4Ptrs[i]->day, r4Ptrs[i]->month, r4Ptrs[i]->year,
               r4Ptrs[i]->isDeposit ? "deposit" : "withdrawal",
               buf1);
    }
    printf("(Full table of %zu rows exported to %s)\n\n", r4Count, REPORT4_FILENAME);

    totalDeposits        = roundToCents(totalDeposits);
    totalWithdrawals     = roundToCents(totalWithdrawals);
    totalBalance         = roundToCents(totalBalance);
    totalInterestExpense = roundToCents(totalInterestExpense);

    fp = fopen(SUMMARY_FILENAME, "w");
    if (fp != NULL) {
        fprintf(fp,
                "{\n"
                "  \"total_accounts\": %zu,\n"
                "  \"total_deposits\": %.2f,\n"
                "  \"total_withdrawals\": %.2f,\n"
                "  \"total_balance\": %.2f,\n"
                "  \"total_interest_expense\": %.2f\n"
                "}\n",
                accCount, totalDeposits, totalWithdrawals,
                totalBalance, totalInterestExpense);
        fclose(fp);
    }

    printf("Summary State (%s):\n", SUMMARY_FILENAME);
    printf("{\"total_accounts\": %zu, \"total_deposits\": %.2f, \"total_withdrawals\": %.2f, \"total_balance\": %.2f, \"total_interest_expense\": %.2f}\n",
           accCount, totalDeposits, totalWithdrawals, totalBalance, totalInterestExpense);

    free(sorted);
    free(r1Rows);
    free(r2Rows);
    free(r3Rows);
    free(r4Ptrs);
}

static void generateReportsMenu(void)
{
    int choice;

    for (;;) {
        printf("\nGenerate Reports\n");
        printf("[1] Load the file\n");
        printf("[2] Generate Reports\n");
        printf("[3] Back to Main Menu\n\n");

        choice = readChoice("Enter choice: ", 1, 3, 0);
        if (choice == 1) {
            loadCsvFile(1);
        } else if (choice == 2) {
            generateAllReports();
        } else {
            break;
        }
    }
}

// ---------- main ----------

static int showMainMenu(void)
{
    printf("\nSelect Transaction:\n");
    printf("[1] Register Account\n");
    printf("[2] Deposit Amount\n");
    printf("[3] Withdraw Amount\n");
    printf("[4] Currency Exchange\n");
    printf("[5] Record Exchange Rates\n");
    printf("[6] Show Interest Amount\n");
    printf("[7] Generate Reports\n\n");

    return readChoice("Enter choice: ", 1, 7, 0);
}

int main(void)
{
    int keepGoing = 1;

    printf("Banking and Currency Exchange Application\n");

    while (keepGoing) {
        switch (showMainMenu()) {
            case 1: registerAccount();     break;
            case 2: transact(1);           break;
            case 3: transact(0);           break;
            case 4: currencyExchange();    break;
            case 5: recordExchangeRate();  break;
            case 6: showInterest();        break;
            case 7: generateReportsMenu(); break;
        }

        // Answering N here is how you leave the program
        keepGoing = readYesNo("\nBack to the Main Menu (Y/N): ");
    }

    free(txList);
    printf("\nThank you for banking with us!\n");
    return 0;
}
