/*
********************
Last names: Borbe, Caibigan, Sering, Won
Language: Java
Paradigm(s): Procedural
********************
 */
import java.io.IOException;
import java.io.RandomAccessFile;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.text.DecimalFormat;
import java.text.DecimalFormatSymbols;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.YearMonth;
import java.time.format.DateTimeFormatter;
import java.time.format.ResolverStyle;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.NoSuchElementException;
import java.util.Scanner;
import java.util.TreeMap;

public class MCO2_7_Java {

    static final Scanner sc = new Scanner(System.in);

    static final String CSV_FILE = "bank_transactions.csv";
    static final String CSV_HEADER =
            "account_name,account_number,date,time,currency,amount,type,current_balance";

    static final String[] NAMES = {
        "Philippine Peso", "United States Dollar", "Japanese Yen",
        "British Pound Sterling", "Euro", "Chinese Yuan Renminni"
    };
    static final String[] CODES = { "PHP", "USD", "JPY", "GBP", "EUR", "CNY" };

    static final BigDecimal[] RATES = {
        new BigDecimal("1.00"), new BigDecimal("62.00"), new BigDecimal("0.40"),
        new BigDecimal("84.00"), new BigDecimal("72.00"), new BigDecimal("9.00")
    };

    static final BigDecimal ANNUAL_INTEREST = new BigDecimal("0.05");
    static final BigDecimal DAYS_IN_YEAR = new BigDecimal("365");
    static final int MAX_INTEREST_DAYS = 3650;

    static final BigDecimal MIN_INITIAL_DEPOSIT = new BigDecimal("5000.00");
    static final long FIRST_ACCOUNT_NUMBER = 1092000001L;

    static final BigDecimal ADB_MIN = new BigDecimal("100000");
    static final BigDecimal GOLD_MIN = new BigDecimal("500000");
    static final BigDecimal PLATINUM_MIN = new BigDecimal("1000000");
    static final BigDecimal INTEREST_MIN_BALANCE = new BigDecimal("10000");
    static final int PROJECTION_DAYS = 30;
    static final BigDecimal SUSPICIOUS_WITHDRAWAL = new BigDecimal("500000");
    static final BigDecimal SUSPICIOUS_TURNOVER = new BigDecimal("90");

    static final String REPORT1_FILE = "report1_banking_privilege_tiers.csv";
    static final String REPORT2_FILE = "report2_interest_expense_projection.csv";
    static final String REPORT3_FILE = "report3_suspicious_client_behavior.csv";
    static final String REPORT4_FILE = "report4_monthly_cash_flow.csv";
    static final String SUMMARY_FILE = "summary.json";

    static final DateTimeFormatter DATE_IN =
            DateTimeFormatter.ofPattern("d/M/uuuu").withResolverStyle(ResolverStyle.STRICT);
    static final DateTimeFormatter TIME_IN =
            DateTimeFormatter.ofPattern("H:mm:ss").withResolverStyle(ResolverStyle.STRICT);
    static final DateTimeFormatter DATE_OUT = DateTimeFormatter.ofPattern("dd/MM/yyyy");
    static final DateTimeFormatter TIME_OUT = DateTimeFormatter.ofPattern("HH:mm:ss");

    static final DecimalFormat RATE_FORMAT =
            new DecimalFormat("0.00##", DecimalFormatSymbols.getInstance(Locale.US));
    static final DecimalFormat COMMA_FORMAT =
            new DecimalFormat("#,##0.00", DecimalFormatSymbols.getInstance(Locale.US));

    static class Txn {
        long account;
        String name;
        LocalDateTime when;
        BigDecimal amount;
        boolean deposit;
        BigDecimal balance;
    }

    static class Dataset {
        List<Txn> txns = new ArrayList<>();
        Map<Long, List<Txn>> byAccount = new LinkedHashMap<>();
        int totalRows = 0;
        int phpRows = 0;
        int errorRows = 0;
    }

    static class DayStat {
        String name;
        LocalDate date;
        BigDecimal withdrawn = BigDecimal.ZERO;
        BigDecimal deposited = BigDecimal.ZERO;
        int deposits = 0;
        boolean suspicious;
        String turnover;
    }

    static Dataset loaded = null;
    static BigDecimal lastTotalInterest = BigDecimal.ZERO;

    static String readLine(String prompt) {
        System.out.print(prompt);
        try {
            return sc.nextLine().trim();
        } catch (NoSuchElementException e) {
            System.out.println("\nInput ended. Program will now exit!");
            System.exit(0);
            return "";
        }
    }

    static int readInt(String prompt, int min, int max) {
        while (true) {
            String input = readLine(prompt);
            try {
                int value = Integer.parseInt(input);
                if (value >= min && value <= max) {
                    return value;
                }
            } catch (NumberFormatException e) {
            }
            System.out.println("Please enter a whole number between " + min + " and " + max + ".\n");
        }
    }

    static BigDecimal readAmount(String prompt) {
        while (true) {
            String input = readLine(prompt);
            try {
                BigDecimal value = new BigDecimal(input).setScale(2, RoundingMode.HALF_UP);
                if (value.signum() > 0) {
                    return value;
                }
            } catch (NumberFormatException e) {
            }
            System.out.println("Please enter a number greater than 0, like 1000.00.\n");
        }
    }

    static BigDecimal readRate(String prompt) {
        while (true) {
            String input = readLine(prompt);
            try {
                BigDecimal value = new BigDecimal(input);
                if (value.signum() > 0) {
                    return value;
                }
            } catch (NumberFormatException e) {
            }
            System.out.println("Please enter a rate greater than 0, like 52.00.\n");
        }
    }

    static boolean readYesNo(String prompt) {
        while (true) {
            String input = readLine(prompt);
            if (input.equalsIgnoreCase("Y")) {
                return true;
            }
            if (input.equalsIgnoreCase("N")) {
                return false;
            }
            System.out.println("Please enter Y or N.\n");
        }
    }

    static String money(BigDecimal value) {
        return value.setScale(2, RoundingMode.HALF_UP).toPlainString();
    }

    static String comma(BigDecimal value) {
        COMMA_FORMAT.setRoundingMode(RoundingMode.HALF_UP);
        return COMMA_FORMAT.format(value);
    }

    static BigDecimal convert(BigDecimal amount, int from, int to) {
        return amount.multiply(RATES[from]).divide(RATES[to], 2, RoundingMode.HALF_UP);
    }

    static void printCurrencyOptions() {
        for (int i = 0; i < CODES.length; i++) {
            System.out.println("[" + (i + 1) + "] " + NAMES[i] + " (" + CODES[i] + ")");
        }
    }

    static int selectCurrency(String header, String prompt) {
        System.out.println(header);
        printCurrencyOptions();
        System.out.println();
        return readInt(prompt, 1, CODES.length) - 1;
    }

    static List<String> splitCsv(String line) {
        List<String> out = new ArrayList<>();
        StringBuilder cur = new StringBuilder();
        boolean quoted = false;
        for (int i = 0; i < line.length(); i++) {
            char c = line.charAt(i);
            if (c == '"') {
                if (quoted && i + 1 < line.length() && line.charAt(i + 1) == '"') {
                    cur.append('"');
                    i++;
                } else {
                    quoted = !quoted;
                }
            } else if (c == ',' && !quoted) {
                out.add(cur.toString());
                cur.setLength(0);
            } else {
                cur.append(c);
            }
        }
        out.add(cur.toString());
        return out;
    }

    static String csvField(String s) {
        if (s.contains(",") || s.contains("\"")) {
            return "\"" + s.replace("\"", "\"\"") + "\"";
        }
        return s;
    }

    static String joinCsv(String[] fields) {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < fields.length; i++) {
            if (i > 0) {
                sb.append(',');
            }
            sb.append(csvField(fields[i]));
        }
        return sb.toString();
    }

    static Txn parseRow(String line) {
        List<String> f = splitCsv(line);
        if (f.size() != 8) {
            throw new IllegalArgumentException("expected 8 columns, found " + f.size());
        }
        for (int i = 0; i < f.size(); i++) {
            f.set(i, f.get(i).trim());
            if (f.get(i).isEmpty()) {
                throw new IllegalArgumentException("missing value in column " + (i + 1));
            }
        }
        Txn t = new Txn();
        t.name = f.get(0);
        t.account = Long.parseLong(f.get(1));
        t.when = LocalDateTime.of(LocalDate.parse(f.get(2), DATE_IN), LocalTime.parse(f.get(3), TIME_IN));
        t.amount = new BigDecimal(f.get(5));
        String type = f.get(6).toLowerCase();
        if (!type.equals("deposit") && !type.equals("withdrawal")) {
            throw new IllegalArgumentException("unknown type '" + f.get(6) + "'");
        }
        t.deposit = type.equals("deposit");
        t.balance = new BigDecimal(f.get(7));
        if (t.amount.signum() <= 0) {
            throw new IllegalArgumentException("amount must be positive");
        }
        if (!f.get(4).equalsIgnoreCase("PHP")) {
            t.name = null;
        }
        return t;
    }

    static Dataset loadFile(boolean verbose) {
        Dataset ds = new Dataset();
        Path path = Paths.get(CSV_FILE);
        if (!Files.exists(path)) {
            return ds;
        }

        List<String> lines;
        try {
            lines = Files.readAllLines(path, StandardCharsets.UTF_8);
        } catch (IOException e) {
            System.out.println("Could not read " + CSV_FILE + ": " + e.getMessage());
            return ds;
        }

        int shownErrors = 0;
        for (int i = 1; i < lines.size(); i++) {
            String line = lines.get(i);
            if (line.trim().isEmpty()) {
                continue;
            }
            ds.totalRows++;
            try {
                Txn t = parseRow(line);
                if (t.name == null) {
                    continue;
                }
                ds.txns.add(t);
                ds.byAccount.computeIfAbsent(t.account, k -> new ArrayList<>()).add(t);
                ds.phpRows++;
            } catch (RuntimeException e) {
                ds.errorRows++;
                if (verbose && shownErrors < 5) {
                    System.out.println("  Skipped line " + (i + 1) + ": " + e.getMessage());
                    shownErrors++;
                }
            }
        }
        return ds;
    }

    static boolean appendTransaction(long account, String name, BigDecimal amount,
                                     boolean isDeposit, BigDecimal newBalance) {
        Path path = Paths.get(CSV_FILE);
        try {
            if (!Files.exists(path) || Files.size(path) == 0) {
                Files.write(path, (CSV_HEADER + "\r\n").getBytes(StandardCharsets.UTF_8));
            } else {
                try (RandomAccessFile raf = new RandomAccessFile(CSV_FILE, "r")) {
                    raf.seek(raf.length() - 1);
                    if (raf.read() != '\n') {
                        Files.write(path, "\r\n".getBytes(StandardCharsets.UTF_8),
                                java.nio.file.StandardOpenOption.APPEND);
                    }
                }
            }
            LocalDateTime now = LocalDateTime.now();
            String row = joinCsv(new String[] {
                name, String.valueOf(account), now.format(DATE_OUT), now.format(TIME_OUT), "PHP",
                money(amount), isDeposit ? "deposit" : "withdrawal", money(newBalance)
            }) + "\r\n";
            Files.write(path, row.getBytes(StandardCharsets.UTF_8),
                    java.nio.file.StandardOpenOption.APPEND);
            return true;
        } catch (IOException e) {
            System.out.println("Could not write to " + CSV_FILE + ": " + e.getMessage());
            return false;
        }
    }

    static Txn lastTxn(Dataset ds, long account) {
        List<Txn> list = ds.byAccount.get(account);
        return (list == null || list.isEmpty()) ? null : list.get(list.size() - 1);
    }

    static long findAccount(Dataset ds, String input) {
        if (input.matches("\\d{10}")) {
            long number = Long.parseLong(input);
            if (ds.byAccount.containsKey(number)) {
                return number;
            }
        }
        long found = -1;
        for (Map.Entry<Long, List<Txn>> e : ds.byAccount.entrySet()) {
            if (e.getValue().get(0).name.equalsIgnoreCase(input)) {
                if (found != -1) {
                    System.out.println("More than one account has that name. Please use the account number.");
                    return -1;
                }
                found = e.getKey();
            }
        }
        return found;
    }

    static long nextAccountNumber(Dataset ds) {
        long max = 0;
        for (long n : ds.byAccount.keySet()) {
            max = Math.max(max, n);
        }
        return max == 0 ? FIRST_ACCOUNT_NUMBER : max + 1;
    }

    static long askAccount(Dataset ds) {
        while (true) {
            String input = readLine("Account Name (or Account Number): ");
            long number = input.isEmpty() ? -1 : findAccount(ds, input);
            if (number != -1) {
                return number;
            }
            System.out.println("Account not found.");
            if (!readYesNo("Try again? (Y/N): ")) {
                return -1;
            }
        }
    }

    static void register() {
        do {
            Dataset ds = loadFile(false);
            System.out.println("Register Account");

            String name;
            while (true) {
                name = readLine("Account Name (First Name Last Name): ");
                boolean validChars = name.matches("[\\p{L}][\\p{L} .'-]*");
                boolean twoWords = name.split("\\s+").length >= 2;
                boolean taken = false;
                for (List<Txn> list : ds.byAccount.values()) {
                    if (list.get(0).name.equalsIgnoreCase(name)) {
                        taken = true;
                    }
                }
                if (validChars && twoWords && !taken) {
                    break;
                }
                System.out.println(taken ? "That name is already registered.\n"
                        : "Please use the format: First Name Last Name (e.g. Juan Dela Cruz).\n");
            }

            BigDecimal deposit;
            while (true) {
                deposit = readAmount("Initial Deposit (min " + comma(MIN_INITIAL_DEPOSIT) + "): ");
                if (deposit.compareTo(MIN_INITIAL_DEPOSIT) >= 0) {
                    break;
                }
                System.out.println("Initial deposit must be at least " + comma(MIN_INITIAL_DEPOSIT) + ".\n");
            }

            long number = nextAccountNumber(ds);
            if (appendTransaction(number, name, deposit, true, deposit)) {
                System.out.println("Account created successfully! Account Number: " + number);
            }
            System.out.println();
        } while (readYesNo("Register another account? (Y/N): "));
        System.out.println();
    }

    static void transact(boolean isDeposit) {
        String title = isDeposit ? "Deposit" : "Withdraw";
        Dataset ds = loadFile(false);
        System.out.println(title + " Amount");

        if (ds.byAccount.isEmpty()) {
            System.out.println("No accounts yet. Please register an account first!\n");
            return;
        }
        long account = askAccount(ds);
        if (account == -1) {
            System.out.println();
            return;
        }

        Txn last = lastTxn(ds, account);
        String name = last.name;
        BigDecimal balance = last.balance;

        do {
            System.out.println("\nAccount Name: " + name);
            System.out.println("Current Balance: " + money(balance));
            System.out.println("Currency: PHP\n");

            int cur = selectCurrency("Currency Options:", "Currency: ");
            BigDecimal amount = readAmount(title + " Amount: ");
            BigDecimal inPhp = convert(amount, cur, 0);
            if (cur != 0) {
                System.out.println("Converted Amount: " + money(inPhp) + " PHP");
            }

            if (inPhp.signum() <= 0) {
                System.out.println("That amount is too small once converted to PHP.");
            } else if (!isDeposit && inPhp.compareTo(balance) > 0) {
                System.out.println("Insufficient balance! Transaction cancelled.");
            } else {
                BigDecimal updated = isDeposit ? balance.add(inPhp) : balance.subtract(inPhp);
                if (appendTransaction(account, name, inPhp, isDeposit, updated)) {
                    balance = updated;
                    System.out.println("Updated Balance: " + money(balance));
                }
            }
            System.out.println();
        } while (readYesNo(title + " another amount? (Y/N): "));
        System.out.println();
    }

    static void currencyExchange() {
        boolean another;
        do {
            System.out.println("Foreign Currency Exchange\n");
            int src = selectCurrency("Source Currency Options:", "Source Currency: ");
            BigDecimal amount = readAmount("Source Amount: ");

            System.out.println();
            int tgt = selectCurrency("Exchanged Currency Options:", "Exchange Currency: ");
            BigDecimal result = convert(amount, src, tgt);

            System.out.println();
            System.out.println("Exchange Amount: " + money(result) + " " + CODES[tgt]);

            System.out.println();
            another = readYesNo("Convert another currency (Y/N)? ");
            System.out.println();
        } while (another);
    }

    static void recordExchangeRates() {
        do {
            System.out.println("Record Exchange Rate\n");
            int cur = selectCurrency("", "Select Foreign Currency: ");

            if (cur == 0) {
                System.out.println("PHP is the base currency. Its rate is fixed at 1.00.");
            } else {
                BigDecimal rate = readRate("Exchange Rate (PHP per 1 " + CODES[cur] + "): ");
                RATES[cur] = rate;
                System.out.println("Recorded: 1 " + CODES[cur] + " = " + RATE_FORMAT.format(rate) + " PHP");
            }
            System.out.println();
        } while (readYesNo("Record another rate? (Y/N): "));
        System.out.println();
    }

    static BigDecimal dailyInterest(BigDecimal balance) {
        return balance.multiply(ANNUAL_INTEREST).divide(DAYS_IN_YEAR, 2, RoundingMode.HALF_UP);
    }

    static void showInterest() {
        Dataset ds = loadFile(false);
        System.out.println("Show Interest Amount");
        if (ds.byAccount.isEmpty()) {
            System.out.println("No accounts yet. Please register an account first!\n");
            return;
        }
        long account = askAccount(ds);
        if (account == -1) {
            System.out.println();
            return;
        }
        Txn last = lastTxn(ds, account);

        do {
            System.out.println("\nAccount Name: " + last.name);
            System.out.println("Current Balance: " + money(last.balance));
            System.out.println("Currency: PHP");
            System.out.println("Interest Rate: 5%");

            int days = readInt("Total Number of Days: ", 1, MAX_INTEREST_DAYS);
            System.out.println("Total Number of Days: " + days + (days == 1 ? " day" : " days") + "\n");

            System.out.println("Day | Interest | Balance |");
            BigDecimal running = last.balance;
            for (int day = 1; day <= days; day++) {
                BigDecimal interest = dailyInterest(running);
                running = running.add(interest);
                System.out.println(day + " | " + money(interest) + " | " + money(running) + " |");
            }
            System.out.println();
        } while (readYesNo("Show interest again? (Y/N): "));
        System.out.println();
    }

    static void writeCsv(String file, String[] header, List<String[]> rows) {
        StringBuilder sb = new StringBuilder(joinCsv(header)).append("\n");
        for (String[] row : rows) {
            sb.append(joinCsv(row)).append("\n");
        }
        try {
            Files.write(Paths.get(file), sb.toString().getBytes(StandardCharsets.UTF_8));
        } catch (IOException e) {
            System.out.println("Could not write " + file + ": " + e.getMessage());
        }
    }

    static void preview(String title, String file, String[] header, List<String[]> rows) {
        System.out.println(title);
        System.out.println("  " + String.join(" | ", header));
        for (int i = 0; i < Math.min(2, rows.size()); i++) {
            System.out.println("  " + String.join(" | ", rows.get(i)));
        }
        System.out.println("(Full table exported to " + file + ", " + rows.size() + " rows)\n");
    }

    static List<Txn> sortedByTime(List<Txn> list) {
        List<Txn> sorted = new ArrayList<>(list);
        sorted.sort(Comparator.comparing((Txn t) -> t.when));
        return sorted;
    }

    static LocalDate referenceDate(Dataset ds) {
        LocalDate latest = LocalDate.MIN;
        for (Txn t : ds.txns) {
            if (t.when.toLocalDate().isAfter(latest)) {
                latest = t.when.toLocalDate();
            }
        }
        return latest;
    }

    static void report1(Dataset ds, LocalDate asOf) {
        YearMonth month = YearMonth.from(asOf).minusMonths(1);
        int daysInMonth = month.lengthOfMonth();

        class Row {
            String name;
            long age;
            BigDecimal current;
            BigDecimal adb;
        }
        List<Row> rows = new ArrayList<>();

        for (List<Txn> raw : ds.byAccount.values()) {
            List<Txn> list = sortedByTime(raw);
            BigDecimal sum = BigDecimal.ZERO;
            BigDecimal balance = BigDecimal.ZERO;
            int idx = 0;
            for (int day = 1; day <= daysInMonth; day++) {
                LocalDate d = month.atDay(day);
                while (idx < list.size() && !list.get(idx).when.toLocalDate().isAfter(d)) {
                    balance = list.get(idx).balance;
                    idx++;
                }
                sum = sum.add(balance);
            }
            Row r = new Row();
            r.adb = sum.divide(new BigDecimal(daysInMonth), 2, RoundingMode.HALF_UP);
            if (r.adb.compareTo(ADB_MIN) < 0) {
                continue;
            }
            r.name = raw.get(0).name;
            r.age = ChronoUnit.DAYS.between(list.get(0).when.toLocalDate(), asOf);
            r.current = lastTxn(ds, raw.get(0).account).balance;
            rows.add(r);
        }
        rows.sort((a, b) -> b.adb.compareTo(a.adb));

        String[] header = { "AccountName", "AccountAge", "CurrentBalance", "AverageDailyBalance", "PrivilegeTier" };
        List<String[]> out = new ArrayList<>();
        for (Row r : rows) {
            String tier = r.adb.compareTo(PLATINUM_MIN) >= 0 ? "Platinum"
                    : r.adb.compareTo(GOLD_MIN) >= 0 ? "Gold" : "Silver";
            out.add(new String[] { r.name, String.valueOf(r.age), comma(r.current), comma(r.adb), tier });
        }
        writeCsv(REPORT1_FILE, header, out);
        preview("Report 1: Banking Privilege Tiers (" + month + ")", REPORT1_FILE, header, out);
    }

    static void report2(Dataset ds) {
        class Row {
            String name;
            BigDecimal current;
            BigDecimal interest;
        }
        List<Row> rows = new ArrayList<>();
        BigDecimal total = BigDecimal.ZERO;

        for (Map.Entry<Long, List<Txn>> e : ds.byAccount.entrySet()) {
            Txn last = lastTxn(ds, e.getKey());
            if (last.balance.compareTo(INTEREST_MIN_BALANCE) < 0) {
                continue;
            }
            BigDecimal running = last.balance;
            for (int day = 1; day <= PROJECTION_DAYS; day++) {
                running = running.add(dailyInterest(running));
            }
            Row r = new Row();
            r.name = e.getValue().get(0).name;
            r.current = last.balance;
            r.interest = running.subtract(last.balance);
            total = total.add(r.interest);
            rows.add(r);
        }
        rows.sort((a, b) -> b.interest.compareTo(a.interest));
        lastTotalInterest = total;

        String[] header = { "AccountName", "CurrentBalance", "ExpectedInterest" };
        List<String[]> out = new ArrayList<>();
        for (Row r : rows) {
            out.add(new String[] { r.name, comma(r.current), comma(r.interest) });
        }
        writeCsv(REPORT2_FILE, header, out);
        preview("Report 2: Interest Expense Projection", REPORT2_FILE, header, out);
    }

    static void report3(Dataset ds) {
        Map<String, DayStat> days = new LinkedHashMap<>();
        for (Txn t : ds.txns) {
            LocalDate d = t.when.toLocalDate();
            DayStat s = days.computeIfAbsent(t.account + "|" + d, k -> new DayStat());
            s.name = t.name;
            s.date = d;
            if (t.deposit) {
                s.deposited = s.deposited.add(t.amount);
                s.deposits++;
            } else {
                s.withdrawn = s.withdrawn.add(t.amount);
            }
        }

        List<DayStat> list = new ArrayList<>(days.values());
        for (DayStat s : list) {
            boolean hasDeposits = s.deposited.signum() > 0;
            if (hasDeposits) {
                BigDecimal velocity = s.withdrawn.multiply(new BigDecimal("100"))
                        .divide(s.deposited, 2, RoundingMode.HALF_UP);
                s.turnover = comma(velocity);
                s.suspicious = s.withdrawn.compareTo(SUSPICIOUS_WITHDRAWAL) >= 0
                        || s.withdrawn.multiply(new BigDecimal("100"))
                                .compareTo(s.deposited.multiply(SUSPICIOUS_TURNOVER)) >= 0;
            } else {
                s.turnover = "N/A";
                s.suspicious = s.withdrawn.signum() > 0;
            }
        }
        list.sort(Comparator.comparing((DayStat s) -> s.date)
                .thenComparing(s -> s.suspicious ? 0 : 1)
                .thenComparing(s -> s.name));

        String[] header = { "AccountName", "Date", "TotalWithdrawalAmounts", "NumberOfDeposits",
                            "TotalDepositAmounts", "TurnoverVelocity(%)", "RiskFlagLevel" };
        List<String[]> out = new ArrayList<>();
        for (DayStat s : list) {
            out.add(new String[] { s.name, s.date.format(DATE_OUT), comma(s.withdrawn),
                    String.valueOf(s.deposits), comma(s.deposited), s.turnover,
                    s.suspicious ? "Suspicious" : "Normal" });
        }
        writeCsv(REPORT3_FILE, header, out);
        preview("Report 3: Suspicious Client Behavior", REPORT3_FILE, header, out);
    }

    static void report4(Dataset ds) {
        class Month {
            BigDecimal deposits = BigDecimal.ZERO;
            BigDecimal withdrawals = BigDecimal.ZERO;
            int count = 0;
            BigDecimal endBalance = BigDecimal.ZERO;
        }
        Map<YearMonth, Month> months = new TreeMap<>();
        for (Txn t : ds.txns) {
            Month m = months.computeIfAbsent(YearMonth.from(t.when), k -> new Month());
            if (t.deposit) {
                m.deposits = m.deposits.add(t.amount);
            } else {
                m.withdrawals = m.withdrawals.add(t.amount);
            }
            m.count++;
        }
        for (List<Txn> raw : ds.byAccount.values()) {
            List<Txn> list = sortedByTime(raw);
            BigDecimal balance = BigDecimal.ZERO;
            int idx = 0;
            for (Map.Entry<YearMonth, Month> e : months.entrySet()) {
                LocalDate end = e.getKey().atEndOfMonth();
                while (idx < list.size() && !list.get(idx).when.toLocalDate().isAfter(end)) {
                    balance = list.get(idx).balance;
                    idx++;
                }
                e.getValue().endBalance = e.getValue().endBalance.add(balance);
            }
        }

        String[] header = { "Month", "TotalDeposits", "TotalWithdrawals", "NetCashFlow",
                            "TransactionCount", "EndingTotalBalance" };
        List<String[]> out = new ArrayList<>();
        for (Map.Entry<YearMonth, Month> e : months.entrySet()) {
            Month m = e.getValue();
            out.add(new String[] { e.getKey().toString(), comma(m.deposits), comma(m.withdrawals),
                    comma(m.deposits.subtract(m.withdrawals)), String.valueOf(m.count),
                    comma(m.endBalance) });
        }
        writeCsv(REPORT4_FILE, header, out);
        preview("Report 4: Monthly Net Cash Flow", REPORT4_FILE, header, out);
    }

    static void writeSummary(Dataset ds) {
        BigDecimal deposits = BigDecimal.ZERO;
        BigDecimal withdrawals = BigDecimal.ZERO;
        BigDecimal balance = BigDecimal.ZERO;
        for (Txn t : ds.txns) {
            if (t.deposit) {
                deposits = deposits.add(t.amount);
            } else {
                withdrawals = withdrawals.add(t.amount);
            }
        }
        for (Long account : ds.byAccount.keySet()) {
            balance = balance.add(lastTxn(ds, account).balance);
        }
        String json = "{\"total_accounts\": " + ds.byAccount.size()
                + ", \"total_deposits\": " + money(deposits)
                + ", \"total_withdrawals\": " + money(withdrawals)
                + ", \"total_balance\": " + money(balance)
                + ", \"total_interest_expense\": " + money(lastTotalInterest) + "}";
        try {
            Files.write(Paths.get(SUMMARY_FILE), (json + "\n").getBytes(StandardCharsets.UTF_8));
        } catch (IOException e) {
            System.out.println("Could not write " + SUMMARY_FILE + ": " + e.getMessage());
        }
        System.out.println("Summary State (" + SUMMARY_FILE + "):");
        System.out.println(json);
    }

    static void generateAll(Dataset ds) {
        LocalDate asOf = referenceDate(ds);
        System.out.println("Generating reports (as of " + asOf.format(DATE_OUT) + ")...");
        System.out.println("Outputs saved to individual files...\n");
        report1(ds, asOf);
        report2(ds);
        report3(ds);
        report4(ds);
        writeSummary(ds);
    }

    static void generateReportsMenu() {
        while (true) {
            System.out.println("Generate Reports");
            System.out.println("[1] Load the file");
            System.out.println("[2] Generate Reports");
            System.out.println("[3] Back to Main Menu\n");
            int choice = readInt("Enter choice: ", 1, 3);
            System.out.println();

            if (choice == 1) {
                System.out.println("Processing dataset...");
                loaded = loadFile(true);
                System.out.println("(" + comma0(loaded.totalRows) + " rows loaded, "
                        + comma0(loaded.phpRows) + " filtered for PHP currency, "
                        + comma0(loaded.errorRows) + " rows with errors skipped)\n");
            } else if (choice == 2) {
                if (loaded == null || loaded.txns.isEmpty()) {
                    System.out.println("Please load the file first (option 1), and make sure it has data.\n");
                } else {
                    generateAll(loaded);
                    System.out.println();
                }
            } else {
                return;
            }
        }
    }

    static String comma0(int n) {
        return String.format(Locale.US, "%,d", n);
    }

    static void printMenu() {
        System.out.println("Select Transaction:");
        System.out.println("[1] Register Account");
        System.out.println("[2] Deposit Amount");
        System.out.println("[3] Withdraw Amount");
        System.out.println("[4] Currency Exchange");
        System.out.println("[5] Record Exchange Rates");
        System.out.println("[6] Show Interest Amount");
        System.out.println("[7] Generate Reports");
        System.out.println("[8] Exit\n");
    }

    public static void main(String[] args) {
        if (args.length > 0 && args[0].equals("--reports")) {
            Dataset ds = loadFile(true);
            System.out.println("(" + comma0(ds.totalRows) + " rows loaded, " + comma0(ds.phpRows)
                    + " filtered for PHP currency, " + comma0(ds.errorRows) + " rows with errors skipped)\n");
            if (ds.txns.isEmpty()) {
                System.out.println("No usable data in " + CSV_FILE + ".");
            } else {
                generateAll(ds);
            }
            return;
        }

        while (true) {
            printMenu();
            int choice = readInt("Choice: ", 1, 8);
            System.out.println();

            switch (choice) {
                case 1: register();             break;
                case 2: transact(true);         break;
                case 3: transact(false);        break;
                case 4: currencyExchange();     break;
                case 5: recordExchangeRates();  break;
                case 6: showInterest();         break;
                case 7: generateReportsMenu();  break;
                case 8:
                    System.out.println("Program will now exit!");
                    sc.close();
                    return;
            }
        }
    }
}