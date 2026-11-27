/*
********************
Last names: Borbe, Caibigan, Sering, Won
Language: Kotlin
Paradigm(s): Procedural
********************
 */
import java.io.File
import java.time.LocalDate
import java.time.LocalTime
import java.time.format.DateTimeFormatter

// Global Declarations
val file = File("bank_transactions.csv")
val dateFormat = DateTimeFormatter.ofPattern("dd/MM/yyyy")
val timeFormatInput = DateTimeFormatter.ofPattern("H:mm:ss")
val timeFormatOutput = DateTimeFormatter.ofPattern("HH:mm:ss")
var loadedTransactions: List<Transaction> = emptyList()

// To represent a valid transaction
data class Transaction(
    val accountName: String,
    val accountNo: String,
    val date: LocalDate,
    val time: LocalTime,
    val currency: String,
    val amount: Double,
    val type: String,
    val currBalance: Double
)

//To represent one row in report 1
data class Privilege(
    val accountName: String,
    val accountAge: Long,
    val currBalance: Double,
    val averageDailyBalance: Double,
    val tier: String
)

// To represent one row in report 2
data class Interest(
    val accountName: String,
    val currBalance: Double,
    val expectedInterest: Double
)

// To represent one row in report 3
data class Suspicious(
    val accountName: String,
    val date: LocalDate,
    val totalWithdrawalAmounts: Double,
    val numberOfDeposits: Int,
    val totalDepositAmounts: Double,
    val turnoverVelocity: Double,
    val riskFlagLevel: String
)

// To represent one row in report 4
data class NetCashFlow(
    val accountName: String,
    val totalDeposits: Double,
    val totalWithdrawals: Double,
    val netCashFlow: Double
)

// Breaks down and validate each transactions' fields and its values to ensure no NULL passes through
fun parseTransaction(row: String): Transaction? {
    return try {
        val columns = row.split(",")

        if (columns.size != 8) {
            return null
        }

        val accountName = columns[0].trim()
        val accountNo = columns[1].trim()
        val date = LocalDate.parse(columns[2].trim(), dateFormat)
        val time = LocalTime.parse(columns[3].trim(), timeFormatInput)
        val currency = columns[4].trim().uppercase()
        val amount = columns[5].trim().toDouble()
        val type = columns[6].trim().lowercase()
        val currBalance = columns[7].trim().toDouble()

        // Check required fields and valid values
        if (accountName.isBlank() || accountNo.isBlank() || currency.isBlank() || amount < 0 || currBalance < 0 || (type != "deposit" && type != "withdrawal")){
            return null
        }

        Transaction(accountName, accountNo, date, time, currency, amount, type, currBalance)
    } catch (e: Exception) {
        null
    }
}

// Loads the valid transactions in the csv file into a list
fun loadTransactions(): List<Transaction> {
    if (!file.exists()) {
        println("Error: CSV file not found!")
        return emptyList()
    }

    val lines = file.readLines()

    if (lines.isEmpty()) {
        println("CSV file is empty!")
        return emptyList()
    }

    val records = lines.drop(1)

    val validTransactions = mutableListOf<Transaction>()
    var invalidCount = 0

    for (record in records) {
        val transaction = parseTransaction(record)

        if (transaction != null) {
            validTransactions.add(transaction)
        } else {
            invalidCount++
        }
    }

    val phpTransactions = validTransactions.filter {
        it.currency == "PHP"
    }
    return phpTransactions
}

fun getCurrBalance(accountNumber: String, transactions: List<Transaction>): Double {
    var currentBalance = 0.0
    var latestDate = LocalDate.MIN
    var latestTime = LocalTime.MIN

    for (transaction in transactions) {
        if (transaction.accountNo == accountNumber) {
            if (transaction.date.isAfter(latestDate) ||
                (transaction.date == latestDate &&
                        transaction.time.isAfter(latestTime))) {

                latestDate = transaction.date
                latestTime = transaction.time
                currentBalance = transaction.currBalance
            }
        }
    }

    return currentBalance
}

fun saveTransaction(accountName: String, accountNumber: String, amount: Double, type: String, previousBalance: Double) {
    val currentDate = LocalDate.now().format(dateFormat)
    val currentTime = LocalTime.now().format(timeFormatOutput)

    val newBalance = if (type == "deposit") {
        previousBalance + amount
    } else {
        previousBalance - amount
    }

    val newRecord = "$accountName,$accountNumber,$currentDate,$currentTime,PHP,$amount,$type,$newBalance\n"
    file.appendText(newRecord)
}

fun register() {
    while(true) {
        println("\nRegister Account Name")
        print("Account First Name: ")
        val firstName = readln().trim()
        print("Account Last Name: ")
        val lastName = readln().trim()
        val accountName = "$firstName $lastName"

        if (firstName.isBlank() || lastName.isBlank()) {
            println("Invalid account name!")
            return
        }

        // Load existing valid transactions to find account numbers
        val allTransactions = if (file.exists()) {
            file.readLines().drop(1).mapNotNull {
                parseTransaction(it)
            }
        } else {
            println("CSV file not found!")
            return
        }

        // Checking for duplicate names
        val accountExists = allTransactions.any {
            it.accountName.equals(accountName, ignoreCase = true)
        }

        if (accountExists) {
            println("Account name already exists! Please enter a different name.")
            continue
        }

        // Finds the highest account number and sets the newly registered account to the next number
        var highestAccountNumber = 1092000000L
        for (transaction in allTransactions) {
            val number = transaction.accountNo.toLongOrNull()
            if (number != null && number > highestAccountNumber) {
                highestAccountNumber = number
            }
        }
        val newAccountNumber = (highestAccountNumber + 1).toString()

        print("Enter initial deposit (minimum PHP 5,000): ")
        val initialDeposit = readlnOrNull()?.toDoubleOrNull()

        if (initialDeposit == null || initialDeposit < 5000.00) {
            println("Initial deposit must be at least PHP 5,000.")
            return
        }

        // Save the initial deposit as the account's first transaction
        saveTransaction(accountName, newAccountNumber, initialDeposit, "deposit", 0.00)
        println("Account registered successfully!")

        print("\nRegister another account? (Y/N): ")
        val choice = readln()
        if(choice == "N" || choice == "n"){
            return;
        }
    }
}

// Deposit or withdraw money
fun processTransaction(type: String) {
    while(true) {
        val transactions = loadTransactions()

        println("\n${type.uppercase()} TRANSACTION")
        print("Account First Name: ")
        val firstName = readln().trim()
        print("Account Last Name: ")
        val lastName = readln().trim()
        val accountName = "$firstName $lastName"
        val accountTransactions = transactions.filter {
            it.accountName == accountName
        }

        if (accountTransactions.isEmpty()) {
            println("Account not found!")
            return
        }

        val accountNo = accountTransactions.first().accountNo
        val currentBalance = getCurrBalance(accountNo, transactions)
        println("Current Balance: ${"%.2f".format(currentBalance)}")
        println("Currency: PHP")
        print("\nEnter amount: ")
        val amount = readlnOrNull()?.toDoubleOrNull()

        if (amount == null || amount <= 0) {
            println("Invalid amount!")
            return
        }

        if (type == "withdrawal" && amount > currentBalance) {
            println("Insufficient balance!")
            return
        }

        saveTransaction(accountName, accountNo, amount, type, currentBalance)
        val newBalance = if (type == "deposit") {
            currentBalance + amount
        } else {
            currentBalance - amount
        }

        println("Updated Balance: ($newBalance)")
        print("\nProcess another $type? (Y/N): ")
        val choice = readln().trim()
        if(choice == "N" || choice == "n"){
            return;
        }
    }
}

fun generate(){
    while(true){
        println("\nGenerate Reports")
        println("[1] Load the file")
        println("[2] Generate Reports")
        println("[0] Exit")
        print("Enter choice: ")
        val choice = readln().toInt()
        when(choice) {
            1 -> {
                loadedTransactions = loadTransactions()
                if (loadedTransactions.isNotEmpty()) {
                    println(
                        "\nProcessing dataset... ${loadedTransactions.size} PHP transactions loaded successfully!"
                    )
                } else {
                    println("No transactions were loaded.")
                }
            }
            2 -> {
                if (loadedTransactions.isEmpty()) {
                    println("Please load the file first!")
                } else {
                    println("\nGenerating reports...")
                    println("Outputs saved to individual files...")

                    println("\nReport 1: Banking Privilege Tiers")
                    reportOne(loadedTransactions)

                    println("\nReport 2: Interest Expense Projection")
                    reportTwo(loadedTransactions)

                    println("\nReport 3: Suspicious Client Behavior")
                    reportThree(loadedTransactions)

                    println("\nReport 4: Net Cash Flow")
                    reportFour(loadedTransactions)

                    println("\nSummary State (summary.json):")
                    summary(loadedTransactions)
                }
            }
            0 -> return
            else -> println("Invalid choice!")
        }
    }
}

fun reportOne(transactions: List<Transaction>){

    // Getting previous calendar month
    val lastMonth = java.time.YearMonth.now().minusMonths(1)

    val startDate = lastMonth.atDay(1)
    val endDate = lastMonth.atEndOfMonth()
    val totalDays = lastMonth.lengthOfMonth()

    // Getting the account numbers to identify each client
    val accountNumbers = transactions.map {
        it.accountNo
    }.distinct()

    // Store here all accounts that matches the requirements
    val reportList = mutableListOf<Privilege>()

    for (accountNo in accountNumbers) {
        val accountTransactions = transactions.filter {
            it.accountNo == accountNo
        }.sortedWith(
            compareBy<Transaction> {
                it.date
            }.thenBy {
                it.time
            }
        )

        val accountName = accountTransactions.first().accountName
        val openingDate = accountTransactions.firstOrNull {
            it.type == "deposit"
        }?.date
        val latestDate = transactions.maxOf {
            it.date
        }

        // Calculate account age
        val accountAge = java.time.temporal.ChronoUnit.DAYS.between(openingDate, latestDate)

        val currentBalance = accountTransactions.last().currBalance
        var dailyBalance = 0.0
        for (transaction in accountTransactions) {
            if (transaction.date.isBefore(startDate)) {
                dailyBalance = transaction.currBalance
            }
        }

        // Calculate total end-of-day balances
        var totalBalance = 0.0
        var currentDate = startDate
        while (!currentDate.isAfter(endDate)) {

            // Finds the transactions made on this date
            val dailyTransactions = accountTransactions.filter {
                it.date == currentDate
            }
            if (dailyTransactions.isNotEmpty()) {
                dailyBalance = dailyTransactions.last().currBalance
            }
            totalBalance += dailyBalance
            currentDate = currentDate.plusDays(1)
        }

        // Calculate Average Daily Balance
        val averageDailyBalance = totalBalance / totalDays

        // Determining the privilege tier
        if (averageDailyBalance >= 100000.0) {
            val privilegeTier = when {
                averageDailyBalance >= 1000000.0 -> "Platinum"
                averageDailyBalance >= 500000.0 -> "Gold"
                else -> "Silver"
            }

            reportList.add(Privilege(accountName,accountAge,currentBalance,averageDailyBalance,privilegeTier))
        }
    }

    // Sort from highest to lowest Average Daily Balance
    val sortedReport = reportList.sortedByDescending {
        it.averageDailyBalance
    }

    // Display preview
    println("\nReport Month: $lastMonth")
    println(
        "%-25s %-12s %-18s %-22s %-12s".format(
            "AccountName",
            "AccountAge",
            "CurrentBalance",
            "AverageDailyBalance",
            "PrivilegeTier"
        )
    )

    for (account in sortedReport.take(2)) {
        println(
            "%-25s %-12d %-18.2f %-22.2f %-12s".format(
                account.accountName,
                account.accountAge,
                account.currBalance,
                account.averageDailyBalance,
                account.tier
            )
        )
    }

    // Export to CSV
    val outputFile = File("report1_banking_privilege_tiers.csv")
    outputFile.printWriter().use { writer ->
        writer.println("AccountName,AccountAge,CurrentBalance,AverageDailyBalance,PrivilegeTier")
        for (account in sortedReport) {
            val accountName = account.accountName.replace("\"", "\"\"")
            val currentBalance = "%.2f".format(java.util.Locale.US, account.currBalance)
            val averageBalance = "%.2f".format(java.util.Locale.US, account.averageDailyBalance)
            writer.println("\"$accountName\"," + "${account.accountAge}," + "$currentBalance," + "$averageBalance," + "${account.tier}")
        }
    }
    println("(Full table exported to report1_banking_privilege_tiers.csv)")
}

fun reportTwo(transactions: List<Transaction>){
    val annualInterestRate = 0.05
    val numberOfDays = 30

    // Store here all accounts that matches the requirements
    val reportList = mutableListOf<Interest>()

    val accounts = transactions.groupBy {
        it.accountNo
    }
    for ((accountNo, accountTransactions) in accounts) {
        // Sort transactions by date and time
        val sortedTransactions = accountTransactions.sortedWith(
            compareBy<Transaction> {
                it.date
            }.thenBy {
                it.time
            }
        )

        val latestTransaction = sortedTransactions.last()
        val currentBalance = latestTransaction.currBalance
        if (currentBalance >= 10000) {
            val dailyInterest = currentBalance * (annualInterestRate / 365)
            val expectedInterest = dailyInterest * numberOfDays
            reportList.add(Interest(accountName = latestTransaction.accountName, currBalance = currentBalance, expectedInterest = expectedInterest))
        }
    }

    // Sort by highest to lowest expected interest
    val sortedReport = reportList.sortedByDescending {
        it.expectedInterest
    }

    // Display preview
    println("%-25s %-18s %-16s".format("AccountName", "CurrentBalance", "ExpectedInterest"))
    for (account in sortedReport.take(2)) {
        println("%-25s %-18.2f %-16.2f".format(account.accountName, account.currBalance,account.expectedInterest))
    }

    // Export the complete report to CSV
    val outputFile = File("report2_interest_expense_projection.csv")
    outputFile.printWriter().use { writer ->
        writer.println("AccountName,CurrentBalance,ExpectedInterest")
        for (account in sortedReport) {
            val accountName = "\"${account.accountName.replace("\"", "\"\"")}\""
            val currentBalance = "%.2f".format(java.util.Locale.US, account.currBalance)
            val expectedInterest = "%.2f".format(java.util.Locale.US, account.expectedInterest)
            writer.println("$accountName,$currentBalance,$expectedInterest")
        }
    }
    println("(Full table exported to report2_interest_expense_projection.csv)")
}

fun reportThree(transactions: List<Transaction>){
    // Store here all accounts that matches the requirements
    val reportList = mutableListOf<Suspicious>()

    val groupedTransactions = transactions.groupBy {
        Pair(it.accountNo, it.date)
    }

    for ((key, dailyTransactions) in groupedTransactions) {
        val accountName = dailyTransactions.first().accountName

        val totalWithdrawals = dailyTransactions
            .filter { it.type == "withdrawal" }
            .sumOf { it.amount }

        val numberOfDeposits = dailyTransactions
            .count { it.type == "deposit" }

        val totalDeposits = dailyTransactions
            .filter { it.type == "deposit" }
            .sumOf { it.amount }

        // Calculate turnover velocity
        val turnoverVelocity = if (totalDeposits > 0) {
            (totalWithdrawals / totalDeposits) * 100
        } else if (totalWithdrawals > 0) {
            100.0
        } else {
            0.0
        }

        // Determining risk level
        val riskFlagLevel = if (totalWithdrawals >= 500000 || turnoverVelocity >= 90){
            "Suspicious"
        } else {
            "Normal"
        }

        reportList.add(Suspicious(accountName = accountName, date = key.second, totalWithdrawalAmounts = totalWithdrawals, numberOfDeposits = numberOfDeposits, totalDepositAmounts = totalDeposits, turnoverVelocity = turnoverVelocity, riskFlagLevel = riskFlagLevel))
    }

    // Sort by date ascending then suspicious before normal
    val sortedReport = reportList.sortedWith(
        compareBy<Suspicious> {
            it.date
        } .thenByDescending {
            if (it.riskFlagLevel == "Suspicious") {
                1 } else 0
        }
    )

    // Display preview
    println(
        "%-25s %-12s %-24s %-18s %-22s %-18s %-14s".format(
            "AccountName",
            "Date",
            "TotalWithdrawal",
            "NumberOfDeposits",
            "TotalDeposits",
            "TurnoverVelocity",
            "RiskFlagLevel"
        )
    )

    for (account in sortedReport.take(2)) {
        println(
            "%-25s %-12s %-24.2f %-18d %-22.2f %-18.2f %-14s".format(
                account.accountName,
                account.date.format(dateFormat),
                account.totalWithdrawalAmounts,
                account.numberOfDeposits,
                account.totalDepositAmounts,
                account.turnoverVelocity,
                account.riskFlagLevel
            )
        )
    }

    // Export to CSV
    val outputFile = File("report3_suspicious_client_behavior.csv")
    outputFile.printWriter().use { writer ->

        writer.println("AccountName,Date,TotalWithdrawalAmounts,NumberOfDeposits,TotalDepositAmounts,TurnoverVelocity,RiskFlagLevel")
        for (account in sortedReport) {
            val accountName = "\"${account.accountName.replace("\"", "\"\"")}\""
            val date = account.date.format(dateFormat)
            val totalWithdrawals = "%.2f".format(java.util.Locale.US, account.totalWithdrawalAmounts)
            val totalDeposits = "%.2f".format(java.util.Locale.US, account.totalDepositAmounts)
            val turnoverVelocity = "%.2f".format(java.util.Locale.US, account.turnoverVelocity)
            writer.println("$accountName,$date,$totalWithdrawals,${account.numberOfDeposits},$totalDeposits,$turnoverVelocity,${account.riskFlagLevel}")
        }
    }
    println("(Full table exported to report3_suspicious_client_behavior.csv)")
}

fun reportFour(transactions: List<Transaction>){

    // Store here all accounts that matches the requirements
    val reportList = mutableListOf<NetCashFlow>()
    val accounts = transactions.groupBy {
        it.accountNo
    }

    for ((accountNo, accountTransactions) in accounts) {
        val accountName = accountTransactions.first().accountName
        val totalDeposits = accountTransactions
            .filter { it.type == "deposit" }
            .sumOf { it.amount }
        val totalWithdrawals = accountTransactions
            .filter { it.type == "withdrawal" }
            .sumOf { it.amount }
        val netCashFlow = totalDeposits - totalWithdrawals
        reportList.add(NetCashFlow(accountName = accountName, totalDeposits = totalDeposits, totalWithdrawals = totalWithdrawals, netCashFlow = netCashFlow))
    }

    // Sort by net cash flow, highest to lowest
    val sortedReport = reportList.sortedByDescending {
        it.netCashFlow
    }

    // Display preview
    println("%-25s %-22s %-22s %-18s".format("AccountName", "TotalDeposits", "TotalWithdrawals", "NetCashFlow"))
    for (account in sortedReport.take(2)) {
        println("%-25s %-22.2f %-22.2f %-18.2f".format(account.accountName, account.totalDeposits, account.totalWithdrawals, account.netCashFlow))
    }

    // Export to CSV
    val outputFile = File("report4_net_cash_flow_per_customer.csv")
    outputFile.printWriter().use { writer ->
        writer.println("AccountName,TotalDeposits,TotalWithdrawals,NetCashFlow")
        for (account in sortedReport) {
            val accountName = "\"${account.accountName.replace("\"", "\"\"")}\""
            val totalDeposits = "%.2f".format(java.util.Locale.US, account.totalDeposits)
            val totalWithdrawals = "%.2f".format(java.util.Locale.US, account.totalWithdrawals)
            val netCashFlow = "%.2f".format(java.util.Locale.US, account.netCashFlow)
            writer.println( "$accountName,$totalDeposits,$totalWithdrawals,$netCashFlow")
        }
    }
    println("(Full table exported to report4_net_cash_flow_per_customer.csv)")
}

fun summary(transactions: List<Transaction>) {

    // Get every account
    val totalAccounts = transactions.map {
        it.accountNo
    }.distinct().size

    // Calculate total deposits & withdrawals
    val totalDeposits = transactions.filter {
        it.type == "deposit"
    }.sumOf {
        it.amount
    }

    val totalWithdrawals = transactions.filter {
         it.type == "withdrawal"
    }.sumOf {
         it.amount
    }

    // Group every transaction by account number
    val accounts = transactions.groupBy {
        it.accountNo
    }
    var totalBalance = 0.0
    var totalInterestExpense = 0.0

    for ((accountNo, accountTransactions) in accounts) {
        // Calculates total balance by getting the last transaction
        val latestTransaction = accountTransactions.sortedWith(compareBy<Transaction> {
            it.date
        }.thenBy {
            it.time
        }).last()
        val currentBalance = latestTransaction.currBalance
        totalBalance += currentBalance

        // Calculate expected interest for accounts with balance >= PHP 10,000
        if (currentBalance >= 10000) {
            val dailyInterest = currentBalance * (0.05 / 365)
            val expectedInterest = dailyInterest * 30
            totalInterestExpense += expectedInterest
        }
    }

    // Create summary
    val summaryContent = """
        {
            "total_accounts": $totalAccounts,
            "total_deposits": ${String.format(java.util.Locale.US, "%.2f", totalDeposits)},
            "total_withdrawals": ${String.format(java.util.Locale.US, "%.2f", totalWithdrawals)},
            "total_balance": ${String.format(java.util.Locale.US, "%.2f", totalBalance)},
            "total_interest_expense": ${String.format(java.util.Locale.US, "%.2f", totalInterestExpense)}
        }
    """.trimIndent()
    val outputFile = File("summary.json")
    outputFile.writeText(summaryContent)

    // Display summary
    println(summaryContent)
}

fun currExchange(){
    while(true){
        println("Foreign Current Exchange")
        println("Source Currency Options:")
        println("[1] Philippine Peso (PHP)")
        println("[2] United States Dollar (USD)")
        println("[3] Japanese Yen (JPY)")
        println("[4] British Pound Sterling (GBP)")
        println("[5] Euro (EUR)")
        println("[6] Chinese Yuan Renminni (CNY)")
        print("Source Currency: ")
        val srcCurr = readln().toInt()
        print("Source Amount: ")
        val srcAmt = readln().toDouble()
        println("\nExchanged Currency Options:")
        println("[1] Philippine Peso (PHP)")
        println("[2] United States Dollar (USD)")
        println("[3] Japanese Yen (JPY)")
        println("[4] British Pound Sterling (GBP)")
        println("[5] Euro (EUR)")
        println("[6] Chinese Yuan Renminni (CNY)")
        print("Exchange Currency: ");
        val exCurr = readln().toInt();

        if(exCurr == srcCurr){
            println("\nSource Currency can't be the same as Exchange Currency!\n");
            break;
        } else{
            var exAmt= 0.00;
            when(srcCurr){
                1 -> //PHP
                    when(exCurr){
                        2 -> exAmt = srcAmt * 0.016 //to USD
                        3 -> exAmt = srcAmt * 2.51 //to JPY
                        4 -> exAmt = srcAmt * 0.041 //to GBP
                        5 -> exAmt = srcAmt * 0.014 //to EUR
                        6 -> exAmt = srcAmt * 0.11 //to CNY
                    }
                2 -> //USD
                    when(exCurr){
                        1 -> exAmt = srcAmt * 62.0 //to PHP
                        3 -> exAmt = srcAmt * 158.24 //to JPY
                        4 -> exAmt = srcAmt * 0.75 //to GBP
                        5 -> exAmt = srcAmt * 0.89 //to EUR
                        6 -> exAmt = srcAmt * 6.69 //to CNY
                    }
                3 -> //JPY
                    when(exCurr){
                        1 -> exAmt = srcAmt * 0.40 //to PHP
                        2 -> exAmt = srcAmt * 0.0063 //to USD
                        4 -> exAmt = srcAmt * 0.0047 //to GBP
                        5 -> exAmt = srcAmt * 0.0056 //to EUR
                        6 -> exAmt = srcAmt * 0.0042 //to CNY
                    }
                4 -> //GBP
                    when(exCurr){
                        1 -> exAmt = srcAmt * 84.00 //to PHP
                        2 -> exAmt = srcAmt * 1.33 //to USD
                        3 -> exAmt = srcAmt * 210.91 //to JPY
                        5 -> exAmt = srcAmt * 1.19 //to EUR
                        6 -> exAmt = srcAmt * 8.92 //to CNY
                    }
                5 -> //EUR
                    when(exCurr){
                        1 -> exAmt = srcAmt * 72.00 //to PHP
                        2 -> exAmt = srcAmt * 1.12 //to USD
                        3 -> exAmt = srcAmt * 177.43 //to JPY
                        4 -> exAmt = srcAmt * 0.84 //to GBP
                        6 -> exAmt = srcAmt * 7.51 //to CNY
                    }
                6 -> //CNY
                    when(exCurr){
                        1 -> exAmt = srcAmt * 9.00 //to PHP
                        2 -> exAmt = srcAmt * 0.15 //to USD
                        3 -> exAmt = srcAmt * 23.65 //to JPY
                        4 -> exAmt = srcAmt * 0.11 //to GBP
                        5 -> exAmt = srcAmt * 0.13 //to EUR
                    }
            }
            println("Exchange Amount: $exAmt\n")
        }
        print("Convert another currency (Y/N): ")
        val choice = readln()
        if(choice == "N" || choice == "n"){
            break;
        }
    }
}

fun exchangeRates(){
    var rate = 0.00

    while(true){
        println("Record Exchange Rates\n")
        println("[1] Philippine Peso (PHP)")
        println("[2] United States Dollar (USD)")
        println("[3] Japanese Yen (JPY)")
        println("[4] British Pound Sterling (GBP)")
        println("[5] Euro (EUR)")
        println("[6] Chinese Yuan Renminni (CNY)\n")
        print("Select Foreign Currency: ")
        val foreign = readln().toInt()

        when (foreign) {
            1 -> rate = 1.00
            2 -> rate = 62.00
            3 -> rate = 0.40
            4 -> rate = 84.00
            5 -> rate = 72.00
            6 -> rate = 9.00
            else -> println("Please enter a number between 2-6!")
        }

        println("Exchange Rate: $rate\n")
        print("Back to the Main Menu (Y/N): ")
        val choice = readln()
        if(choice == "Y" || choice == "y"){
            break;
        }
    }
}

fun interestRates(){
    if (loadedTransactions.isEmpty()) {
        loadedTransactions = loadTransactions()
    }
    if (loadedTransactions.isEmpty()) {
        println("No transactions available. Please check the CSV file.")
        return
    }

    while (true) {
        println("\nShow Interest Amount")
        print("Enter Account Name (First Name Last Name): ")
        val name = readln().trim()
        val matchingAccounts = loadedTransactions
            .filter {
                it.accountName.equals(name, ignoreCase = true)
            }.groupBy {
                it.accountNo
            }

        if (matchingAccounts.isEmpty()) {
            println("\nAccount not found! Please check the name.")
            continue
        }

        val accountTransactions = matchingAccounts.values.first()
        val latestTransaction = accountTransactions.maxWithOrNull(
            compareBy<Transaction> { it.date }.thenBy { it.time }
        ) ?: continue
        var balance = latestTransaction.currBalance.toDouble()
        val interestRate = 0.05

        println("\nAccount Name: ${latestTransaction.accountName}")
        println("Current Balance: PHP ${"%,.2f".format(balance)}")
        println("Currency: PHP")
        println("Interest Rate: ${interestRate * 100}%")

        print("\nTotal Number of Days: ")
        val days = readln().toIntOrNull()
        if (days == null || days <= 0) {
            println("Invalid number of days! Please enter a positive integer.")
            continue
        }

        println("\nDay | Interest | Balance")
        println("----------------------------------------")
        for (i in 1..days) {
            val dailyInterest = balance * (interestRate / 365)
            balance += dailyInterest
            println("%-3d | %-12.2f | %.2f".format(i, dailyInterest, balance))
        }

        print("\nBack to the Main Menu (Y/N): ");
        val choice = readln();
        if(choice == "Y" || choice == "y"){
            break;
        }
    }
}

fun main() {
    if (!file.exists()) {
        println("Error: file not found!")
        return
    }

    while (true) {
        println("Select Transaction:")
        println("[1] Register Account Name")
        println("[2] Deposit Amount")
        println("[3] Withdraw Amount")
        println("[4] Currency Exchange")
        println("[5] Record Exchange Rates")
        println("[6] Show Interest Amount")
        println("[7] Generate Reports")
        println("[0] Exit")
        print("Choice: ")
        val choice = readln().toInt()
        when (choice) {
            1 -> register()
            2 -> processTransaction("deposit")
            3 -> processTransaction("withdrawal")
            4 -> currExchange()
            5 -> exchangeRates()
            6 -> interestRates()
            7 -> generate()
            0 -> {
                print("Program will now exit!")
                return
            }
            else -> println("Please enter a number between 1-7!\n")
        }
    }
}