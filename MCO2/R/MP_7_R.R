# ********************
# Last names: Borbe, Caibigan, Sering, Won
# Language: R
# Paradigm(s): Functional
# ********************


#=======================
# SYSTEM INITIALIZATION
#=======================

mainMenu <- TRUE

minInitialDeposit <- 5000
annualInterestRate <- 0.05

currencyCodes <- c("PHP", "USD", "JPY", "GBP", "EUR", "CNY")

exchangeRates <- c(
  PHP = 1,
  USD = NA,
  JPY = NA,
  GBP = NA,
  EUR = NA,
  CNY = NA
)

inputFile <- "bank_transactions.csv"

outputDir <- "output"

if (!dir.exists(outputDir)){
  dir.create(outputDir)
}


#============
# STRUCTURES
#============

# to store all registered bank accounts
accounts <- data.frame(
  accountName = character(),
  accountNumber = character(),
  dateOpened = as.Date(character()),
  currentBalance = numeric(),
  
  # to avoid auto transition to categorical variable
  stringsAsFactors = FALSE
)


# to store all banking transactions
transactions <- data.frame(
  account_name = character(),
  account_number = character(),
  date = character(),
  time = character(),
  currency = character(),
  amount = numeric(),
  type = character(),
  current_balance = numeric(),
  stringsAsFactors = FALSE
)


# to store raw and cleaned version of CSV data
bankData <- NULL
cleanData <- NULL

# to store each generated reports
report1 <- NULL
report2 <- NULL
report3 <- NULL
report4 <- NULL


#========================
# VALIDATION OF THE DATA
#========================

# Check if the csv file exists
if (!file.exists(inputFile)){
  stop("ERROR: 'bank_transactions.csv' file not found...")
}

bankData <- read.csv(
  inputFile,
  stringsAsFactors = FALSE,
  colClasses = c(account_number = "character")
)


requiredColumns <- c(
  "account_name",
  "account_number",
  "date",
  "time",
  "currency",
  "amount",
  "type",
  "current_balance"
)

# Verifies that all columns exists
if (!all(requiredColumns %in% names(bankData))){
  stop("ERROR: columns in csv file doesn't match the required structure...")
}

# Records the number of rows in the original csv file
totalRows <- nrow(bankData)


#==================================
# DATA CLEANING AND INITIALIZATION
#==================================


# Normalize text columns
bankData$account_name <- trimws(as.character(bankData$account_name))
bankData$account_number <- trimws(as.character(bankData$account_number))
bankData$currency <- toupper(trimws(as.character(bankData$currency)))
bankData$type <- tolower(trimws(as.character(bankData$type)))


# Avoiding text combination on numeric
numericAmounts <- suppressWarnings(as.numeric(bankData$amount))
numericBalances <- suppressWarnings(as.numeric(bankData$current_balance))


# Parse dates and times
parsedDates <- as.Date(bankData$date, format = "%d/%m/%Y")
parsedTimes <- strptime(bankData$time, format = "%H:%M:%S")


# Validating records, to prevent invalid inputs in the system
validRows <- (
  !is.na(bankData$account_name) &
    bankData$account_name != "" &
    !is.na(bankData$account_number) &
    grepl("^[0-9]{10}$", bankData$account_number) &
    !is.na(parsedDates) &
    !is.na(parsedTimes) &
    !is.na(numericAmounts) &
    is.finite(numericAmounts) &
    numericAmounts >= 0 &
    !is.na(numericBalances) &
    is.finite(numericBalances) &
    numericBalances >= 0 &
    bankData$type %in% c("deposit", "withdrawal") &
    !is.na(bankData$currency) &
    bankData$currency != ""
)


cat("Invalid rows detected:", sum(!validRows), "\n")


# Filtering php currency only for cleaned transaction dataset
phpRows <- validRows & bankData$currency == "PHP"


cat("Valid PHP transactions:", sum(phpRows), "\n")
cat("Non-PHP transactions excluded:", sum(validRows & bankData$currency != "PHP"), "\n")


# Create cleaned transaction dataset
cleanData <- data.frame(
  account_name = bankData$account_name[phpRows],
  account_number = bankData$account_number[phpRows],
  date = parsedDates[phpRows],
  time = bankData$time[phpRows],
  currency = bankData$currency[phpRows],
  amount = numericAmounts[phpRows],
  type = bankData$type[phpRows],
  current_balance = numericBalances[phpRows],
  stringsAsFactors = FALSE
)


# Remove any records with invalid parsed dates or times
validCleanRows <- !is.na(cleanData$date) &
  !is.na(strptime(cleanData$time, "%H:%M:%S"))

cleanData <- cleanData[validCleanRows, ]


# Sort transactions chronologically
cleanData <- cleanData[
  order(cleanData$date, cleanData$time),
]

rownames(cleanData) <- NULL


# Initialization transaction records
transactions <- cleanData

# Reconstruct accounts using their latest transaction
if (nrow(cleanData) > 0) {
  
  # Get the latest transaction of every account
  latestAccounts <- cleanData[
    !duplicated(cleanData$account_number, fromLast = TRUE),
  ]
  
  # Get the earliest recorded transaction date of every account
  openingDates <- aggregate(
    date ~ account_number,
    data = cleanData,
    FUN = min
  )
  
  accounts <- data.frame(
    accountName = latestAccounts$account_name,
    accountNumber = latestAccounts$account_number,
    dateOpened = openingDates$date[
      match(latestAccounts$account_number, openingDates$account_number)
    ],
    currentBalance = latestAccounts$current_balance,
    stringsAsFactors = FALSE
  )
  
  rownames(accounts) <- NULL
}

cat("Existing accounts loaded:", nrow(accounts), "\n")
cat("Cleaned transactions loaded:", nrow(cleanData), "\n")

#================
# BANK FUNCTIONS
#================

#-------------------------------------
# Function 1: Generate Account Number
#-------------------------------------

generate_account_number <- function() {
  
  # Gathering all existing account number
  existingNumbers <- c(
    bankData$account_number,
    accounts$accountNumber
  )
  
  # removing null and empty values
  existingNumbers <- existingNumbers[
    !is.na(existingNumbers) & existingNumbers != ""
  ]
  
  # transforming data type of account number to numeric
  numericNumbers <- suppressWarnings(
    as.numeric(existingNumbers)
  )
  
  # removes invalid values of account number
  numericNumbers <- numericNumbers[
    is.finite(numericNumbers)
  ]
  
  # if there is no account numbers existing, return 1000000000 as account number
  # if there is an existing account numbers, return the highest account number value + 1 as acc num
  if(length(numericNumbers) == 0){
    nextNumber <- 1000000000
  } else{
    nextNumber <- max(numericNumbers) + 1
  }
  
  # Limiting the size to 10-digits
  if(nextNumber > 9999999999){
    stop("ERROR: No more available 10-digit account numbers.")
  }
  
  # returns the generated 10-digit account number
  return(sprintf("%010.0f", nextNumber))
}


#------------------------------------
# Function 2: Save Updated Bank Data
#------------------------------------

save_bank_data <- function(){
  write.csv(bankData, inputFile, row.names = FALSE, na = "")
}


#--------------------------------
# Function 3: Record Transaction
#--------------------------------

record_transaction <- function(
    accountName,
    accountNumber,
    transactionType,
    amount,
    previousBalance
) {
  
  if(!is.finite(amount) || amount <= 0){
    stop("Transaction amount must be greater than zero")
  }
  
  if(transactionType == "withdrawal" && amount > previousBalance){
    stop("Insufficient account balance.")
  }
  
  if(!transactionType %in% c("deposit", "withdrawal")){
    stop("Invalid transaction type.")
  }
  
  # if the transaction is deposit
  if(transactionType == "deposit"){
    newBalance <- previousBalance + amount
  } else {
    
    # if the transaction is withdrawal
    newBalance <- previousBalance - amount
  }
  
  # Creates a transaction
  newTransaction <- data.frame(
    account_name = accountName,
    account_number = accountNumber,
    date = format(Sys.Date(), "%d/%m/%Y"),
    time = format(Sys.time(), "%H:%M:%S"),
    currency = "PHP",
    amount = amount,
    type = transactionType,
    current_balance = newBalance,
    stringsAsFactors = FALSE
  )
  
  # Appends the new transaction to the dataset 
  bankData <<- rbind(bankData, newTransaction)
  
  # updates cleaned version of transaction records
  cleanedTransaction <- data.frame(
    account_name = accountName,
    account_number = accountNumber,
    date = as.Date(newTransaction$date, format = "%d/%m/%Y"),
    time = newTransaction$time,
    currency = "PHP",
    amount = amount,
    type = transactionType,
    current_balance = newBalance,
    stringsAsFactors = FALSE
  )
  
  cleanData <<- rbind(cleanData, cleanedTransaction)
  transactions <<- rbind(transactions, cleanedTransaction)
  
  # Updates account balance
  accountIndex <- which(
    accounts$accountNumber == accountNumber
  )
  
  if(length(accountIndex) != 1){
    stop("ERROR: Account not found or duplicate account number.")
  }
  
  accounts$currentBalance[accountIndex] <<- newBalance
  
  # saves updated dataset
  save_bank_data()
  
  return(newBalance)
}


#------------------------------
# Function 4: Register Account
#------------------------------

register_account <- function(){
  
  cat("\n========== REGISTER ACCOUNT ==========\n")
  
  # Receives account name, trimws() will remove unnecessary white space
  accountName <- trimws(
    readline("Enter first name and last name: ")
  )
  
  # Determine whether the user entered an empty string
  # Determine whether the user entered two chunk of names (first and last)
  if(accountName == "" || length(strsplit(accountName, "\\s+")[[1]]) < 2){
    cat("ERROR: Please enter a first and last name.\n")
    return(invisible(NULL))
  }
  
  # Receives Initial Deposit Value
  initialDeposit <- suppressWarnings(
    as.numeric(readline("Enter initial deposit: "))
  )
  
  # Determine whether the entered initial deposit is above minimum requirement.
  if(!is.finite(initialDeposit) || initialDeposit < minInitialDeposit){
    cat("ERROR: Minimum initial deposit is PHP 5,000.00\n")
    return(invisible(NULL))
  }
  
  # Generate Account Number for the new Account
  accountNumber <- generate_account_number()
  
  # Save informations of the new account to newAccount data frame
  newAccount <- data.frame(
    accountName = accountName,
    accountNumber = accountNumber,
    dateOpened = Sys.Date(),
    currentBalance = initialDeposit,
    stringsAsFactors = FALSE
  )
  
  # Add the new account to the account list
  accounts <<- rbind(accounts, newAccount)
  
  # Records the initial deposit in the transaction list
  newBalance <- record_transaction(
    accountName,
    accountNumber,
    "deposit",
    initialDeposit,
    0
  )
  
  cat("\nAccount registered successfully!\n")
  cat("Account Name:", accountName, "\n")
  cat("Account Number:", accountNumber, "\n")
  cat("Initial Deposit:", initialDeposit, "\n")
  cat("Current Balance: PHP", sprintf("%.2f", newBalance), "\n")
}


#----------------------------
# Function 5: Deposit Amount
#----------------------------

deposit_amount <- function(){
  
  cat("\n========== DEPOSIT AMOUNT ==========\n")
  
  # Receives Account Number from the User
  accountNumber <- trimws(
    readline("Enter account number: ")
  )
  
  # Determine the index of the account, using account number
  accountIndex <- which(
    accounts$accountNumber == accountNumber
  )
  
  # if the account number is not found in the dataset
  if(length(accountIndex) != 1){
    cat("ERROR: Account not found.\n")
    return(invisible(NULL))
  }
  
  # Receives Deposit amount from the User
  amount <- suppressWarnings(
    as.numeric(readline("Enter deposit amount: "))
  )
  
  # Determine if the given deposit amount is invalid
  if(!is.finite(amount) || amount <= 0){
    cat("ERROR: Enter a valid positive amount.\n")
    return(invisible(NULL))
  }
  
  accountName <- accounts$accountName[accountIndex]
  previousBalance <- accounts$currentBalance[accountIndex]
  
  newBalance <- record_transaction(
    accountName,
    accountNumber,
    "deposit",
    amount,
    previousBalance
  )
  
  cat("\nDeposit successful!\n")
  cat("Updated Balance: PHP", sprintf("%.2f", newBalance), "\n")
}


#-----------------------------
# Function 6: Withdraw Amount
#-----------------------------

withdraw_amount <- function() {
  
  cat("\n========== WITHDRAW AMOUNT ==========\n")
  
  accountNumber <- trimws(
    readline("Enter account number: ")
  )
  
  accountIndex <- which(
    accounts$accountNumber == accountNumber
  )
  
  if(length(accountIndex) != 1) {
    cat("ERROR: Account not found.\n")
    return(invisible(NULL))
  }
  
  amount <- suppressWarnings(
    as.numeric(readline("Enter withdrawal amount: "))
  )
  
  if(!is.finite(amount) || amount <= 0) {
    cat("ERROR: Enter a valid positive amount.\n")
    return(invisible(NULL))
  }
  
  accountName <- accounts$accountName[accountIndex]
  previousBalance <- accounts$currentBalance[accountIndex]
  
  if(amount > previousBalance){
    cat("ERROR: Insufficient account balance.\n")
    return(invisible(NULL))
  }
  
  newBalance <- record_transaction(
    accountName,
    accountNumber,
    "withdrawal",
    amount,
    previousBalance
  )
  
  cat("\nWithdrawal successful!\n")
  cat("Updated Balance: PHP",
      sprintf("%.2f", newBalance), "\n")
}


#===================
# CURRENCY EXCHANGE
#===================


#-----------------------------------
# Function 1: Record Exchange Rates
#-----------------------------------

record_exchange_rates <- function(){
  
  cat("\n========== RECORD EXCHANGE RATES ==========")
  
  for (currency in currencyCodes) {
    
    if(currency == "PHP"){
      next
    }
    
    repeat{
      
      # receives exchange rate from the user
      rate <- suppressWarnings(
        as.numeric(readline(paste("Enter PHP exchange rate for", currency, ": ")))
      )
      
      
      # determine if the rate is valid
      if(is.finite(rate) && rate > 0){
        exchangeRates[currency] <<- rate
        break
      }
      
      cat("ERROR: Enter a valid positive exchange rate.\n")
    }
  }
  
  print(exchangeRates)
}

#-------------------------------
# Function 2: Currency Exchange
#-------------------------------

currency_exchange <- function(){
  
  cat("\n========== CURRENCY EXCHANGE =========\n")
  
  # Receive source currency from the user
  # Toupper function upper case the input of the user "php" -> "PHP"
  sourceCurrency <- toupper(
    trimws(readline("Enter source currency: "))
  )
  
  # Receives target currency from the user
  targetCurrency <- toupper(
    trimws(readline("Enter target currency: "))
  )
  
  # If the source or target currency not found in currency codes...
  if(!sourceCurrency %in% currencyCodes || !targetCurrency %in% currencyCodes){
    
    cat("ERROR: Unsupported currency. \n")
    return(invisible(NULL))
  }
  
  # if the exchange rate of source or target is not recorded...
  if(is.na(exchangeRates[sourceCurrency]) || is.na(exchangeRates[targetCurrency])){
    
    cat("ERROR: Exchange rate not recorded.\n")
    return(invisible(NULL))
  }
  
  # Receives the amount to convert from the User
  amount <- suppressWarnings(
    as.numeric(readline("Enter amount to convert: "))
  )
  
  if (!is.finite(amount) || amount <= 0){
    
    cat("ERROR: Enter a valid positive amount.\n")
    return(invisible(NULL))
  }
  
  # source currency to php
  phpAmount <- amount * exchangeRates[sourceCurrency]
  
  # php to target currency
  convertedAmount <- phpAmount / exchangeRates[targetCurrency]
  
  cat("\n========== CURRENCY EXCHANGE RESULT ==========\n")
  
  cat("Original Amount:", sprintf("%.2f", amount), sourceCurrency, "\n")
  
  cat("Converted Amount:", sprintf("%.2f", convertedAmount), targetCurrency, "\n")
}


#======================
# INTEREST CALCULATION
#======================

#-----------------------------------------------
# Function 1: Calculate Daily Compound Interest
#-----------------------------------------------

calculate_daily_interest <- function(startingBalance, numberOfDays){
  
  # Determine if the starting balance is sufficient
  if(!is.numeric(startingBalance) || length(startingBalance) != 1 ||
     !is.finite(startingBalance) || startingBalance < 0){
    
    stop("Insufficient Starting Balance.")
  }
  
  #Determine if the number of days is valid
  if(!is.numeric(numberOfDays) || length(numberOfDays) != 1 ||
     !is.finite(numberOfDays) || numberOfDays < 1 ||
     numberOfDays != floor(numberOfDays)){
    
    stop("Number of days must be a positive whole number")
  }
  
  # Initialization
  currentBalance <- startingBalance
  
  # Stores daily interest records
  interestRecords <- data.frame(
    Day = integer(),
    OpeningBalance = numeric(),
    DailyInterest = numeric(),
    ClosingBalance = numeric()
  )
  
  
  # Calculates interest
  for(day in 1:numberOfDays){
    
    openingBalance <- currentBalance
    
    dailyInterest <- openingBalance * (annualInterestRate / 365)
    
    currentBalance <- openingBalance + dailyInterest
    
    # Stores results
    interestRecords <- rbind(
      interestRecords, data.frame(
        Day = day,
        OpeningBalance = openingBalance,
        DailyInterest = dailyInterest,
        ClosingBalance = currentBalance
      )
    )
  }
  
  return(interestRecords)
}


#----------------------------------
# Function 2: Show Interest Amount
#----------------------------------

show_interest_amount <- function(){
  
  cat("\n========== SHOW INTEREST AMOUNT ==========\n")
  
  # Receives account number from the user
  accountNumber <- trimws(readline("Enter account number: "))
  
  accountIndex <- which(accounts$accountNumber == accountNumber)
  
  if (length(accountIndex) != 1){
    cat("ERROR: Account not found.\n")
    return(invisible(NULL))
  }
  
  currentBalance <- accounts$currentBalance[accountIndex]
  
  # Receives number of days to calculate interest
  numberOfDays <- suppressWarnings(
    as.numeric(readline("Enter number of days: "))
  )
  
  # Determine if the number of days are valid
  if(length(numberOfDays) != 1 || !is.finite(numberOfDays) ||
     numberOfDays < 1 || numberOfDays != floor(numberOfDays)){
    
    cat("ERROR: Enter a valid positive whole number of days.\n")
    return(invisible(NULL))
  }
  
  # Calculates daily interest using interestRecords()
  interestRecords <- calculate_daily_interest(currentBalance, numberOfDays)
  
  cat("\n========== DAILY INTEREST REPORT ==========\n")
  
  for(i in seq_len(nrow(interestRecords))){
    
    cat(
      "Day", interestRecords$Day[i], "| Interest: PHP",
      sprintf("%.2f", interestRecords$DailyInterest[i]),
      "| Balance: PHP", sprintf("%.2f", interestRecords$ClosingBalance[i]),
      "\n")
  }
  
  totalInterest <- sum(interestRecords$DailyInterest)

  finalBalance <- tail(interestRecords$ClosingBalance, 1)
  
  cat("\nTotal Interest: PHP", sprintf("%.2f", totalInterest), "\n")
  
  cat("Projected Balance: PHP", sprintf("%.2f", finalBalance), "\n")
}

#-------------------------------------------
# Function 3: 30-Day Projection Calculation
#-------------------------------------------

## For Report 2

calculate_interest_projection <- function(currentBalance){
  
  interestRecords <- calculate_daily_interest(currentBalance, 30)
  
  expectedInterest <- sum(interestRecords$DailyInterest)
  
  return(expectedInterest)
}


#===================================
# REPORT 1: BANKING PRIVILEGE TIERS
#===================================

generate_report1 <- function(){
  
  cat("\nGenerating Banking Privilege Tiers...\n")
  
  # Identify the previous calendar month
  monthEnd <- as.Date(format(Sys.Date(), "%Y-%m-01")) - 1
  monthStart <- as.Date(format(monthEnd, "%Y-%m-01"))
  
  daysInMonth <- as.integer(monthEnd - monthStart + 1)
  
  report1 <- data.frame(
    AccountName = character(),
    AccountNumber = character(),
    AccountAge = integer(),
    CurrentBalance = numeric(),
    AverageDailyBalance = numeric(),
    PrivilegeTier = character(),
    stringsAsFactors = FALSE
  )
  
  # Loop to process each accounts
  for(i in seq_len(nrow(accounts))){
    
    accountNumber <- accounts$accountNumber[i]
    
    # Gathers transactions up to the end of the previous month
    accountTransactions <- cleanData[
      cleanData$account_number == accountNumber & cleanData$date <= monthEnd,
    ]
    
    accountTransactions <- accountTransactions[
      order(accountTransactions$date, accountTransactions$time),
    ]    
    
    
    dailyBalances <- numeric(daysInMonth)
    
    
    for (day in seq_len(daysInMonth)) {
      
      currentDate <- monthStart + day - 1
      
      dailyTransactions <- accountTransactions[
        accountTransactions$date <= currentDate,
      ]
      
      if (nrow(dailyTransactions) > 0) {
        
        latestTransaction <- nrow(dailyTransactions)
        
        dailyBalances[day] <-
          dailyTransactions$current_balance[latestTransaction]
        
      } else {
        
        dailyBalances[day] <- 0
      }
    }
    
    # Calculates Average Daily Balance
    averageDailyBalance <- mean(dailyBalances)
    
    # Minimum requirement
    if(averageDailyBalance >= 100000){
      
      # Assigning Tiers
      if(averageDailyBalance >= 1000000){
        
        privilegeTier <- "Platinum"
        
      } else if (averageDailyBalance >= 500000){
        
        privilegeTier <- "Gold"
        
      } else{
        
        privilegeTier <- "Silver"
      }
      
      
      # Calculate Account Age when the open date exists
      if(is.na(accounts$dateOpened[i])){
        
        accountAge <- NA_integer_
        
      } else{
        
        accountAge <- as.integer(Sys.Date() - accounts$dateOpened[i])
      }
    
      # Saves the information into report1
      report1 <- rbind(report1, data.frame(
        AccountName = accounts$accountName[i],
        AccountNumber = accountNumber,
        AccountAge = accountAge,
        CurrentBalance = accounts$currentBalance[i],
        AverageDailyBalance = averageDailyBalance,
        PrivilegeTier = privilegeTier,
        stringsAsFactors = FALSE
      ))
    } 
  }
  
  # Sorts Average Daily Balance from highest to lowest
  report1 <- report1[order(-report1$AverageDailyBalance),]
  
  exportReport <- report1
  
  # Exports the report into a csv file
  exportReport$CurrentBalance <- sprintf("%.2f", exportReport$CurrentBalance)
  
  exportReport$AverageDailyBalance <- sprintf("%.2f", exportReport$AverageDailyBalance)
  
  outputFile <- file.path(outputDir, "report1_banking_privilege_tiers.csv")
  
  write.csv(
    exportReport,
    outputFile,
    row.names = FALSE,
    na = ""
    )
  
  cat("\nReport 1 completed!\n")
  cat("Accounts qualifying:", nrow(report1), "\n")
  cat("CSV saved to:", outputFile, "\n")
  
  print(head(report1, 2))
  
  return(report1)
}


#=======================================
# REPORT 2: INTEREST EXPENSE PROJECTION
#=======================================

generate_report2 <- function(){
  
  cat("\nGenerating Interest Expense Projection...\n")
  
  # Sorting out accounts with at least PHP 10,000
  eligibleAccounts <- accounts[accounts$currentBalance >= 10000 &
                                 !is.na(accounts$currentBalance),]
  
  report2<- data.frame(
    AccountName= character(),
    AccountNumber = character(),
    CurrentBalance = numeric(),
    ExpectedInterest = numeric(),
    stringsAsFactors = FALSE
  )
  
  
  # Calculates projected interest for each accounts
  for (i in seq_len(nrow(eligibleAccounts))) {
    
    currentBalance <- eligibleAccounts$currentBalance[i]
    
    expectedInterest <- calculate_interest_projection(
      currentBalance
    )
    
    report2 <- rbind(report2, data.frame(
        AccountName = eligibleAccounts$accountName[i],
        AccountNumber = eligibleAccounts$accountNumber[i],
        CurrentBalance = currentBalance,
        ExpectedInterest = expectedInterest,
        stringsAsFactors = FALSE
      )
    )
  }
  
  # Sorts Expected Interest from Highest to Lowest
  report2 <- report2[order(-report2$ExpectedInterest),]
  
  
  # Exports the report in a csv file
  exportReport <- report2
  
  exportReport$CurrentBalance <- sprintf("%.2f", exportReport$CurrentBalance)
  
  exportReport$ExpectedInterest <- sprintf("%.2f", exportReport$ExpectedInterest)
  
  outputFile <- file.path(outputDir, "report2_interest_expense_projection.csv")
  
  write.csv(
    exportReport,
    outputFile,
    row.names = FALSE
  )
  
  cat("\nReport 2 completed!\n")
  cat("Eligible accounts:", nrow(report2), "\n")
  cat("CSV saved to:", outputFile, "\n")
  
  print(head(report2, 2))
  
  return(report2)
}


#=======================================
# REPORT 3 - SUSPICIOUS CLIENT BEHAVIOR
#=======================================

generate_report3 <- function() {
  
  cat("\nGenerating Report 3: Suspicious Client Behavior...\n")
  
  # Exit the function if there is no cleaned transaction data
  if (is.null(cleanData) || nrow(cleanData) == 0) {
    
    cat("No transaction data available.\n")
    return(invisible(NULL))
  }
  
  # Identify every unique account and transaction date
  accountDays <- unique(cleanData[, c("account_number", "date")])
  
  report3 <- data.frame(
    AccountName = character(),
    Date = as.Date(character()),
    TotalWithdrawalAmounts = numeric(),
    NumberOfDeposits = integer(),
    TotalDepositAmounts = numeric(),
    TurnoverVelocity = numeric(),
    RiskFlagLevel = character(),
    stringsAsFactors = FALSE
  )
  
  # Calculate daily transaction totals of each accounts
  for (i in seq_len(nrow(accountDays))) {
    
    accountNumber <- accountDays$account_number[i]
    transactionDate <- accountDays$date[i]
    
    dailyTransactions <- cleanData[
      cleanData$account_number == accountNumber &
      cleanData$date == transactionDate,]
    
    totalWithdrawals <- sum(
      dailyTransactions$amount[dailyTransactions$type == "withdrawal"],
      na.rm = TRUE
    )
    
    depositTransactions <- dailyTransactions[
      dailyTransactions$type == "deposit",
    ]
    
    numberOfDeposits <- nrow(depositTransactions)
    
    totalDeposits <- sum(depositTransactions$amount, na.rm = TRUE)
    
    # Calculate turnover velocity
    if (totalDeposits == 0) {
      
      turnoverVelocity <- NA_real_
      
    } else {
      
      turnoverVelocity <- (totalWithdrawals / totalDeposits) * 100
      
    }
    
    # Determine risk level
    if (totalWithdrawals >= 500000 ||
        (!is.na(turnoverVelocity) && turnoverVelocity >= 90)){
      
      riskLevel <- "Suspicious"
      
    } else {
      
      riskLevel <- "Normal"
      
    }
    
    accountName <- dailyTransactions$account_name[1]
    
    # Add the result to the report
    report3 <- rbind(report3, data.frame(
        AccountName = accountName,
        Date = transactionDate,
        TotalWithdrawalAmounts = totalWithdrawals,
        NumberOfDeposits = numberOfDeposits,
        TotalDepositAmounts = totalDeposits,
        TurnoverVelocity = turnoverVelocity,
        RiskFlagLevel = riskLevel,
        stringsAsFactors = FALSE
      )
    )
  }
  
  # Sort date in ascending while risk level in descending
  report3 <- report3[order(report3$Date,
                           -match(report3$RiskFlagLevel,
                                  c("Normal", "Suspicious")
                                  )
                           ),
                     ]
  
  # Keep the original report data numeric
  report3$TotalWithdrawalAmounts <- round(report3$TotalWithdrawalAmounts, 2)
  
  report3$TotalDepositAmounts <- round(report3$TotalDepositAmounts, 2)
  
  report3$TurnoverVelocity <- round(report3$TurnoverVelocity, 2)
  
  # Preparing the report for export
  exportReport3 <- report3
  
  exportReport3$TotalWithdrawalAmounts <- formatC(
    report3$TotalWithdrawalAmounts,
    format = "f", digits = 2, big.mark = ","
  )
  
  exportReport3$TotalDepositAmounts <- formatC(
    report3$TotalDepositAmounts,
    format = "f", digits = 2, big.mark = ","
  )
  
  exportReport3$TurnoverVelocity <- ifelse(
    is.na(report3$TurnoverVelocity),
    "N/A",
    paste0(
      formatC(
        report3$TurnoverVelocity,
        format = "f", digits = 2, big.mark = ","
      ),"%"
    )
  )
  
  # Exporting the report into csv file
  write.csv(
    exportReport3,
    file.path(outputDir, "report3_suspicious_behavior.csv"),
    row.names = FALSE,
    na = ""
  )
  
  cat("Report 3 generated successfully!\n")
  cat("Saved to: output/report3_suspicious_behavior.csv\n")
  
  return(report3)
}


# ===========================================
# REPORT 4 - TOP 10 RICHEST CUSTOMERS
# ===========================================

generate_report4 <- function() {
  
  cat("\nGenerating Report 4: Top 10 Richest Customers...\n")
  
  # Check if transaction data is available
  if (is.null(cleanData) || nrow(cleanData) == 0) {
    cat("No transaction data available.\n")
    return(invisible(NULL))
  }
  
  # Sorting out transactions chronologically per account
  orderedData <- cleanData[
    order(
      cleanData$account_number,
      cleanData$date,
      cleanData$time,
      seq_len(nrow(cleanData))
    ),
  ]
  
  # Get the latest transaction for each account
  latestTransactions <- orderedData[
    !duplicated(orderedData$account_number, fromLast = TRUE),
  ]
  
  # Create customer ranking using latest balances
  report4 <- data.frame(
    AccountName = latestTransactions$account_name,
    AccountNumber = latestTransactions$account_number,
    CurrentBalance = latestTransactions$current_balance,
    stringsAsFactors = FALSE
  )
  
  # Sort from highest balance to lowest
  report4 <- report4[order(-report4$CurrentBalance, report4$AccountNumber),]
  
  # Gets the top 10 customers
  report4 <- head(report4, 10)
  
  # Assign rankings
  report4$Rank <- seq_len(nrow(report4))
  
  # Arrange columns
  report4 <- report4[,c(
      "Rank",
      "AccountName",
      "AccountNumber",
      "CurrentBalance"
    )
  ]
  
  # Preparing for export
  exportReport4 <- report4
  
  exportReport4$CurrentBalance <- formatC(
    report4$CurrentBalance,
    format = "f",
    digits = 2,
    big.mark = ","
  )
  
  # Exportint the report into a csv file
  write.csv(
    exportReport4,
    file.path(outputDir, "report4_top10_richest.csv"),
    row.names = FALSE,
    na = ""
  )
  
  cat("Report 4 generated successfully!\n")
  cat("Saved to: output/report4_top10_richest.csv\n")
  
  return(report4)
}

#=========================
# SUMMARY JSON GENERATION
#=========================

generate_summary_json <- function() {
  
  # Total registered accounts
  totalAccounts <- nrow(accounts)
  
  # Total deposits
  totalDeposits <- sum(
    cleanData$amount[cleanData$type == "deposit"],
    na.rm = TRUE
  )
  
  # Total withdrawals
  totalWithdrawals <- sum(
    cleanData$amount[cleanData$type == "withdrawal"],
    na.rm = TRUE
  )
  
  # Total current balance of all accounts
  totalBalance <- sum(
    accounts$currentBalance,
    na.rm = TRUE
  )
  
  # Calculate total projected interest expense from Report 2
  totalInterestExpense <- sum(
    report2$ExpectedInterest,
    na.rm = TRUE
  )
  
  # Create JSON content
  summaryContent <- c(
    "{",
    sprintf('  "total_accounts": %d,', totalAccounts),
    sprintf('  "total_deposits": %.2f,', totalDeposits),
    sprintf('  "total_withdrawals": %.2f,', totalWithdrawals),
    sprintf('  "total_balance": %.2f,', totalBalance),
    sprintf('  "total_interest_expense": %.2f', totalInterestExpense),
    "}"
  )
  
  # Save JSON file
  outputFile <- file.path(outputDir, "summary.json")
  
  writeLines(summaryContent, outputFile)
  
  cat("\nSummary JSON generated successfully!\n")
  cat("Saved to:", outputFile, "\n")
}


#===========
# MAIN MENU
#===========

while(mainMenu){
  
  cat("==================================\n")
  cat("         BANK SYSTEM MENU         \n")
  cat("==================================\n")
  
  cat("[1] Register Account\n")
  cat("[2] Deposit Amount\n")
  cat("[3] Withdraw Amount\n")
  cat("[4] Currency Exchange\n")
  cat("[5] Record Exchange Rates\n")
  cat("[6] Show Interest Amount\n")
  cat("[7] Generate Reports\n")
  cat("[0] Exit Program\n")
  
  cat("====================================\n")
  
  
  choice <- trimws(readline("Select Transaction: "))
  
  switch(choice,
         
         "1" = register_account(),
         "2" = deposit_amount(),
         "3" = withdraw_amount(),
         "4" = currency_exchange(),
         "5" = record_exchange_rates(),
         "6" = show_interest_amount(),
         "7" = {
           report1 <- generate_report1()
           report2 <- generate_report2()
           report3 <- generate_report3()
           report4 <- generate_report4()
           
           generate_summary_json()
         },
         "0" = {
           mainMenu <- FALSE
           cat("\nThank you and See you again!\n")
         },
         
         # Incase of invalid choice
         {
           cat("\nERROR: Invalid menu selection.\n")
         }
  )
}










