#!/usr/bin/env Rscript

required <- c("dplyr", "tibble", "stringr", "magrittr", "lubridate")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing) > 0) {
  stop("Missing R packages: ", paste(missing, collapse=", "))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(stringr)
  library(magrittr)
  library(lubridate)
})

source("functions/list_check.R")
source("functions/quick_case.R")
source("functions/tax_form_layout.R")

check_equal <- function(actual, expected) {
  if (!isTRUE(all.equal(actual, expected, check.attributes=FALSE))) {
    stop("Expected ", paste(expected, collapse=", "), "; got ",
         paste(actual, collapse=", "), call.=FALSE)
  }
}

run_test <- function(name, test) {
  cat(name, "... ")
  test()
  cat("ok\n")
}

run_test("list_check handles NULL values and inherited classes", function() {
  stopifnot(is.na(list_check(list(value=NULL), "value")))
  check_equal(list_check(data.frame(value=7), "value"), 7)
  custom_list <- structure(list(value=9), class=c("custom", "list"))
  check_equal(list_check(custom_list, "value"), 9)
})

wallet <- "tz1-test-wallet"
external <- "tz1-test-external"

operations_fixture <- function(entries, targets, amounts, received=0,
                               parameters=rep(list(NULL), length(entries)),
                               sender=external, initiator=external) {
  n <- length(entries)
  tibble(
    id=seq_len(n), level=1L, timestamp=rep("2024-01-01T00:00:00Z", n),
    hash=rep("test-hash", n), type=rep("transaction", n),
    status=rep("applied", n), quote=rep(1, n),
    initiatorAddress=rep(initiator, n), SenderAddress=rep(sender, n),
    targetAddress=targets, parameterEntry=entries, parameterValue=parameters,
    xtzAmount=amounts, xtzFee=rep(0, n), xtzSent=rep(0, n),
    xtzReceived=rep(received, length.out=n), tokenID=rep("", n),
    tokenAmount=rep(0, n), tokenSender=rep("", n),
    tokenReceiver=rep("", n), tokenSent=rep(0, n),
    tokenReceived=rep(0, n), walletTx=rep(TRUE, n),
    xtzBuy=rep(FALSE, n), xtzProceeds=rep(0, n), xtzGainLoss=rep(0, n),
    tokenProceeds=rep(0, n), tokenGainLoss=rep(0, n),
    costBasis=rep(NA_real_, n)
  )
}

classify <- function(operations) {
  env <- new.env(parent=globalenv())
  env$operations <- operations
  env$wallets <- wallet
  source("functions/classify_tx.R", local=env)
  env$is
}

transfer <- list(token_id="7", from_=wallet, to_=external, amount="1")
rarible <- "KT198mqFKkiWerXLmMCw69YB1i6yzYtmGVrC"

run_test("Rarible sale and royalties", function() {
  fixture <- operations_fixture(
    c("match_orders", "transfer", "default", "default", "default"),
    c(rarible, "token-contract", wallet, external, external),
    c(10, 4, 3, 2, 1),
    received=c(0, 0, 1, 0, 0),
    parameters=list(NULL, transfer, NULL, NULL, NULL)
  )
  sale <- classify(fixture)
  check_equal(sale$case, "Rarible collect (trade)")
  check_equal(sale$tokenSender, wallet)
  check_equal(sale$tokenAmount, 1)

  fixture$xtzReceived[3] <- 2
  royalty <- classify(fixture)
  check_equal(royalty$case, "Rarible collect (sales/royalties)")
  check_equal(royalty$tokenAmount, 0)
  stopifnot(is.na(royalty$tokenSender))
})

run_test("Rarible incomplete group remains unclassified", function() {
  fixture <- operations_fixture(
    c("match_orders", "transfer"), c(rarible, "token-contract"), c(2, 0),
    parameters=list(NULL, transfer)
  )
  result <- classify(fixture)
  check_equal(nrow(result), 2)
  stopifnot(all(is.na(result$case)))
})

run_test("Versum incomplete groups remain unclassified", function() {
  versum <- "KT1GyRAJNdizF1nojQz62uGYkxWFRUJm9X5"
  for (entry in c("accept_offer", "collect_swap")) {
    initiator <- if (entry == "accept_offer") wallet else external
    fixture <- operations_fixture(
      c(entry, "transfer"), c(versum, "token-contract"), c(2, 0),
      parameters=list(NULL, transfer), initiator=initiator
    )
    result <- classify(fixture)
    check_equal(nrow(result), 2)
    stopifnot(all(is.na(result$case)))
  }
})

run_test("fxhash mixed self-mints are classified per row", function() {
  for (contract in c("KT1AEVuykWeuuFX7QkEAMNtffzwhe1Z98hJS",
                     "KT1BJC12dG17CVvPKJ1VYaNnaT5mzfnUTwXv")) {
    fixture <- operations_fixture(
      c("mint_issuer_call", "mint", "mint"),
      c(contract, "token-contract", "token-contract"), c(0, 0, 0),
      parameters=list(
        NULL,
        list(token_id="1", from_=wallet, to_=external, amount="1"),
        list(token_id="2", from_=external, to_=wallet, amount="1")
      )
    )
    result <- classify(fixture)
    prefix <- if (contract == "KT1BJC12dG17CVvPKJ1VYaNnaT5mzfnUTwXv") {
      "fxhash v2"
    } else {
      "fxhash"
    }
    check_equal(result$case, paste(prefix, c("self-mint", "mint")))
    stopifnot(is.na(result$tokenSender[1]))
    check_equal(result$tokenReceiver, c(wallet, wallet))
    check_equal(result$tokenSender[2], external)
  }
})

run_test("fxhash mint with no remaining rows does not error", function() {
  fixture <- operations_fixture(
    "mint", "KT1AEVuykWeuuFX7QkEAMNtffzwhe1Z98hJS", 0,
    parameters=list(list(token_id="1", from_=wallet, to_=wallet, amount="1"))
  )
  check_equal(nrow(classify(fixture)), 0)
})

run_test("empty operation input returns an empty income statement", function() {
  check_equal(nrow(classify(operations_fixture(
    character(), character(), numeric()
  ))), 0)
})

run_test("wallet XTZ transfer preserves only the fee", function() {
  fixture <- operations_fixture(NA_character_, wallet, 2, received=2,
                                sender=wallet, initiator=wallet)
  fixture$xtzFee <- 0.1
  fixture$xtzSent <- 2.1
  result <- classify(fixture)
  check_equal(result$case, "Wallet transfer")
  check_equal(result$xtzSent, 0.1)
  check_equal(result$xtzReceived, 0)
})

run_accounting <- function(income_statement) {
  script <- normalizePath("03_BS_Generation.R", mustWork=TRUE)
  tmp <- tempfile("tez-tax-tests-")
  dir.create(tmp)
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive=TRUE)
  }, add=TRUE)
  setwd(tmp)
  dir.create("data")
  is <- income_statement
  save(is, file="data/is.RData")
  env <- new.env(parent=globalenv())
  warnings <- character()
  withCallingHandlers(
    source(script, local=env),
    warning=function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(is=env$is, bs=env$bs, tax_8949=env$tax_8949, warnings=warnings)
}

accounting_fixture <- function() {
  tibble(
    id=1:3,
    timestamp=as.POSIXct(c("2024-01-01", "2024-02-01", "2024-03-01"), tz="UTC"),
    tokenID=c("", "", ""), xtzSent=c(0, 0, 4),
    xtzReceived=c(2, 3, 0), tokenSent=c(0, 0, 0),
    tokenReceived=c(0, 0, 0), xtzBuy=c(TRUE, TRUE, FALSE),
    quote=c(2, 5, 10), costBasis=c(4, 15, NA_real_),
    xtzProceeds=c(0, 0, 0), xtzGainLoss=c(0, 0, 0),
    tokenProceeds=c(0, 0, 0), tokenGainLoss=c(0, 0, 0),
    case=c("Coinbase buy", "Coinbase buy", "Coinbase sell")
  )
}

run_test("XTZ sales consume acquisition lots in FIFO order", function() {
  result <- run_accounting(accounting_fixture())
  check_equal(result$bs$quantity, c(0, 1))
  check_equal(result$tax_8949$Cost_Basis, c(4, 10))
  check_equal(result$tax_8949$Proceeds, c(20, 20))
  check_equal(result$tax_8949$Gain_Loss, c(16, 10))
  check_equal(result$is$xtzGainLoss[3], 26)
  check_equal(length(result$warnings), 0)
})

run_test("XTZ deficit is handled when there are no acquisition lots", function() {
  fixture <- accounting_fixture()[3, ]
  result <- run_accounting(fixture)
  check_equal(result$tax_8949$Description, "4 xtz")
  check_equal(result$tax_8949$Proceeds, 40)
  stopifnot(any(grepl("Tezos deficit, cost basis assumed zero",
                      result$warnings, fixed=TRUE)))
})

run_test("missing token lot emits an actionable warning", function() {
  fixture <- accounting_fixture()[1:2, ]
  fixture$xtzSent[2] <- 0
  fixture$xtzReceived[2] <- 0
  fixture$xtzBuy[2] <- FALSE
  fixture$tokenID[2] <- "KT1-token_7"
  fixture$tokenSent[2] <- 1
  fixture$case[2] <- "Sale"
  result <- run_accounting(fixture)
  stopifnot(any(grepl("Token deficit assumption: operation 2, token KT1-token/7",
                      result$warnings, fixed=TRUE)))
  check_equal(result$tax_8949$Cost_Basis, 0)
  stopifnot(is.na(result$tax_8949$Date_Acquired))
})

run_test("PDF merge warns only when Staplr does not report success", function() {
  merge_code <- tail(parse("04_Tax_Generation.R"), 1)
  for (result in c(TRUE, FALSE, NA)) {
    env <- new.env(parent=globalenv())
    env$tax_8949_dir <- tempdir()
    env$generated_8949 <- c("current-short.pdf", "current-long.pdf")
    env$staple_pdf <- function(input_files, ...) {
      check_equal(input_files, env$generated_8949)
      result
    }
    warnings <- character()
    withCallingHandlers(
      eval(merge_code, envir=env),
      warning=function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (isTRUE(result)) {
      check_equal(length(warnings), 0)
    } else {
      check_equal(warnings, "Failed to merge 8949 forms.")
    }
  }
})

run_test("PDF template selection rejects unsupported years", function() {
  for (tax_year in 2021:2025) {
    layout <- tax_form_layout(tax_year)
    check_equal(layout$f8949, paste0("forms/", tax_year, "/f8949.pdf"))
    check_equal(layout$rows, if (tax_year == 2025) 11 else 14)
  }
  for (tax_year in c(2020, 2026, NA)) {
    error <- tryCatch(tax_form_layout(tax_year), error=identity)
    stopifnot(inherits(error, "error"),
              grepl("Unsupported tax year", conditionMessage(error), fixed=TRUE))
  }
})

cat("All tests passed.\n")
