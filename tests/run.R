#!/usr/bin/env Rscript

required <- c("curl", "jsonlite", "dplyr", "tibble", "stringr", "magrittr", "lubridate")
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
source("functions/tzkt_api.R")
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

run_test("activity cursor preserves same-level operations and skips transfer activity", function() {
  urls <- character()
  fetch <- function(url) {
    urls <<- c(urls, url)
    if (length(urls) == 1) {
      list(data.frame(id=c(10, 9), type=c("transaction", "token_transfer"), level=c(5, 5)))
    } else {
      list(data.frame(id=8, type="transaction", level=5))
    }
  }
  result <- tzkt_account_history("wallet", c("2016-01-01", "2024-12-31"),
                                 limit=2, fetch=fetch)
  check_equal(result$id, c(10, 8))
  stopifnot(grepl("lastId=9", urls[2], fixed=TRUE))
  stopifnot(grepl("timestamp.le=2024-12-31", urls[2], fixed=TRUE))
})

run_test("activity pages ignore incompatible unused token metadata", function() {
  bodies <- c(
    paste0('[{"id":4,"type":"token_transfer","token":{"metadata":',
           '{"royalties":{"shares":1}}}},',
           '{"id":3,"type":"transaction","amount":"12",',
           '"parameter":{"entrypoint":"transfer","value":{"token_id":"7"}}}]'),
    paste0('[{"id":2,"type":"token_transfer","token":{"metadata":',
           '{"royalties":[{"shares":2}]}}},',
           '{"id":1,"type":"transaction","amount":3,',
           '"parameter":{"entrypoint":"default","value":"unit"}}]'),
    '[]'
  )
  pages <- lapply(bodies, jsonlite::fromJSON)
  stopifnot(is.data.frame(pages[[1]]$token$metadata$royalties),
            is.list(pages[[2]]$token$metadata$royalties),
            !is.data.frame(pages[[2]]$token$metadata$royalties))
  calls <- 0L
  fetch <- function(url) {
    calls <<- calls + 1L
    page <- pages[[calls]]
    list(if (is.data.frame(page)) page else data.frame())
  }
  result <- tzkt_account_history("wallet", c("2016-01-01", "2024-12-31"),
                                 limit=2, fetch=fetch)
  check_equal(result$id, c(3, 1))
  check_equal(result$amount, c(12, 3))
  check_equal(result$parameter$entrypoint, c("transfer", "default"))
  check_equal(list_check(result$parameter$value[1], "token_id"), "7")
  stopifnot(!"token" %in% names(result), calls == 3L)
})

run_test("activity cursor rejects repeated pages", function() {
  fetch <- function(url) list(data.frame(id=c(10, 9), type="transaction"))
  error <- tryCatch({
    tzkt_account_history("wallet", c("2016-01-01", "2024-12-31"), limit=2, fetch=fetch)
    NULL
  }, error=identity)
  stopifnot(inherits(error, "error"), grepl("non-decreasing IDs", conditionMessage(error)))
})

run_test("activity and hash responses with mixed parameter shapes combine", function() {
  activity <- data.frame(id=1, amount="12", stringsAsFactors=FALSE)
  activity$parameter <- data.frame(entrypoint="transfer")
  activity$parameter$value <- list(list(token_id="7", amount="1"))
  group <- data.frame(id=2, amount=3, stringsAsFactors=FALSE)
  group$parameter <- data.frame(entrypoint="default", value="unit")
  combined <- bind_rows(tzkt_normalize_operations(activity),
                        tzkt_normalize_operations(group))
  check_equal(combined$amount, c(12, 3))
  check_equal(list_check(combined$parameter$value[1], "token_id"), "7")
  check_equal(combined$parameter$value[[2]], "unit")

  invalid <- data.frame(amount="not a number")
  error <- tryCatch({ tzkt_normalize_operations(invalid); NULL }, error=identity)
  stopifnot(inherits(error, "error"))
})

run_test("TzKT retries throttled requests and retains successful results", function() {
  calls <- 0L
  waits <- numeric()
  response <- function(status, body="[]", headers="") {
    list(status_code=status, content=charToRaw(body), headers=charToRaw(headers))
  }
  fetch <- function(urls) {
    calls <<- calls + 1L
    if (calls == 1L) {
      list(response(200, '[{"id":1}]'),
           response(429, headers="HTTP/1.1 429 Too Many Requests\r\nRetry-After: 3\r\n\r\n"))
    } else {
      check_equal(urls, "second")
      list(response(200, '[{"id":2}]'))
    }
  }
  result <- tzkt_fetch_json(c("first", "second"), fetch_batch=fetch,
                            sleep=function(x) waits <<- c(waits, x))
  check_equal(vapply(result, function(x) x$id, numeric(1)), c(1, 2))
  stopifnot(calls == 2L, waits[1] >= 3)
})

run_test("TzKT fails on permanent, malformed and exhausted responses", function() {
  response <- function(status, body="[]") {
    list(status_code=status, content=charToRaw(body), headers=charToRaw(""))
  }
  for (reply in list(response(400), response(200, "{}"), response(200, "["),
                     response(200, "[{}]"), response(200, "[{},{}]"), response(503))) {
    error <- tryCatch({
      tzkt_fetch_json("test", fetch_batch=function(urls) list(reply),
                      sleep=function(x) NULL, max_attempts=2)
      NULL
    }, error=identity)
    stopifnot(inherits(error, "error"))
  }
})

run_test("malformed later activity page cannot terminate history successfully", function() {
  calls <- 0L
  fetch_batch <- function(urls) {
    calls <<- calls + 1L
    body <- if (calls == 1L) '[{"id":2,"type":"transaction"}]' else '[{}]'
    list(list(status_code=200L, content=charToRaw(body), headers=charToRaw("")))
  }
  fetch <- function(urls) {
    tzkt_fetch_json(urls, fetch_batch=fetch_batch, sleep=function(x) NULL)
  }
  error <- tryCatch({
    tzkt_account_history("wallet", c("2016-01-01", "2024-12-31"), limit=1, fetch=fetch)
    NULL
  }, error=identity)
  stopifnot(calls == 2L, inherits(error, "error"),
            grepl("unexpected response shape", conditionMessage(error)))
})

run_test("TzKT request batches are bounded and paced", function() {
  sizes <- integer()
  waits <- numeric()
  fetch <- function(urls) {
    sizes <<- c(sizes, length(urls))
    lapply(urls, function(url) list(
      status_code=200L, content=charToRaw("[]"), headers=charToRaw("")
    ))
  }
  result <- tzkt_fetch_json(as.character(1:9), fetch_batch=fetch,
                            sleep=function(x) waits <<- c(waits, x))
  check_equal(sizes, c(4, 4, 1))
  stopifnot(length(result) == 9, length(waits) == 3, all(waits > 0))
})

run_test("download keeps existing data if a hash response is incomplete", function() {
  script <- normalizePath("01_Operations_Data.R", mustWork=TRUE)
  tmp <- tempfile("tez-tax-download-test-")
  dir.create(tmp)
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive=TRUE)
  }, add=TRUE)
  setwd(tmp)
  dir.create("data")
  operations <- data.frame(id=999)
  save(operations, file="data/operations.RData")

  env <- new.env(parent=globalenv())
  env$wallets <- "wallet"
  env$date_span <- c("2024-01-01T00:00:00Z", "2024-12-31T23:59:59Z")
  env$currency <- "usd"
  env$tzkt_account_history <- function(...) {
    tibble(id=1, hash="op-test", type="transaction",
           target=data.frame(address="wallet"))
  }
  env$tzkt_fetch_json <- function(...) {
    list(data.frame(id=2, hash="op-test", type="transaction"))
  }
  error <- tryCatch({ source(script, local=env); NULL }, error=identity)
  stopifnot(inherits(error, "error"),
            grepl("missing known operations", conditionMessage(error)))
  saved <- new.env()
  load("data/operations.RData", envir=saved)
  check_equal(saved$operations$id, 999)
})

run_test("download keeps existing data if a later activity page is malformed", function() {
  script <- normalizePath("01_Operations_Data.R", mustWork=TRUE)
  tmp <- tempfile("tez-tax-download-test-")
  dir.create(tmp)
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive=TRUE)
  }, add=TRUE)
  setwd(tmp)
  dir.create("data")
  operations <- data.frame(id=999)
  save(operations, file="data/operations.RData")

  calls <- 0L
  fetch_batch <- function(urls) {
    calls <<- calls + 1L
    body <- if (calls == 1L) '[{"id":2,"type":"transaction"}]' else '[{}]'
    list(list(status_code=200L, content=charToRaw(body), headers=charToRaw("")))
  }
  fetch <- function(urls) {
    tzkt_fetch_json(urls, fetch_batch=fetch_batch, sleep=function(x) NULL)
  }
  env <- new.env(parent=globalenv())
  env$wallets <- "wallet"
  env$date_span <- c("2024-01-01T00:00:00Z", "2024-12-31T23:59:59Z")
  env$currency <- "usd"
  env$tzkt_account_history <- function(address, span, quote, limit) {
    tzkt_account_history(address, span, quote, limit=1, fetch=fetch)
  }
  error <- tryCatch({ source(script, local=env); NULL }, error=identity)
  stopifnot(calls == 2L, inherits(error, "error"),
            grepl("unexpected response shape", conditionMessage(error)))
  saved <- new.env()
  load("data/operations.RData", envir=saved)
  check_equal(saved$operations$id, 999)
})

run_test("download handles a wallet without targeted operations", function() {
  script <- normalizePath("01_Operations_Data.R", mustWork=TRUE)
  tmp <- tempfile("tez-tax-download-test-")
  dir.create(tmp)
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive=TRUE)
  }, add=TRUE)
  setwd(tmp)
  dir.create("data")
  env <- new.env(parent=globalenv())
  env$wallets <- "wallet"
  env$date_span <- c("2024-01-01T00:00:00Z", "2024-12-31T23:59:59Z")
  env$currency <- "usd"
  env$tzkt_account_history <- function(address, ...) {
    if (address != "wallet") return(data.frame())
    tibble(id=1, hash="op-test", type="transaction",
           target=data.frame(address="another-wallet"))
  }
  env$tzkt_fetch_json <- function(...) stop("Unexpected hash request")
  source(script, local=env)
  saved <- new.env()
  load("data/operations.RData", envir=saved)
  check_equal(saved$operations$id, 1)
})

run_test("download combines hash groups and early OBJKT matches", function() {
  script <- normalizePath("01_Operations_Data.R", mustWork=TRUE)
  tmp <- tempfile("tez-tax-download-test-")
  dir.create(tmp)
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive=TRUE)
  }, add=TRUE)
  setwd(tmp)
  dir.create("data")
  env <- new.env(parent=globalenv())
  env$wallets <- "wallet"
  env$date_span <- c("2024-01-01T00:00:00Z", "2024-12-31T23:59:59Z")
  env$currency <- "usd"
  wallet_op <- tibble(id=1, hash="op-test", type="transaction",
                      target=data.frame(address="wallet"), bakerFee=1000)
  wallet_op$parameter <- data.frame(entrypoint="default")
  wallet_op$parameter$value <- list(NULL)
  hash_wallet_op <- wallet_op
  hash_wallet_op$parameter$value <- list(NA)
  objkt_op <- tibble(id=3, hash="op-objkt", type="transaction",
                     target=data.frame(address="contract"))
  objkt_op$parameter <- data.frame(entrypoint="swap")
  objkt_op$parameter$value <- list(list(to_="wallet"))
  env$tzkt_account_history <- function(address, ...) {
    if (address == "wallet") wallet_op else objkt_op
  }
  env$tzkt_fetch_json <- function(...) {
    list(bind_rows(hash_wallet_op, tibble(id=2, hash="op-test", type="transaction",
                                         target=data.frame(address="contract"))))
  }
  source(script, local=env)
  saved <- new.env()
  load("data/operations.RData", envir=saved)
  check_equal(saved$operations$id, c(1, 2, 3))
  check_equal(sum(saved$operations$bakerFee, na.rm=TRUE), 1000)
})

run_test("income statement deduplicates saved operations before summing fees", function() {
  script <- normalizePath("02_IS_Generation.R", mustWork=TRUE)
  tmp <- tempfile("tez-tax-statement-test-")
  dir.create(tmp)
  old_wd <- getwd()
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive=TRUE)
  }, add=TRUE)
  setwd(tmp)
  dir.create("data")
  operations <- tibble(
    id=c(1, 1, 2), hash="op-test", type="transaction", status="applied",
    level=1L, timestamp="2024-01-01T00:00:00Z", amount=0,
    bakerFee=c(1000, 1000, 2000), storageFee=0, allocationFee=0
  )
  operations$initiator <- data.frame(alias=NA_character_, address="wallet")
  operations$sender <- data.frame(alias=NA_character_, address="wallet")
  operations$target <- data.frame(alias=NA_character_, address="contract")
  operations$parameter <- data.frame(entrypoint="default")
  operations$parameter$value <- list(NULL, NA, NULL)
  operations$quote <- data.frame(usd=1)
  save(operations, file="data/operations.RData")

  env <- new.env(parent=globalenv())
  env$wallets <- "wallet"
  env$cb_path <- NA
  env$source <- function(file) {
    stopifnot(file == "functions/classify_tx.R")
    env$is <- env$operations
  }
  source(script, local=env)
  check_equal(env$is$id, c(1, 2))
  check_equal(env$is$xtzFee, c(0.003, 0.003))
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
