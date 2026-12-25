#!/usr/bin/env Rscript

required <- c("tidyverse", "lubridate", "magrittr", "staplr")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing) > 0) stop("Missing R packages: ", paste(missing, collapse=", "))
if (!nzchar(Sys.which("pdftotext")) || !nzchar(Sys.which("pdfinfo"))) {
  stop("PDF integration tests require pdftotext and pdfinfo from Poppler.")
}
suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(magrittr)
  library(staplr)
})

script <- normalizePath("04_Tax_Generation.R")
layout_script <- normalizePath("functions/tax_form_layout.R")
forms <- normalizePath("forms")
tmp <- tempfile("tez-tax-pdf-tests-")
dir.create(tmp)
old_wd <- getwd()

run_tests <- function() {
  on.exit({
    setwd(old_wd)
    unlink(tmp, recursive=TRUE)
  }, add=TRUE)
  setwd(tmp)
  dir.create("data")
  dir.create("data/8949")
  dir.create("functions")
  dir.create("forms")
  stopifnot(file.copy(layout_script, "functions/tax_form_layout.R"))
  stopifnot(file.copy(file.path(forms, as.character(2021:2025)), "forms", recursive=TRUE))

  read_text <- function(path) {
    text <- system2("pdftotext", c("-layout", shQuote(path), "-"), stdout=TRUE)
    if (!is.null(attr(text, "status"))) stop("pdftotext failed: ", path)
    text
  }
  field_value <- function(fields, index) as.character(fields[[index]]$value)

  for (tax_year in 2021:2025) {
    rows_per_page <- if (tax_year == 2025) 11L else 14L
    n <- rows_per_page + 1L
    ids <- seq_len(2L * n)
    tax_8949 <- tibble(
      Description=sprintf("ASSET%02d", ids),
      Date_Acquired=as.Date(ifelse(ids <= n, paste0(tax_year, "-01-01"),
                                   paste0(tax_year - 2L, "-01-01"))),
      Date_Sold=as.Date(paste0(tax_year, "-06-01")),
      Proceeds=100 + ids, Cost_Basis=50 + ids,
      Codes="M", Adjustment=rep(1, length(ids)), Gain_Loss=rep(51, length(ids)),
      Token_Quantity=rep(1, length(ids)), Token_ID_Short=sprintf("ASSET%02d", ids)
    )
    xtz_income_data <- tibble(timestamp=as.POSIXct(paste0(tax_year, "-02-01"), tz="UTC"),
                              quote=2, xtzReceived=10, xtzSent=0)
    is <- tibble()
    bs <- tibble()
    save(is, file="data/is_updated.RData")
    save(bs, file="data/bs.RData")
    save(tax_8949, file="data/tax_8949.RData")
    save(xtz_income_data, file="data/xtz_income_data.RData")
    stopifnot(file.copy(file.path("forms", as.character(tax_year), "f8949.pdf"),
                        "data/8949/f8949_short_9999.pdf", overwrite=TRUE))

    env <- new.env(parent=globalenv())
    env$date_span <- c(paste0(tax_year, "-01-01T00:00:00Z"),
                       paste0(tax_year, "-12-31T23:59:59Z"))
    env$legal_name <- "SYNTHETIC TEST"
    env$ssn <- "000-00-0000"
    source(script, local=env)

    short1 <- get_fields("data/8949/f8949_short_0001.pdf")
    short2 <- get_fields("data/8949/f8949_short_0002.pdf")
    long1 <- get_fields("data/8949/f8949_long_0001.pdf")
    long2 <- get_fields("data/8949/f8949_long_0002.pdf")
    layout <- env$form_layout
    first <- layout$first_row
    offset <- layout$page_offset
    stopifnot(
      field_value(short1, layout$checkbox) == layout$checkbox_value,
      field_value(long1, offset + layout$checkbox) == layout$checkbox_value,
      field_value(short1, first) == "ASSET01",
      field_value(short1, first + 1L) == sprintf("01/01/%d", tax_year),
      field_value(short1, first + 2L) == sprintf("06/01/%d", tax_year),
      field_value(short1, first + 3L) == "101.00",
      field_value(short1, first + 4L) == "51.00",
      field_value(short1, first + 5L) == "M",
      field_value(short1, first + 6L) == "1.00",
      field_value(short1, first + 7L) == "51.00",
      field_value(short1, first + (n - 2L) * 8L) == sprintf("ASSET%02d", n - 1L),
      field_value(short2, first) == sprintf("ASSET%02d", n),
      field_value(long1, offset + first) == sprintf("ASSET%02d", n + 1L),
      field_value(long2, offset + first) == sprintf("ASSET%02d", 2L * n),
      field_value(short1, layout$totals[1]) == sprintf("%.2f", sum(100 + seq_len(n - 1L))),
      field_value(short1, layout$totals[2]) == sprintf("%.2f", sum(50 + seq_len(n - 1L))),
      field_value(short1, layout$totals[3]) == sprintf("%.2f", n - 1L),
      field_value(short1, layout$totals[4]) == sprintf("%.2f", 51 * (n - 1L)),
      field_value(short2, layout$totals[1]) == sprintf("%.2f", 100 + n),
      field_value(long2, offset + layout$totals[4]) == "51.00"
    )

    sd <- get_fields("data/f1040sd/f1040sd.pdf")
    s1 <- get_fields("data/f1040s1/f1040s1.pdf")
    stopifnot(field_value(sd, 17) == sprintf("%.2f", sum(100 + seq_len(n))),
              field_value(sd, 18) == sprintf("%.2f", sum(50 + seq_len(n))),
              field_value(sd, 19) == sprintf("%.2f", n),
              field_value(sd, 20) == sprintf("%.2f", 51 * n),
              field_value(sd, 37) == sprintf("%.2f", sum(100 + (n + seq_len(n)))),
              field_value(sd, 46) == sprintf("%.2f", 102 * n),
              field_value(s1, if (tax_year == 2025) 37 else 29 + layout$s1_offset) == "20.00",
              field_value(s1, if (tax_year == 2025) 40 else 30 + layout$s1_offset) == "20.00",
              field_value(s1, if (tax_year == 2025) 41 else 31 + layout$s1_offset) == "20.00")

    merged <- "data/8949/f8949_Final.pdf"
    info <- system2("pdfinfo", shQuote(merged), stdout=TRUE)
    stopifnot(any(grepl("^Pages:[[:space:]]+8$", info)))
    merged_text <- read_text(merged)
    stopifnot(any(grepl(sprintf("ASSET%02d", 2L * n), merged_text, fixed=TRUE)))
    if (tax_year == 2025) {
      original_8949 <- get_fields("forms/2025/f8949.pdf")
      original_sd <- get_fields("forms/2025/f1040sd.pdf")
      original_s1 <- get_fields("forms/2025/f1040s1.pdf")
      original_8949[[9]]$name <- "unexpected"
      mismatch <- tryCatch(
        env$validate_2025_tax_fields(original_8949, original_sd, original_s1),
        error=identity
      )
      stopifnot(inherits(mismatch, "error"),
                grepl("Unexpected field 9", conditionMessage(mismatch), fixed=TRUE))
      stopifnot(any(grepl("✔ (I)", read_text("data/8949/f8949_short_0001.pdf"), fixed=TRUE)),
                any(grepl("✔ (L)", read_text("data/8949/f8949_long_0001.pdf"), fixed=TRUE)),
                any(grepl("8v[[:space:]]+20[.]00", read_text("data/f1040s1/f1040s1.pdf"))))
    }
    cat(tax_year, "PDF generation passed\n")
  }
}

run_tests()
