################################################################################
#                                                                              #
# Copyright 2026 datcsv                                                        #
#                                                                              #
# Licensed under the Apache License, Version 2.0 (the "License");              #
# you may not use this file except in compliance with the License.             #
# You may obtain a copy of the License at                                      #
#                                                                              #
#   http://www.apache.org/licenses/LICENSE-2.0                                 #
#                                                                              #  
# Unless required by applicable law or agreed to in writing, software          #
# distributed under the License is distributed on an "AS IS" BASIS,            #
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.     #
# See the License for the specific language governing permissions and          #
# limitations under the License.                                               #
#                                                                              #
################################################################################

################################################################################
# Please note that all trades of tokens with missing acquisition dates are
# assumed to be short-term trades.Tokens are typically missing an acquisition 
# date when they were received as the result of an airdrop or direct transfer. 
################################################################################

source("functions/tax_form_layout.R", local=TRUE)
tax_year <- year(date_span[2])
form_layout <- tax_form_layout(tax_year)
f8949 <- form_layout$f8949
f1040sd <- form_layout$f1040sd
f1040s1 <- form_layout$f1040s1
s1_offset <- form_layout$s1_offset

if (tax_year == 2025) {
  validate_2025_tax_fields(get_fields(f8949), get_fields(f1040sd),
                           get_fields(f1040s1))
}

# Load income statement, balance sheet, and tax data
load(file="data/is_updated.RData")
load(file="data/bs.RData")
load(file="data/tax_8949.RData")
load(file="data/xtz_income_data.RData")

# Export personal income data
write_csv(xtz_income_data, "data/xtz_income.csv")

# Create pdf directories
tax_8949_dir <- "data/8949"
dir.create(tax_8949_dir, showWarnings=FALSE)

pdf_f1040sd_dir <- "data/f1040sd"
dir.create(pdf_f1040sd_dir, showWarnings=FALSE)

pdf_f1040s1_dir <- "data/f1040s1"
dir.create(pdf_f1040s1_dir, showWarnings=FALSE)

# Remove zero proceed sales 
# tax_8949 %<>% filter(., round(Proceeds, 2) > 0.00)

# Filter tax year, add short-term/long-term data
tax_8949 %<>% 
  filter(., Date_Sold >= date_span[1], Date_Sold <= date_span[2]) %>%
  mutate(., Short_Term = replace_na(as.numeric(Date_Sold - Date_Acquired) <= 365, TRUE))

xtz_income_data %<>% filter(., timestamp >= date_span[1], timestamp <= date_span[2])

# Format tax form 8949 data for export
tax_8949_intuit <- tax_8949 %>%
  select(.,
    `Asset Amount`     = Token_Quantity,
    `Asset Name`       = Token_ID_Short,
    `Received Date`    = Date_Acquired,
    `Date Sold`        = Date_Sold,
    `Proceeds (USD)`   = Proceeds,
    `Cost Basis (USD)` = Cost_Basis,
    `Gain (USD)`       = Gain_Loss
  ) %>%
  mutate(.,
    `Asset Amount`     = sprintf("%.8f", as.numeric(`Asset Amount`)), 
    `Asset Name`       = toupper(str_replace(`Asset Name`, "/", "_")),
    `Received Date`    = format(`Received Date`, "%m/%d/%Y"),
    `Date Sold`        = format(`Date Sold`, "%m/%d/%Y"),
    `Proceeds (USD)`   = sprintf("%.8f", `Proceeds (USD)`), 
    `Cost Basis (USD)` = sprintf("%.8f", `Cost Basis (USD)`), 
    `Gain (USD)`       = sprintf("%.8f", `Gain (USD)`), 
    `Type`             = "Short Term"
  )

# Adjust date format for 8949 report
tax_8949 %<>% mutate(.,
  Date_Acquired    = format(Date_Acquired, "%m/%d/%Y"),
  Date_Sold        = format(Date_Sold, "%m/%d/%Y")
)

# Write tax form 8949 data to CSV file
tax_8949_intuit %>% write_csv(., file=paste0(tax_8949_dir, "/tax_8949_full.csv"))

# Write tax form 8949 to turbotax compatible CSV files
for (i in seq_len(ceiling(nrow(tax_8949) / 3999))) {
  tax_8949_intuit %>%
    filter(., row_number() %in% (1 + (i - 1) * 3999):(i * 3999)) %>%
    write_csv(., file=paste0(tax_8949_dir, "/tax_8949_", str_pad(i, 2, pad="0"), ".csv"))
}

# Split 8949 into short/long-term datasets
tax_8949_short <- tax_8949 %>% filter(., Short_Term)
tax_8949_long <- tax_8949 %>% filter(., !Short_Term)

# Generate tax form 1040 schedule 1
xtz_income <- sum(xtz_income_data$quote * (xtz_income_data$xtzReceived - xtz_income_data$xtzSent))
if (xtz_income > 0) {

  # Update fields
  f1040s1_fields <- get_fields(input_filepath=f1040s1)
  f1040s1_fields[[1]][[3]]  <- legal_name
  f1040s1_fields[[2]][[3]]  <- ssn
  if (tax_year == 2025) {
    f1040s1_fields[[37]][[3]] <- sprintf("%.2f", xtz_income)
    f1040s1_fields[[40]][[3]] <- sprintf("%.2f", xtz_income)
    f1040s1_fields[[41]][[3]] <- sprintf("%.2f", xtz_income)
  } else {
    f1040s1_fields[[27+s1_offset]][[3]] <- "Miscellaneous crypto income"
    f1040s1_fields[[28+s1_offset]][[3]] <- ""
    f1040s1_fields[[29+s1_offset]][[3]] <- sprintf("%.2f", xtz_income)
    f1040s1_fields[[30+s1_offset]][[3]] <- sprintf("%.2f", xtz_income)
    f1040s1_fields[[31+s1_offset]][[3]] <- sprintf("%.2f", xtz_income)
  }
  
  # Generate PDF file
  written <- set_fields(
    input_filepath=f1040s1,
    output_filepath=paste0(pdf_f1040s1_dir, "/f1040s1.pdf"),
    fields=f1040s1_fields,
    overwrite=TRUE
  )
  if (!isTRUE(written)) stop("Failed to write Schedule 1 PDF.")
}

# Generate tax form 1040 schedule D
ShortTermProceeds   = tax_8949 %>% filter(., Short_Term) %>% select(., Proceeds) %>% sum(.)
ShortTermCosts      = tax_8949 %>% filter(., Short_Term) %>% select(., Cost_Basis) %>% sum(.)
ShortTermAdjustment = tax_8949 %>% filter(., Short_Term) %>% select(., Adjustment) %>% sum(., na.rm=TRUE)
ShortTermGainLoss   = tax_8949 %>% filter(., Short_Term) %>% select(., Gain_Loss) %>% sum(.)

LongTermProceeds   = tax_8949 %>% filter(., !Short_Term) %>% select(., Proceeds) %>% sum(.)
LongTermCosts      = tax_8949 %>% filter(., !Short_Term) %>% select(., Cost_Basis) %>% sum(.)
LongTermAdjustment = tax_8949 %>% filter(., !Short_Term) %>% select(., Adjustment) %>% sum(., na.rm=TRUE)
LongTermGainLoss   = tax_8949 %>% filter(., !Short_Term) %>% select(., Gain_Loss) %>% sum(.)

f1040sd_fields <- get_fields(input_filepath=f1040sd)
f1040sd_fields[[1]][[3]]  <- legal_name
f1040sd_fields[[2]][[3]]  <- ssn
f1040sd_fields[[4]][[3]]  <- "2"

# Short-term gain/loss
f1040sd_fields[[17]][[3]] <- sprintf("%.2f", ShortTermProceeds)
f1040sd_fields[[18]][[3]] <- sprintf("%.2f", ShortTermCosts)
if (ShortTermAdjustment > 0) {
  f1040sd_fields[[19]][[3]] <- sprintf("%.2f", ShortTermAdjustment) 
}
f1040sd_fields[[20]][[3]] <- sprintf("%.2f", ShortTermGainLoss)
f1040sd_fields[[24]][[3]] <- sprintf("%.2f", ShortTermGainLoss)

# Long-term gain/loss
f1040sd_fields[[37]][[3]] <- sprintf("%.2f", LongTermProceeds)
f1040sd_fields[[38]][[3]] <- sprintf("%.2f", LongTermCosts)
if (LongTermAdjustment > 0) {
  f1040sd_fields[[39]][[3]] <- sprintf("%.2f", LongTermAdjustment) 
}
f1040sd_fields[[40]][[3]] <- sprintf("%.2f", LongTermGainLoss)
f1040sd_fields[[45]][[3]] <- sprintf("%.2f", LongTermGainLoss)

# Combined figures
f1040sd_fields[[46]][[3]] <- sprintf("%.2f", ShortTermGainLoss + LongTermGainLoss)
f1040sd_fields[[48]][[3]] <- "2"
f1040sd_fields[[55]][[3]] <- "2"

# Generate PDF file
written <- set_fields(
  input_filepath=f1040sd,
  output_filepath=paste0(pdf_f1040sd_dir, "/f1040sd.pdf"),
  fields=f1040sd_fields,
  overwrite=TRUE
)
if (!isTRUE(written)) stop("Failed to write Schedule D PDF.")

# Generate tax form 8949, short-term transactions
generated_8949 <- character()
if (nrow(tax_8949_short) > 0) {
  for (i in seq(1, nrow(tax_8949_short), by=form_layout$rows)) {
    
    # Iterator for file name
    if (i == 1) k <- 1
    else k <- k + 1
    
    # Update form identification fields
    f8949_fields <- get_fields(input_filepath=f8949)
    f8949_fields[[1]][[3]] <- legal_name
    f8949_fields[[2]][[3]] <- ssn
    f8949_fields[[form_layout$checkbox]][[3]] <- form_layout$checkbox_value
    
    # Update capital gain/loss entry fields
    for (j in seq_len(min(form_layout$rows, nrow(tax_8949_short) + 1 - i))) {
      field <- form_layout$first_row + (j - 1) * 8
      f8949_fields[[field    ]][[3]] <- tax_8949_short[[i + j - 1, 1]]
      f8949_fields[[field + 1]][[3]] <- tax_8949_short[[i + j - 1, 2]]
      f8949_fields[[field + 2]][[3]] <- tax_8949_short[[i + j - 1, 3]]
      f8949_fields[[field + 3]][[3]] <- sprintf("%.2f", tax_8949_short[[i + j - 1, 4]])
      f8949_fields[[field + 4]][[3]] <- sprintf("%.2f", tax_8949_short[[i + j - 1, 5]])
      f8949_fields[[field + 5]][[3]] <- tax_8949_short[[i + j - 1, 6]]
      if (!is.na(tax_8949_short[[i + j - 1, 7]])) {
        f8949_fields[[field + 6]][[3]] <- sprintf("%.2f", tax_8949_short[[i + j - 1, 7]])
      }
      f8949_fields[[field + 7]][[3]] <- sprintf("%.2f", tax_8949_short[[i + j - 1, 8]])
    }
    
    # Update capital gain/loss total fields
    page_rows <- i:min(i + form_layout$rows - 1, nrow(tax_8949_short))
    for (column in seq_along(form_layout$totals)) {
      f8949_fields[[form_layout$totals[column]]][[3]] <-
        sprintf("%.2f", sum(tax_8949_short[page_rows, c(4, 5, 7, 8)[column]], na.rm=TRUE))
    }
    
    # Generate PDF file
    output <- paste0(tax_8949_dir, "/f8949_short_", str_pad(k, 4, pad="0"), ".pdf")
    written <- set_fields(
      input_filepath=f8949,
      output_filepath=output,
      fields=f8949_fields,
      overwrite=TRUE
    )
    if (!isTRUE(written)) stop("Failed to write Form 8949 PDF: ", output)
    generated_8949 <- c(generated_8949, output)
  }
}


# Generate tax form 8949, long-term transactions
if (nrow(tax_8949_long) > 0) {
  for (i in seq(1, nrow(tax_8949_long), by=form_layout$rows)) {
    
    # Iterator for file name
    if (i == 1) k <- 1
    else k <- k + 1
    
    # Update form identification fields
    f8949_fields <- get_fields(input_filepath=f8949)
    f8949_fields[[form_layout$page_offset + 1]][[3]] <- legal_name
    f8949_fields[[form_layout$page_offset + 2]][[3]] <- ssn
    f8949_fields[[form_layout$page_offset + form_layout$checkbox]][[3]] <- form_layout$checkbox_value
    
    # Update capital gain/loss entry fields
    for (j in seq_len(min(form_layout$rows, nrow(tax_8949_long) + 1 - i))) {
      field <- form_layout$page_offset + form_layout$first_row + (j - 1) * 8
      f8949_fields[[field    ]][[3]] <- tax_8949_long[[i + j - 1, 1]]
      f8949_fields[[field + 1]][[3]] <- tax_8949_long[[i + j - 1, 2]]
      f8949_fields[[field + 2]][[3]] <- tax_8949_long[[i + j - 1, 3]]
      f8949_fields[[field + 3]][[3]] <- sprintf("%.2f", tax_8949_long[[i + j - 1, 4]])
      f8949_fields[[field + 4]][[3]] <- sprintf("%.2f", tax_8949_long[[i + j - 1, 5]])
      f8949_fields[[field + 5]][[3]] <- tax_8949_long[[i + j - 1, 6]]
      if (!is.na(tax_8949_long[[i + j - 1, 7]])) {
        f8949_fields[[field + 6]][[3]] <- sprintf("%.2f", tax_8949_long[[i + j - 1, 7]])
      }
      f8949_fields[[field + 7]][[3]] <- sprintf("%.2f", tax_8949_long[[i + j - 1, 8]])
    }
    
    # Update capital gain/loss total fields
    page_rows <- i:min(i + form_layout$rows - 1, nrow(tax_8949_long))
    for (column in seq_along(form_layout$totals)) {
      f8949_fields[[form_layout$page_offset + form_layout$totals[column]]][[3]] <-
        sprintf("%.2f", sum(tax_8949_long[page_rows, c(4, 5, 7, 8)[column]], na.rm=TRUE))
    }
    
    # Generate PDF file
    output <- paste0(tax_8949_dir, "/f8949_long_", str_pad(k, 4, pad="0"), ".pdf")
    written <- set_fields(
      input_filepath=f8949,
      output_filepath=output,
      fields=f8949_fields,
      overwrite=TRUE
    )
    if (!isTRUE(written)) stop("Failed to write Form 8949 PDF: ", output)
    generated_8949 <- c(generated_8949, output)
  }
}

# Merge PDF files (Note: staple_pdf will fail with a large number of files)
if (length(generated_8949) > 0) {
  staple <- staple_pdf(
    input_files=generated_8949,
    output_filepath=paste0(tax_8949_dir, "/f8949_Final.pdf"),
    overwrite=TRUE
  )
  if (!isTRUE(staple)) warning("Failed to merge 8949 forms.")
} else {
  warning("No Form 8949 pages generated; any existing merged PDF is from an earlier run.")
}
