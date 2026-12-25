# tez-tax

'tez-tax' is a collection of R scripts and supplementary files that may help estimate gains and losses from trading XTZ and associated tokens on the Tezos blockchain. It uses a first-in, first-out (FIFO) accounting methodology and is geared toward U.S.-based users. 'tez-tax' and its outputs are provided as-is and at your own risk. Only a certified tax professional can accurately assess the tax implications of trading XTZ or associated tokens on the Tezos blockchain.

## Disclaimer

The authors of 'tez-tax' are not tax professionals and 'tez-tax' is not a tax solution. 'tez-tax' and any code, outputs, or information derived thereof should not be considered a substitute for legal advice, tax advice, audit advice, accounting advice, or brokerage advice under the guidance of a licensed professional. 

## Issues

'tez-tax' is no longer actively maintained. As such, there are issues with the current version. Notable known issues:

* No explicit logic has been written to account for staking.
* Coinbase import no longer works due to changes in file structure provided by Coinbase.

## Instructions

'tez-tax' is a work in progress and a number of simplifying assumptions are made during the course of the code logic. Further, the identification and classification of smart contract operations is exceedingly complex by nature. It is important to thoroughly understand and debug each step in order to ensure any provided estimates are as accurate as possible. 'tez-tax' will never provide perfectly accurate outputs and only seeks to provide potentially useful information for estimating gain or loss estimates. It is worth noting that it is not possible to comprehensively categorize all smart contract operations and is important to validate all outputs at each step of the process. 

Users of 'tez-tax' should have a firm understanding of the R programming language and the tax implications of their Tezos blockchain activity. All 'tez-tax' outputs should be thoroughly reviewed for accuracy. Failure to critically validate the outputs can result in erroneous estimates.  

Install R and the packages loaded by '00_Config.R':

```r
install.packages(c("tidyverse", "jsonlite", "lubridate", "magrittr", "readr", "staplr"))
```

The 'staplr' package requires Java 8 or later. Run the scripts from the repository root.

* Update the contents of configuration file, '00_Config.R', and run it. The configuration file should be run prior to each 'tez-tax' session.
	+ Coinbase is the only exchange-specific importer, but it is currently incompatible with Coinbase's updated CSV format. Other exchange transactions must be added or modified manually; see 'functions/cb_import.R' for the expected structure.
	+ To download Coinbase exchange data, navigate to [Coinbase.com/reports](https://www.coinbase.com/reports) and generate a transaction history CSV report.
	+ The configuration loads 'staplr', which is used by '04_Tax_Generation.R' to create PDF forms.

* Download operations data via the [TzKT API](https://api.tzkt.io/) by running '01_Operations_Data.R'.
	+ This step will likely take the longest as it downloads blockchain data for all wallets included in the configuration file.
	+ Data provided by [TzKT API](https://tzkt.io). The downloader uses cursor pagination and up to four concurrent requests per 1.1 seconds. TzKT's free tier currently allows up to 10 calls per second and 500,000 per day; other users sharing your IP also consume the quota. Retries respect `Retry-After` when provided, but stop if the requested delay exceeds one hour. If the download fails, previously saved data is not replaced.
	+ The [TzKT API](https://api.tzkt.io/) queries may miss operations unless a configured wallet initiated the operation or received XTZ. For example, airdropped FA2 tokens from external accounts may not be downloaded.
	+ For the same wallet list, date span, and currency, the saved download can be reused. Rerun this step if any of these change or you need to refresh the downloaded data.

* Classify operation groups and generate an initial income statement by running '02_IS_Generation.R'.
	+ This step relies on 'functions/classify_tx.R' to classify transactions and calculate applicable income statement fields.  
	+ Once the code has finished running, users should verify that all transactions have been classified correctly. 
		+ Any misclassified or miscalculated rows or fields should be manually adjusted. 
		+ Check for unclassified operations with `nrow(filter(is, is.na(case))) > 0`; manually review and adjust any such rows.
		+ After editing 'is', save it with `save(is, file="data/is.RData")` before running '03_BS_Generation.R', which reloads this file.

*  Generate necessary gain or loss data via a dynamic income statement/balance sheet relationship by running '03_BS_Generation.R'. 
	+ This step attempts to calculate gains or losses using the provided income statement and exchange data. 
	+ It is important to note that, due to the API limitations mentioned above, airdropped FA2 tokens from external accounts and similar transactions may not appear in the initial generated income statement. 
		+ A warning will appear if a token is sent in excess of its recorded balance.
		+ When a deficient token balance is encountered, the code assumes a zero cost basis and leaves the acquisition date blank in the 'tax_8949' output.
		+ Missing acquisition dates should be entered by the user. After editing 'tax_8949', save it with `save(tax_8949, file="data/tax_8949.RData")` before running '04_Tax_Generation.R', which reloads this file.
	+ A number of additional, strong assumptions are made during this process that should be thoroughly reviewed in the code.
	+ Once the code has finished running, reconcile the balance sheet balances against those provided by the [TzKT API](https://api.tzkt.io/) at various points in time.
	+ Data in 'tax_8949' are used to calculate capital gains income (i.e., Schedule D). Data in 'xtz_income_data' are used to calculate other income (i.e., Schedule 1). Verify that these classifications are correct.
	
* For U.S. users, it may be useful to generate tax documents using '04_Tax_Generation.R'. **The outputs of this step should be used for informational purposes only and are provided as-is. Only a certified tax professional can accurately assess the tax implications of trading XTZ or associated tokens on the Tezos blockchain.**
	+ This step relies on the ['staplr' R package](https://cran.r-project.org/web/packages/staplr/index.html).
	+ PDF templates are supported for tax years 2021–2025. The 2026 Form 8949 included in the repository is a draft and is not used for PDF generation.
	+ The 2025 Form 8949 output assumes digital asset transactions were not reported on Form 1099-B or 1099-DA (boxes I and L). Review and adjust the forms if that assumption does not apply.
	+ The Intuit-compatible CSV export currently labels every transaction as short-term. The PDF Form 8949 output is split into short- and long-term transactions using the recorded acquisition and sale dates; transactions with a missing acquisition date are treated as short-term.

## Tests

From the repository root, run `Rscript tests/run.R`. The tests use synthetic data, run offline, and do not read or write the project's `data` directory. They require the `curl`, `jsonlite`, `dplyr`, `tibble`, `stringr`, `magrittr`, and `lubridate` packages, but not `staplr`.

To also test PDF generation against the 2021–2025 templates, run `Rscript tests/pdf.R`. This requires the packages used by the scripts, Java, and Poppler's `pdftotext` and `pdfinfo` commands; it writes synthetic data to a temporary directory.

## License

Copyright 2026 datcsv

Licensed under the Apache License, Version 2.0 (the "License");
you may not use this file except in compliance with the License.
You may obtain a copy of the License at

```http://www.apache.org/licenses/LICENSE-2.0```

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License. 
