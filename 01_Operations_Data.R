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

# Get account operations: First pass
limit_ops <- 1000
date_span_all <- c("2016-01-01T00:00:00Z", date_span[2])
if (!length(wallets) || anyNA(wallets) || any(!nzchar(wallets))) {
  stop("Configure at least one non-empty wallet address")
}
operations <- bind_rows(lapply(unique(wallets), function(address) {
  message("Downloading activity for ", address)
  tzkt_account_history(address, span=date_span_all, quote=currency, limit=limit_ops)
}))
if (!nrow(operations)) stop("No wallet operations found in the configured date span")

# Drop potential excess variables
op_names <- c(
  "type", "id", "level", "timestamp", "block", "hash", "counter", "sender",            
  "gasLimit", "gasUsed", "storageLimit", "storageUsed", "bakerFee", 
  "storageFee", "allocationFee", "target", "amount", "parameter", "status",
  "hasInternals", "quote", "initiator", "nonce", "errors", "contractBalance",
  "originatedContract"
)
operations %<>% select(., any_of(op_names))

# Get account operations: Second pass (Get operations by hash)
if (!"target" %in% names(operations) || !"address" %in% names(operations$target)) {
  stop("TzKT wallet operations have no target addresses")
}
wallet_targets <- operations$target$address %in% wallets
operations_hash <- unique(operations$hash[wallet_targets])
if (anyNA(operations_hash) || any(!nzchar(operations_hash))) {
  stop("A wallet-targeted operation has no hash")
}
if (!"id" %in% names(operations) || anyNA(operations$id[wallet_targets])) {
  stop("A wallet-targeted operation has no ID")
}
expected_ids <- split(operations$id[wallet_targets], operations$hash[wallet_targets])
message("Downloading ", length(operations_hash), " operation groups")
hash_urls <- if (length(operations_hash)) {
  paste0(
    "https://api.tzkt.io/v1/operations/", operations_hash,
    "?quote=", utils::URLencode(currency, reserved=TRUE)
  )
} else character()
hash_batches <- split(seq_along(hash_urls), ceiling(seq_along(hash_urls) / 100))
hash_operations <- lapply(hash_batches, function(indices) {
  responses <- tzkt_fetch_json(hash_urls[indices])
  groups <- lapply(seq_along(responses), function(i) {
    x <- responses[[i]]
    expected_hash <- operations_hash[indices[i]]
    if (!nrow(x) || !all(c("hash", "type") %in% names(x)) ||
        anyNA(x$hash) || any(x$hash != expected_hash) || anyNA(x$type)) {
      stop("Incomplete or invalid TzKT operation group: ", expected_hash)
    }
    if (!"id" %in% names(x) || anyNA(x$id) ||
        !all(expected_ids[[expected_hash]] %in% x$id)) {
      stop("TzKT operation group is missing known operations: ", expected_hash)
    }
    if ("reveal" %in% x$type && nrow(x) > 1) x <- filter(x, type != "reveal")
    tzkt_normalize_operations(select(x, any_of(op_names)))
  })
  bind_rows(groups)
})
operations <- bind_rows(operations, bind_rows(hash_operations))

# Get account operations: OBJKT v1 contract (Early bigmap workaround)
contracts <- c("KT1Dno3sQZwR5wUCWxzaohwuJwG3gX1VWj1Z")
objkt_operations <- bind_rows(lapply(contracts, function(address) {
  message("Downloading early OBJKT activity for ", address)
  tzkt_account_history(address, span=date_span_all, quote=currency, limit=limit_ops)
}))
if (nrow(objkt_operations)) {
  if (!all(c("hash", "parameter") %in% names(objkt_operations)) ||
      anyNA(objkt_operations$hash)) {
    stop("Early OBJKT activity is missing hashes or parameters")
  }
  objkt_groups <- split(objkt_operations, objkt_operations$hash)
  objkt_matches <- lapply(objkt_groups, function(x) {
    if ("swap" %in% x$parameter$entrypoint &&
        list_check(x$parameter$value, "to_") %in% wallets) {
      select(x, any_of(op_names))
    }
  })
  operations <- bind_rows(operations, bind_rows(objkt_matches))
}

# Combine and clean operations data
operations %<>%
  arrange(., id, hash) %>%
  distinct(., id, hash, .keep_all=TRUE)

# Replace the saved data only after every request and transformation succeeds.
output_file <- "data/operations.RData"
temporary_file <- tempfile("operations-", tmpdir=dirname(output_file))
tryCatch({
  save(operations, file=temporary_file)
  if (!file.rename(temporary_file, output_file)) {
    stop("Could not replace ", output_file, "; the existing file was not changed")
  }
}, finally={
  if (file.exists(temporary_file)) unlink(temporary_file)
})
