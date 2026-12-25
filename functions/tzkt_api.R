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
# Notes:                                                                       #
# (1) TzKT Explorer provides free REST API and WebSocket API for accessing     #
#     detailed Tezos blockchain data and helps developers build more services  #
#     and applications on top of Tezos. The following functions were built for #
#     TzKT API (1.7.0).                                                        #
#                                                                              #
#     Additional API documentation is available at: https://api.tzkt.io/       #
#                                                                              #
################################################################################

# Fetch a small batch concurrently, pacing batches below the free-tier limit.
tzkt_fetch_batch <- function(urls) {
  results <- vector("list", length(urls))
  pool <- curl::new_pool(total_con=4, host_con=4)
  for (i in seq_along(urls)) {
    local({
      index <- i
      handle <- curl::new_handle(
        url=urls[index], timeout=120, connecttimeout=20, followlocation=TRUE
      )
      curl::multi_add(
        handle, pool=pool,
        done=function(response) results[[index]] <<- response,
        fail=function(error) results[[index]] <<- list(error=error)
      )
    })
  }
  curl::multi_run(pool=pool)
  results
}

tzkt_fetch_json <- function(urls, fetch_batch=tzkt_fetch_batch,
                            sleep=Sys.sleep, batch_size=4, max_attempts=4) {
  if (!length(urls)) return(list())
  results <- vector("list", length(urls))
  for (start in seq.int(1L, length(urls), by=batch_size)) {
    indices <- seq.int(start, min(start + batch_size - 1L, length(urls)))
    pending <- indices
    failures <- setNames(character(length(indices)), as.character(indices))
    for (attempt in seq_len(max_attempts)) {
      started <- Sys.time()
      responses <- fetch_batch(urls[pending])
      if (length(responses) != length(pending) || any(vapply(responses, is.null, logical(1)))) {
        stop("TzKT request batch did not return every response")
      }
      retry <- integer()
      retry_after <- 0
      for (j in seq_along(pending)) {
        index <- pending[j]
        response <- responses[[j]]
        if (!is.null(response$error)) {
          failures[as.character(index)] <- as.character(response$error)
          retry <- c(retry, index)
          next
        }
        status <- response$status_code
        if (length(status) != 1L || is.na(status)) {
          stop("TzKT returned a response without an HTTP status: ", urls[index])
        }
        if (status == 429L || status %in% c(500L, 502L, 503L, 504L)) {
          failures[as.character(index)] <- paste("HTTP", status)
          retry <- c(retry, index)
          headers <- curl::parse_headers_list(response$headers)
          if (!is.null(headers[["retry-after"]])) {
            value <- headers[["retry-after"]]
            delay <- suppressWarnings(as.numeric(value))
            if (is.na(delay)) {
              when <- as.POSIXct(value, format="%a, %d %b %Y %H:%M:%S GMT", tz="GMT")
              delay <- as.numeric(difftime(when, Sys.time(), units="secs"))
            }
            if (is.na(delay) || !is.finite(delay) || delay > 3600) {
              stop("TzKT Retry-After is invalid or exceeds one hour: ", value)
            }
            retry_after <- max(retry_after, delay)
          }
          next
        }
        if (status != 200L) {
          stop("TzKT request failed with HTTP ", status, ": ", urls[index])
        }
        text <- rawToChar(response$content)
        if (!grepl("^\\s*\\[", text)) stop("TzKT returned a non-array response: ", urls[index])
        parsed <- tryCatch(jsonlite::fromJSON(text), error=function(e) {
          stop("Invalid JSON from TzKT: ", urls[index], ": ", conditionMessage(e))
        })
        if ((!is.data.frame(parsed) && !(is.list(parsed) && length(parsed) == 0L)) ||
            (is.data.frame(parsed) && nrow(parsed) > 0L && ncol(parsed) == 0L)) {
          stop("TzKT returned an unexpected response shape: ", urls[index])
        }
        results[index] <- list(if (is.data.frame(parsed)) parsed else data.frame())
      }
      elapsed <- as.numeric(difftime(Sys.time(), started, units="secs"))
      if (!length(retry)) {
        sleep(max(0, 1.1 - elapsed))
        break
      }
      if (attempt == max_attempts) {
        stop("TzKT request failed after ", max_attempts, " attempts: ",
             paste(paste0(urls[retry], " (", failures[as.character(retry)], ")"), collapse=", "))
      }
      wait <- max(1.1 - elapsed, 2^(attempt - 1L), retry_after)
      message("Retrying ", length(retry), " TzKT request(s) in ", round(wait, 1), " seconds")
      sleep(wait)
      pending <- retry
    }
  }
  results
}

tzkt_operation_fields <- c(
  "type", "id", "level", "timestamp", "block", "hash", "counter", "sender",
  "gasLimit", "gasUsed", "storageLimit", "storageUsed", "bakerFee",
  "storageFee", "allocationFee", "target", "amount", "parameter", "status",
  "hasInternals", "quote", "initiator", "nonce", "errors", "contractBalance",
  "originatedContract"
)

tzkt_normalize_operations <- function(x) {
  if ("amount" %in% names(x) && is.character(x$amount)) {
    amount <- suppressWarnings(as.numeric(x$amount))
    if (any(!is.na(x$amount) & (is.na(amount) | !is.finite(amount)))) {
      stop("TzKT returned a non-numeric operation amount")
    }
    x$amount <- amount
  }
  if ("parameter" %in% names(x) && !is.null(x$parameter)) {
    if (!is.data.frame(x$parameter) || nrow(x$parameter) != nrow(x)) {
      stop("TzKT returned an unexpected parameter shape")
    }
    if ("value" %in% names(x$parameter)) {
      value <- x$parameter$value
      if (is.data.frame(value)) {
        x$parameter$value <- lapply(seq_len(nrow(value)), function(i) value[i, , drop=FALSE])
      } else if (!is.list(value)) {
        x$parameter$value <- as.list(value)
      }
    }
  }
  x
}

# Activity IDs, unlike block levels, distinguish operations within the same block.
tzkt_account_history <- function(address, span, quote="usd",
                                 base="https://api.tzkt.io/", limit=1000L,
                                 fetch=tzkt_fetch_json) {
  if (length(address) != 1L || is.na(address) || !nzchar(address)) {
    stop("A non-empty account address is required")
  }
  if (length(span) != 2L || anyNA(span)) stop("A complete date span is required")
  if (length(limit) != 1L || is.na(limit) || limit < 1 || limit > 1000 || limit != floor(limit)) {
    stop("Activity page size must be an integer from 1 to 1000")
  }
  encode <- function(x) utils::URLencode(x, reserved=TRUE)
  url <- paste0(
    base, "v1/accounts/activity?addresses=", encode(address),
    "&sort=Descending&limit=", limit, "&quote=", encode(quote),
    "&timestamp.ge=", encode(span[1]), "&timestamp.le=", encode(span[2])
  )
  pages <- list()
  cursor <- NULL
  repeat {
    page_url <- if (is.null(cursor)) url else paste0(url, "&lastId=", format(cursor, scientific=FALSE, trim=TRUE))
    page <- fetch(page_url)[[1]]
    n <- nrow(page)
    if (!n) break
    if (!all(c("id", "type") %in% names(page)) || anyNA(page$id) ||
        !is.numeric(page$id) || any(!is.finite(page$id)) ||
        any(page$id < 0 | page$id >= 2^53 | page$id != floor(page$id)) ||
        any(diff(page$id) >= 0) ||
        (!is.null(cursor) && page$id[1] >= cursor)) {
      stop("TzKT activity page has invalid or non-decreasing IDs for ", address)
    }
    if (anyNA(page$type) || n > limit) stop("Invalid TzKT activity page for ", address)
    cursor <- page$id[n]
    page <- page[!page$type %in% c("token_transfer", "ticket_transfer"), , drop=FALSE]
    page <- page[, intersect(names(page), tzkt_operation_fields), drop=FALSE]
    pages[[length(pages) + 1L]] <- tzkt_normalize_operations(page)
    if (n < limit) break
  }
  dplyr::bind_rows(pages)
}

# Get account operations, https://api.tzkt.io/#operation/Accounts_GetOperations
tzkt_operations <- function(
  address, level=NA, limit=NA, span=NA, quote="usd", base="https://api.tzkt.io/"
) {
  sfx <- paste0("v1/accounts/", address, "/operations?quote=", quote)
  if (!is.na(level)) sfx <- paste0(sfx, "&level.lt=", level)
  if (!is.na(limit)) sfx <- paste0(sfx, "&limit=", limit)
  if (!is.na(span)[1]) {
    sfx <- paste0(sfx, "&timestamp.ge=", span[1], "&timestamp.le=", span[2])
  }
  url <- paste0(base, sfx)
  x <- tryCatch(
    fromJSON(url),
    error=function(e) {
      message(e)
      message("Retrying in 10 seconds...")
      Sys.sleep(10)
      return(fromJSON(url))
    }
  )
  return(x)
}

# Get operations by hash, https://api.tzkt.io/#operation/Operations_GetByHash
tzkt_operations_hash <- function(
  hash, quote="usd", base="https://api.tzkt.io/"
) {
  sfx <- paste0("v1/operations/", hash, "?quote=", quote)
  url <- paste0(base, sfx)
  x <- tryCatch(
    fromJSON(url),
    error=function(e) {
      message(e)
      message("Retrying in 10 seconds...")
      Sys.sleep(10)
      return(fromJSON(url))
    }
  )
  # Adjust reveals
  if (("reveal" %in% x$type) & (nrow(x) > 1)) {
    x %<>% filter(., type != "reveal")
  }
  return(x)
}

# Get bigmap by ID, https://api.tzkt.io/#operation/BigMaps_GetBigMapById
tzkt_bigmap <- function(id, key, base="https://api.tzkt.io/") {
  sfx <- paste0("v1/bigmaps/", id, "/keys/", key)
  url <- paste0(base, sfx)
  x <- tryCatch(
    fromJSON(url),
    error=function(e) {
      message(e)
      message("Retrying in 10 seconds...")
      Sys.sleep(10)
      return(fromJSON(url))
    }
  )
  return(x)
}

# Get bigmap key updates, https://api.tzkt.io/#operation/BigMaps_GetKeyUpdates
tzkt_bigmap_updates <- function(id, key, base="https://api.tzkt.io/") {
  sfx <- paste0("v1/bigmaps/", id, "/keys/", key, "/updates")
  url <- paste0(base, sfx)
  x <- tryCatch(
    fromJSON(url),
    error=function(e) {
      message(e)
      message("Retrying in 10 seconds...")
      Sys.sleep(10)
      return(fromJSON(url))
    }
  )
  return(x)
}

# Get quotes, https://api.tzkt.io/#operation/Quotes_Get
tzkt_quote <- function(level, quote="usd", base="https://api.tzkt.io/") {
  sfx <- paste0("v1/quotes?level=", level)
  url <- paste0(base, sfx)
  x <- tryCatch(
    fromJSON(url),
    error=function(e) {
      message(e)
      message("Retrying in 10 seconds...")
      Sys.sleep(10)
      return(fromJSON(url))
    }
  )
  return(x)
}

# Get balance at level, https://api.tzkt.io/#operation/Accounts_GetBalanceAtLevel
tzkt_balance <- function(address, level, base="https://api.tzkt.io/") {
  sfx <- paste0("v1/accounts/", address, "/balance_history/", level)
  url <- paste0(base, sfx)
  x <- tryCatch(
    fromJSON(url),
    error=function(e) {
      message(e)
      message("Retrying in 10 seconds...")
      Sys.sleep(10)
      return(fromJSON(url))
    }
  )
  x <- x / 1000000
  return(x)
}

# Get block by hash, https://api.tzkt.io/#operation/Blocks_GetByHash
tzkt_block <- function(level, base="https://api.tzkt.io/") {
  sfx <- paste0("v1/blocks/", level)
  url <- paste0(base, sfx)
  x <- tryCatch(
    fromJSON(url),
    error=function(e) {
      message(e)
      message("Retrying in 10 seconds...")
      Sys.sleep(10)
      return(fromJSON(url))
    }
  )
  return(x)
}

