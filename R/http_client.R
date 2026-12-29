# ==============================================================================
# Unified HTTP Client, Retry/Backoff (HTTP 429), Batch Pool & API Health Check
# ==============================================================================

#' Compute Retry Delay Respecting HTTP Retry-After Header
#'
#' @param retry_after_hdr Optional character scalar value of `Retry-After` header.
#' @param attempt Integer zero-based attempt index.
#' @param max_delay Numeric maximum sleep delay in seconds.
#' @return Numeric delay in seconds.
#' @noRd
bl_compute_retry_delay <- function(retry_after_hdr = NULL, attempt = 0L, max_delay = 10) {
  if (!is.null(retry_after_hdr) && length(retry_after_hdr) > 0L) {
    ra_raw <- trimws(as.character(retry_after_hdr[1L]))
    if (grepl("^[0-9]+(\\.[0-9]+)?$", ra_raw)) {
      sec <- suppressWarnings(as.numeric(ra_raw))
      if (!is.na(sec) && sec >= 0) {
        return(min(sec, as.numeric(max_delay)))
      }
    }
  }
  min(0.4 * (2^as.integer(attempt)), as.numeric(max_delay), 2.5)
}

#' Build Dynamic Package User-Agent String
#'
#' Reads package version dynamically and honors `getOption("bibliolatam.crossref_mailto")`
#' when `contact` is not explicitly supplied.
#'
#' @param contact Optional character scalar contact string (email or repository URL).
#' @return Character scalar formatted as `"bibliolatam/<version> (<contact>)"`.
#' @noRd
bl_user_agent <- function(contact = NULL) {
  ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.1")
  if (is.null(contact) || length(contact) == 0L || !nzchar(trimws(as.character(contact[1L])))) {
    opt_mail <- getOption("bibliolatam.crossref_mailto", "gabrielngama@gmail.com")
    if (!is.null(opt_mail) && nzchar(trimws(as.character(opt_mail[1L])))) {
      m <- trimws(as.character(opt_mail[1L]))
      contact <- if (grepl("^(mailto:|https?://)", m, ignore.case = TRUE)) m else paste0("mailto:", m)
    } else {
      contact <- "https://github.com/BRAN-Org/bibliolatam"
    }
  } else {
    c_str <- trimws(as.character(contact[1L]))
    if (grepl("@", c_str, fixed = TRUE) && !grepl("^mailto:", c_str, ignore.case = TRUE)) {
      contact <- paste0("mailto:", c_str)
    } else {
      contact <- c_str
    }
  }
  sprintf("bibliolatam/%s (%s)", ver, contact)
}

#' HTTP GET Text Helper with Retry, Exponential Backoff, and HTTP 429 Support
#'
#' @param url Character scalar URL.
#' @param headers Named character vector of HTTP headers.
#' @param timeout Numeric timeout in seconds.
#' @param retries Integer number of retry attempts on transient errors (HTTP 429/5xx or network).
#' @return Character scalar response body.
#' @noRd
bl_http_get_text <- function(url,
                             headers = c("User-Agent" = bl_user_agent()),
                             timeout = 30,
                             retries = 2L) {
  timeout_sec <- max(as.numeric(timeout), 10)
  retries <- max(0L, as.integer(retries))
  last_err <- NULL
  use_curl <- requireNamespace("curl", quietly = TRUE)

  if (use_curl) {
    for (attempt in seq.int(0L, retries)) {
      h <- curl::new_handle()
      curl::handle_setopt(h, timeout = as.integer(ceiling(timeout_sec)), followlocation = TRUE)
      if (!is.null(headers) && length(headers) > 0L) {
        curl::handle_setheaders(h, .list = as.list(headers))
      }

      res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
      if (inherits(res, "error")) {
        last_err <- res
        if (attempt < retries) {
          Sys.sleep(bl_compute_retry_delay(NULL, attempt = attempt))
        }
        next
      }

      status <- as.integer(res$status_code)
      if (status >= 200L && status < 300L) {
        txt <- rawToChar(res$content)
        Encoding(txt) <- "UTF-8"
        return(txt)
      }

      hdr_list <- tryCatch(curl::parse_headers_list(res$headers), error = function(e) list())
      names(hdr_list) <- tolower(names(hdr_list))
      ra_hdr <- hdr_list[["retry-after"]]

      if (status == 429L || status >= 500L) {
        last_err <- simpleError(sprintf("HTTP %d ao consultar %s", status, url))
        if (attempt < retries) {
          Sys.sleep(bl_compute_retry_delay(ra_hdr, attempt = attempt))
        }
        next
      }

      stop(sprintf("HTTP %d ao consultar %s", status, url), call. = FALSE)
    }

    stop(last_err$message, call. = FALSE)
  }

  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  options(timeout = timeout_sec)

  for (attempt in seq.int(0L, retries)) {
    res <- tryCatch(
      {
        conn <- url(url, open = "rb", headers = headers)
        on.exit(try(close(conn), silent = TRUE), add = TRUE)
        lines <- readLines(conn, warn = FALSE, encoding = "UTF-8")
        paste(lines, collapse = "\n")
      },
      error = function(e) e
    )

    if (!inherits(res, "error")) {
      return(res)
    }
    last_err <- res
    if (attempt < retries) {
      Sys.sleep(bl_compute_retry_delay(NULL, attempt = attempt))
    }
  }

  stop(last_err$message, call. = FALSE)
}

#' Concurrent HTTP GET Batch Using curl Multi-Pool with Sequential Retry Fallback
#'
#' Retries only failed URLs sequentially via [bl_http_get_text()] so transient
#' `HTTP 429` or timeout responses do not silently drop ISSN batches.
#'
#' @param urls Character vector of URLs.
#' @param headers Named character vector of HTTP headers.
#' @param timeout Numeric timeout in seconds.
#' @param retries Integer retries for failed URLs.
#' @return List of character scalars (or NULL for persistently failed URLs).
#' @noRd
bl_http_get_batch <- function(urls,
                              headers = c("User-Agent" = bl_user_agent()),
                              timeout = 30,
                              retries = 1L) {
  if (length(urls) == 0L) return(list())

  if (length(urls) > 1L && requireNamespace("curl", quietly = TRUE)) {
    pool <- curl::new_pool(total_con = min(6L, length(urls)), host_con = 3L)
    out <- vector("list", length(urls))
    hdr_list <- as.list(headers)

    for (i in seq_along(urls)) {
      local({
        idx <- i
        h <- curl::new_handle()
        curl::handle_setopt(h, timeout = as.integer(max(timeout, 10)), followlocation = TRUE)
        if (length(hdr_list) > 0L) {
          curl::handle_setheaders(h, .list = hdr_list)
        }
        curl::curl_fetch_multi(
          url = urls[idx],
          done = function(res) {
            if (res$status_code >= 200L && res$status_code < 300L) {
              txt <- rawToChar(res$content)
              Encoding(txt) <- "UTF-8"
              out[[idx]] <<- txt
            }
          },
          fail = function(err) {
            out[[idx]] <<- NULL
          },
          pool = pool,
          handle = h
        )
      })
    }

    curl::multi_run(pool = pool)

    # Sequential retry fallback only for failed items (e.g., HTTP 429 / transient reset)
    failed_idx <- which(vapply(out, is.null, logical(1L)))
    if (length(failed_idx) > 0L && retries > 0L) {
      for (idx in failed_idx) {
        out[[idx]] <- tryCatch(
          bl_http_get_text(urls[idx], headers = headers, timeout = timeout, retries = retries),
          error = function(e) NULL
        )
      }
    }
    return(out)
  }

  lapply(urls, function(u) {
    tryCatch(
      bl_http_get_text(u, headers = headers, timeout = timeout, retries = retries),
      error = function(e) NULL
    )
  })
}

#' Check Live Availability of All Unique Health Endpoints in Source Registry
#'
#' @param timeout Numeric timeout in seconds per endpoint. Default is 6.
#' @return List of named lists (`name`, `url`, `ok`, `ms`).
#' @noRd
bl_check_api_health <- function(timeout = 6) {
  endpoints <- list()
  for (sid in names(BL_SOURCE_REGISTRY)) {
    cfg <- bl_get_source_config(sid)
    hu <- cfg$health_url
    hl <- cfg$health_label
    if (is.null(hu) || !nzchar(as.character(hu[1L])) || is.null(hl) || !nzchar(as.character(hl[1L]))) {
      next
    }
    if (!hl %in% names(endpoints)) {
      endpoints[[hl]] <- as.character(hu[1L])
    }
  }

  lapply(names(endpoints), function(nm) {
    url <- endpoints[[nm]]
    t0 <- proc.time()[["elapsed"]]
    ok <- tryCatch({
      txt <- bl_http_get_text(url, timeout = timeout, retries = 0L)
      nzchar(txt) && grepl("^\\{", trimws(txt))
    }, error = function(e) FALSE)
    ms <- round((proc.time()[["elapsed"]] - t0) * 1000)
    list(name = nm, url = url, ok = ok, ms = ms)
  })
}
