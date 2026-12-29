#' @keywords internal
.oireachtas_base_url  <- "https://api.oireachtas.ie/v1"

#' @keywords internal
.oireachtas_data_url  <- "https://data.oireachtas.ie"

#' @keywords internal
.oireachtas_ua <- "oiReachtas R package"

# ---------------------------------------------------------------------------
# Logging
# ---------------------------------------------------------------------------

# Progress / diagnostic messages are opt-in:
#   options(oiReachtas.verbose = TRUE)
#' @keywords internal
.oir_msg <- function(...) {
  if (isTRUE(getOption("oiReachtas.verbose", FALSE))) {
    message("[oiReachtas] ", sprintf(...))
  }
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# Raw HTTP layer (with retry / backoff)
# ---------------------------------------------------------------------------

#' Build a GET request with user agent, timeout and retry policy
#'
#' Retries on connection failures and on HTTP 429 (rate limit), 500, 502,
#' 503 and 504 using exponential backoff, honouring any `Retry-After` header
#' (via [httr2::req_retry()]). The number of retries and the initial wait are
#' controlled by `options("oiReachtas.max_retries")` (default 4) and
#' `options("oiReachtas.retry_wait")` (default 1 second). Each request times
#' out after `options("oiReachtas.timeout")` seconds (default 60).
#'
#' HTTP error statuses are *returned*, not thrown, so that the caller can
#' raise a classed `oireachtas_api_error`.
#'
#' @param url Character. Full URL.
#' @param params Named list of query parameters (NULL entries are dropped).
#' @return An httr2 request.
#' @keywords internal
.oir_build_request <- function(url, params = list()) {
  params      <- Filter(Negate(is.null), params)
  max_retries <- getOption("oiReachtas.max_retries", 4L)
  wait        <- getOption("oiReachtas.retry_wait",  1)
  timeout     <- getOption("oiReachtas.timeout",     60)

  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, .oireachtas_ua)
  req <- httr2::req_timeout(req, timeout)
  req <- httr2::req_headers(req, Accept = "application/json, text/xml, */*;q=0.1")
  if (length(params) > 0L) {
    req <- httr2::req_url_query(req, !!!params, .multi = "comma")
  }
  req <- httr2::req_retry(
    req,
    max_tries        = max_retries + 1L,
    retry_on_failure = TRUE,
    is_transient     = function(resp) {
      httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
    },
    backoff          = function(i) wait * 2^(i - 1L)
  )
  # Handle HTTP errors ourselves so we can attach a useful class
  httr2::req_error(req, is_error = function(resp) FALSE)
}

#' Perform a GET request (see `.oir_build_request()` for the retry policy)
#'
#' Connection failures that survive all retries are thrown as
#' `oireachtas_network_error`.
#'
#' @inheritParams .oir_build_request
#' @return An httr2 response.
#' @keywords internal
.oir_perform <- function(url, params = list()) {
  req <- .oir_build_request(url, params)
  .oir_msg("GET %s", url)
  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      rlang::abort(
        paste0("Network error after ",
               getOption("oiReachtas.max_retries", 4L), " retries: ",
               conditionMessage(e)),
        class  = "oireachtas_network_error",
        parent = e
      )
    }
  )
  .oir_msg("HTTP %d %s", httr2::resp_status(resp), httr2::resp_status_desc(resp))
  resp
}

#' Make a GET request to the Oireachtas API
#'
#' @param endpoint Character. API path (e.g. `"/members"`).
#' @param params Named list of query parameters.
#'
#' @return Parsed JSON as a list.
#' @keywords internal
.oir_get_raw <- function(endpoint, params = list()) {
  resp <- .oir_perform(paste0(.oireachtas_base_url, endpoint), params)
  .oir_check_response(resp)
  .oir_parse_json(resp)
}

#' Parse a JSON response body, failing clearly when it is not JSON
#'
#' A 2xx response that is not JSON (for example an HTML bot-protection or
#' maintenance page served in front of the API) would otherwise surface as an
#' opaque httr2 content-type error. The message is kept to a single line so it
#' stays readable in CI annotations.
#' @keywords internal
.oir_parse_json <- function(resp) {
  tryCatch(
    httr2::resp_body_json(resp),
    error = function(e) {
      body <- tryCatch(httr2::resp_body_string(resp), error = function(e2) "")
      snippet <- substr(gsub("\\s+", " ", body), 1L, 150L)
      rlang::abort(
        sprintf(
          "Oireachtas API returned a non-JSON response [HTTP %d, %s]: %s",
          httr2::resp_status(resp),
          httr2::resp_content_type(resp) %||% "unknown content type",
          if (nzchar(snippet)) snippet else "(empty body)"
        ),
        class         = "oireachtas_api_error",
        status        = httr2::resp_status(resp),
        response_body = body
      )
    }
  )
}

# ---------------------------------------------------------------------------
# XML GET
# ---------------------------------------------------------------------------

#' Fetch an XML document from data.oireachtas.ie as text, with retry
#'
#' The *text* is what gets cached (an xml2 document is an external pointer
#' and cannot be written to a disk cache); see [.oir_get_xml_raw()].
#'
#' @param uri Character. Full URL **or** a fragment path (prepended with
#'   `.oireachtas_data_url` automatically).
#' @keywords internal
.oir_get_xml_text <- function(uri) {
  url  <- if (grepl("^https?://", uri)) uri else paste0(.oireachtas_data_url, uri)
  resp <- .oir_perform(url)
  .oir_check_response(resp)
  httr2::resp_body_string(resp, encoding = "UTF-8")
}

#' Fetch and parse an XML document (uncached)
#' @inheritParams .oir_get_xml_text
#' @keywords internal
.oir_get_xml_raw <- function(uri) xml2::read_xml(.oir_get_xml_text(uri))

# ---------------------------------------------------------------------------
# Memoised wrappers (initialised in .onLoad)
# ---------------------------------------------------------------------------

#' @keywords internal
.oir_get <- NULL      # overwritten in .onLoad

#' @keywords internal
.oir_get_xml <- NULL  # overwritten in .onLoad

#' @keywords internal
.oir_cache <- NULL    # overwritten in .onLoad

# Build the cache and the (possibly memoised) fetchers.
#
#   max_age <= 0        caching disabled: fetchers are not memoised, but a
#                       cache object is still returned so oir_cache_clear()
#                       and oir_cache_info() keep working.
#   cache_dir not NULL  entries are stored on disk, so they survive restarts.
#   otherwise           in-memory cache for the session.
#' @keywords internal
.oir_init_cache <- function(max_age, cache_dir = NULL) {
  cache <- if (!is.null(cache_dir) && nzchar(cache_dir)) {
    cachem::cache_disk(dir = cache_dir, max_age = if (max_age > 0) max_age else Inf)
  } else {
    cachem::cache_mem(max_age = if (max_age > 0) max_age else Inf)
  }
  if (max_age > 0) {
    xml_text <- memoise::memoise(.oir_get_xml_text, cache = cache)
    list(cache = cache,
         get   = memoise::memoise(.oir_get_raw, cache = cache),
         xml   = function(uri) xml2::read_xml(xml_text(uri)))
  } else {
    list(cache = cache, get = .oir_get_raw, xml = .oir_get_xml_raw)
  }
}

.onLoad <- function(libname, pkgname) {
  init <- .oir_init_cache(
    max_age   = getOption("oiReachtas.cache_max_age", 3600),   # seconds; 0 = disabled
    cache_dir = getOption("oiReachtas.cache_dir", NULL)
  )
  ns <- asNamespace(pkgname)
  assign(".oir_cache",   init$cache, envir = ns)
  assign(".oir_get",     init$get,   envir = ns)
  assign(".oir_get_xml", init$xml,   envir = ns)
}

# ---------------------------------------------------------------------------
# Shared response checker
# ---------------------------------------------------------------------------

#' @keywords internal
.oir_check_response <- function(resp) {
  if (httr2::resp_status(resp) >= 400L) {
    status <- httr2::resp_status(resp)
    body <- tryCatch(
      httr2::resp_body_json(resp),
      error = function(e) list(message = httr2::resp_status_desc(resp))
    )
    msg <- body$message %||% httr2::resp_status_desc(resp)
    rlang::abort(
      paste0("Oireachtas API error [HTTP ", status, "]: ", msg),
      class  = "oireachtas_api_error",
      status        = status,
      response_body = body   # not `body`: that field name is reserved by rlang
    )
  }
  invisible(resp)
}

# ---------------------------------------------------------------------------
# Parameter helpers
# ---------------------------------------------------------------------------

#' @keywords internal
.oir_pagination <- function(limit = 50L, skip = 0L) {
  list(limit = as.integer(limit), skip = as.integer(skip))
}

#' Validate a date argument and return it as a `YYYY-MM-DD` string
#'
#' Accepts a `YYYY-MM-DD` string (checked for calendar validity) or a single
#' `Date`/`POSIXt`, so dates taken from earlier results can be passed straight
#' back in. Returns the normalised string invisibly (`NULL` stays `NULL`).
#' @keywords internal
.oir_validate_date <- function(date, arg_name = "date") {
  if (is.null(date)) return(invisible(NULL))
  if (inherits(date, c("Date", "POSIXt")) && length(date) == 1L && !is.na(date)) {
    return(invisible(format(as.Date(date), "%Y-%m-%d")))
  }
  ok <- is.character(date) && length(date) == 1L && !is.na(date) &&
    grepl("^\\d{4}-\\d{2}-\\d{2}$", date) &&
    !is.na(as.Date(date, format = "%Y-%m-%d", optional = TRUE))
  if (!ok) {
    rlang::abort(
      paste0("`", arg_name, "` must be a valid date in YYYY-MM-DD format (or a Date), got: ",
             paste(format(date), collapse = ", ")),
      class = "oireachtas_invalid_date"
    )
  }
  invisible(date)
}

#' Turn `""` / NULL chamber into NULL so it is dropped from the query
#' @keywords internal
.oir_chamber_param <- function(chamber) {
  if (is.null(chamber) || length(chamber) == 0L || is.na(chamber[1L]) ||
      !nzchar(chamber[1L])) {
    return(NULL)
  }
  chamber
}

#' Prefix bare member codes with the member URI path (vectorised)
#' @keywords internal
.oir_member_uri <- function(member_id) {
  if (is.null(member_id)) return(NULL)
  needs_prefix <- !grepl("/ie/oireachtas/member/id", member_id, fixed = TRUE)
  member_id[needs_prefix] <- paste0("/ie/oireachtas/member/id/",
                                    member_id[needs_prefix])
  member_id
}

#' Fetch one page or all pages from an endpoint and return the raw items
#' @keywords internal
.oir_fetch <- function(endpoint, params, limit = 50L, skip = 0L,
                       all_pages = FALSE) {
  if (all_pages) {
    .oir_get_all(endpoint, params, limit = limit)
  } else {
    resp <- .oir_get(endpoint, c(params, .oir_pagination(limit, skip)))
    resp$results %||% list()
  }
}

# ---------------------------------------------------------------------------
# Pagination
# ---------------------------------------------------------------------------

# The API (Elasticsearch) refuses skip + limit beyond this.
.oir_max_window <- 10000L

#' @keywords internal
.oir_get_all <- function(endpoint, params = list(), limit = 50L, max_records = Inf) {
  results <- list()
  skip    <- 0L
  page    <- 1L
  total   <- Inf

  repeat {
    .oir_msg("Fetching page %d (skip=%d, limit=%d)...", page, skip, limit)

    page_params <- c(params, .oir_pagination(limit = limit, skip = skip))

    # Catch API errors mid-pagination: return partial results with a warning
    # rather than throwing and losing everything already collected.
    resp <- tryCatch(
      .oir_get(endpoint, page_params),
      error = function(e) {
        if (length(results) > 0L) {
          hint <- if (skip + limit > .oir_max_window) {
            paste0("\n  The API caps a single query at ", .oir_max_window,
                   " records; use fetch_windowed() to split the date range.")
          } else ""
          warning(sprintf(
            "[oiReachtas] Pagination stopped at page %d (skip=%d): %s\n  Returning %d items collected so far.%s",
            page, skip, conditionMessage(e), length(results), hint
          ), call. = FALSE)
          NULL
        } else {
          stop(e)   # nothing collected yet - re-throw so caller sees the error
        }
      }
    )
    if (is.null(resp)) break   # partial-results early exit

    items <- resp$results
    if (is.null(items)) items <- list()

    # Total reported by the API (first non-null of the known count fields)
    counts <- resp$head$counts
    if (!is.null(counts$resultCount)) total <- as.numeric(counts$resultCount)

    n_page  <- length(items)
    results <- c(results, items)
    skip    <- skip + n_page
    .oir_msg("Page %d: %d items returned (total so far: %d)",
             page, n_page, length(results))
    page <- page + 1L

    # Stop on an empty page, once everything reported has been collected, or
    # when the caller's cap is reached. We do not rely on `n_page < limit`
    # because the API may silently cap `limit` below what was requested.
    if (n_page == 0L || length(results) >= total || length(results) >= max_records) break
    if (is.infinite(total) && n_page < limit) break   # no count reported
  }

  # The API reports at most 10,000 results for any query, so hitting exactly
  # that number means the data were almost certainly truncated.
  if (length(results) >= .oir_max_window && is.finite(total) && total <= .oir_max_window) {
    warning(sprintf(
      "[oiReachtas] %s returned %d records, the API's per-query cap, so the result is probably truncated. Narrow the date range or use fetch_windowed().",
      endpoint, length(results)
    ), call. = FALSE)
  }

  .oir_msg("Done - %d total items fetched.", length(results))
  if (is.finite(max_records)) results <- results[seq_len(min(length(results), max_records))]
  results
}

# ---------------------------------------------------------------------------
# Windowed fetch helper (works around the API's 10,000-record limit)
# ---------------------------------------------------------------------------

#' Add whole months to a date without day-of-month overflow
#'
#' `.oir_add_months(as.Date("2023-01-31"), 1)` is `2023-02-28` (not 3 March).
#' @keywords internal
.oir_add_months <- function(d, n) {
  lt        <- as.POSIXlt(d)
  total     <- lt$year * 12L + lt$mon + as.integer(n)
  new_year  <- total %/% 12L
  new_mon   <- total %% 12L
  first_next <- as.Date(sprintf("%04d-%02d-01", new_year + 1900L, new_mon + 1L))
  days_in_month <- as.integer(format(
    .oir_next_month_start(first_next) - 1L, "%d"
  ))
  first_next + (pmin(lt$mday, days_in_month) - 1L)
}

#' @keywords internal
.oir_next_month_start <- function(first_of_month) {
  lt <- as.POSIXlt(first_of_month)
  total <- lt$year * 12L + lt$mon + 1L
  as.Date(sprintf("%04d-%02d-01", total %/% 12L + 1900L, total %% 12L + 1L))
}

#' Fetch paginated data in consecutive date windows
#'
#' The Oireachtas API returns at most 10,000 records per query (Elasticsearch
#' `max_result_window`).  For high-volume endpoints like `/questions`, a
#' multi-year request will silently truncate.  This helper splits a date range
#' into consecutive windows of `window_months` months, calls `fetch_fn` for
#' each window with `date_start` / `date_end` injected, and row-binds the
#' results into a single tibble.
#'
#' @param fetch_fn A function that accepts `date_start` and `date_end`
#'   (ISO `"YYYY-MM-DD"`) plus any additional `...` arguments and returns a
#'   tibble.  Typically one of [get_questions()], [get_debates()], etc.
#' @param date_start Character. Overall start date (`"YYYY-MM-DD"`).
#' @param date_end Character. Overall end date (`"YYYY-MM-DD"`).
#' @param window_months Integer. Size of each window in months. Default `3`.
#' @param on_error Character. What to do when a window fails: `"warn"`
#'   (default) skips it and emits one summary warning listing the failed
#'   windows, so gaps are never silent; `"stop"` re-throws the error.
#' @param ... Additional arguments forwarded to `fetch_fn` on every call.
#'
#' @return A [tibble][tibble::tibble] combining all windows.
#' @export
#'
#' @examples
#' \dontrun{
#' # Fetch all written questions from 2019-2021 without hitting the 10k limit
#' qs <- fetch_windowed(
#'   get_questions,
#'   date_start    = "2019-01-01",
#'   date_end      = "2021-12-31",
#'   question_type = "written",
#'   limit         = 100,
#'   all_pages     = TRUE
#' )
#' }
fetch_windowed <- function(fetch_fn,
                           date_start,
                           date_end,
                           window_months = 3L,
                           on_error = c("warn", "stop"),
                           ...) {
  on_error <- match.arg(on_error)
  date_start <- .oir_validate_date(date_start, "date_start")
  date_end   <- .oir_validate_date(date_end,   "date_end")

  if (!is.numeric(window_months) || length(window_months) != 1L ||
      is.na(window_months) || window_months < 1) {
    rlang::abort("`window_months` must be a positive whole number",
                 class = "oireachtas_invalid_param")
  }
  window_months <- as.integer(window_months)

  start <- as.Date(date_start)
  end   <- as.Date(date_end)

  if (start > end) {
    rlang::abort("`date_start` must be on or before `date_end`",
                 class = "oireachtas_invalid_date")
  }

  # Window boundaries are always computed from the original start so the
  # day-of-month never drifts (31 Jan + 1 month -> 28/29 Feb, not 3 Mar).
  windows <- list()
  i <- 0L
  repeat {
    win_start <- .oir_add_months(start, i * window_months)
    if (win_start > end) break
    win_end <- min(.oir_add_months(start, (i + 1L) * window_months) - 1L, end)
    windows <- c(windows, list(list(s = win_start, e = win_end)))
    i <- i + 1L
  }

  .oir_msg("fetch_windowed: %d window(s) of ~%d months from %s to %s",
           length(windows), window_months, date_start, date_end)

  failed <- character(0)
  results <- purrr::map(windows, function(w) {
    .oir_msg("  window %s -> %s", w$s, w$e)
    tryCatch(
      fetch_fn(date_start = format(w$s), date_end = format(w$e), ...),
      error = function(e) {
        if (on_error == "stop") stop(e)
        failed <<- c(failed, sprintf("%s -> %s (%s)", w$s, w$e, conditionMessage(e)))
        tibble::tibble()
      }
    )
  })

  if (length(failed) > 0L) {
    warning(sprintf(
      "[oiReachtas] %d of %d window(s) failed and were skipped; the result has gaps:\n  %s",
      length(failed), length(windows), paste(failed, collapse = "\n  ")
    ), call. = FALSE)
  }

  dplyr::bind_rows(results)
}
