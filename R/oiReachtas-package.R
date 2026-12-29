#' oiReachtas: R Interface to the Houses of the Oireachtas Open Data API
#'
#' Provides a tidy interface to the Houses of the Oireachtas (Irish Parliament)
#' Open Data API. Retrieve parliamentary members, debates, questions, divisions
#' (votes), legislation, constituencies, parties, and houses as tibbles ready
#' for analysis.
#'
#' @section Main functions:
#' | Function | Description |
#' |---|---|
#' | [get_members()] | Members (TDs and Senators) |
#' | [get_debates()] | Parliamentary debates |
#' | [get_debate_record()] | Full record for a single debate |
#' | [get_debate_text()] | Parsed full text of a debate transcript (Akoma Ntoso XML) |
#' | [get_questions()] | Parliamentary questions |
#' | [get_divisions()] | Divisions (votes) |
#' | [get_division_votes()] | One row per member vote for a division |
#' | [get_legislation()] | Bills and Acts |
#' | [get_constituencies()] | Electoral constituencies |
#' | [get_parties()] | Political parties |
#' | [get_houses()] | Houses of the Oireachtas |
#'
#' @section Caching:
#' All API and XML responses are cached in memory for the duration of the R
#' session using [memoise](https://memoise.r-lib.org/). The default cache
#' lifetime is 1 hour; change it before loading the package:
#'
#' ```r
#' options(oiReachtas.cache_max_age = 1800)  # 30 minutes
#' options(oiReachtas.cache_max_age = 0)      # disable caching
#' library(oiReachtas)
#' ```
#'
#' To keep the cache across R sessions, set `options(oiReachtas.cache_dir =
#' "<directory>")` before loading the package (see [oir_cache_clear()]).
#'
#' Use [oir_cache_clear()] to flush the cache mid-session, and
#' [oir_cache_info()] to inspect it.
#'
#' @section Logging:
#' The package is quiet by default. Set `options(oiReachtas.verbose = TRUE)`
#' to log every request, HTTP status and pagination step.
#'
#' @section Rate limiting:
#' The package automatically retries requests that receive HTTP 429 (Too Many
#' Requests) or transient 5xx errors, using exponential back-off. Defaults:
#'
#' ```r
#' options(oiReachtas.max_retries = 4)   # total retry attempts
#' options(oiReachtas.retry_wait  = 1)   # initial wait in seconds
#' options(oiReachtas.timeout     = 60)  # per-request timeout in seconds
#' ```
#'
#' @section API information:
#' The Oireachtas Open Data API is publicly accessible at
#' <https://api.oireachtas.ie/>. No authentication is required. Data are
#' licensed under the [Oireachtas (Open Data) PSI
#' Licence](https://www.oireachtas.ie/en/open-data/).
#'
#' Debate transcripts conform to the [Akoma
#' Ntoso](http://www.akomantoso.org/) international XML standard and are
#' served from <https://data.oireachtas.ie/>.
#'
#' @name oiReachtas-package
#' @aliases oiReachtas
"_PACKAGE"

## usethis namespace: start
#' @importFrom rlang abort `%||%`
#' @importFrom stats setNames
#' @importFrom jsonlite fromJSON
## usethis namespace: end
NULL

# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

#' Coerce NULL / empty to NA (scalar)
#' @keywords internal
.null_na <- function(x, na = NA_character_) {
  if (is.null(x) || length(x) == 0) return(na)
  x
}

# Typed scalar coercers used by the parsers.  Each returns a length-1 vector
# of a *fixed* type (NA of that type when the value is missing) so rows from
# different API items can always be row-bound.

#' @keywords internal
.chr <- function(x) {
  if (is.null(x) || length(x) == 0L || is.list(x)) return(NA_character_)
  as.character(x[[1L]])
}

#' @keywords internal
.int <- function(x) {
  if (is.null(x) || length(x) == 0L || is.list(x)) return(NA_integer_)
  suppressWarnings(as.integer(x[[1L]]))
}

#' @keywords internal
.lgl <- function(x) {
  if (is.null(x) || length(x) == 0L || is.list(x)) return(NA)
  as.logical(x[[1L]])
}

#' @keywords internal
.date <- function(x) {
  if (is.null(x) || length(x) == 0L || is.list(x)) return(as.Date(NA))
  d <- as.Date(substr(as.character(x[[1L]]), 1L, 10L), optional = TRUE)
  if (length(d) != 1L) as.Date(NA) else d
}

# Flatten one level of a list of lists (keeps tibbles intact, unlike unlist())
#' @keywords internal
.flatten1 <- function(x) {
  if (length(x) == 0L) return(list())
  do.call(c, unname(x))
}
