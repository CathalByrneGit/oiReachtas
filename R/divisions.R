#' Retrieve Parliamentary Divisions (Votes)
#'
#' Returns division (vote) records from the Dáil or Seanad. Each division
#' records how members voted on a motion or bill.
#'
#' @param chamber Character. `"dail"`, `"seanad"`, or `""`. Default `""`.
#' @param house_no Integer or NULL. Specific house number (e.g. `34`). Combined
#'   with `chamber` this becomes a `chamber_id` filter, because the API
#'   ignores `house_no` on this endpoint. Default `NULL`.
#' @param chamber_type Character or NULL. Chamber type, e.g. `"house"` or
#'   `"committee"`. Default `NULL`.
#' @param chamber_id Character or NULL. Full chamber URI. Default `NULL`.
#' @param date_start Character or NULL. Start date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param date_end Character or NULL. End date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param member_id Character or NULL. Filter divisions participated in by a
#'   specific member (code or URI). Default `NULL`.
#' @param debate_id Character or NULL. Filter by debate URI. Default `NULL`.
#' @param vote_id Character or NULL. Filter by vote id (e.g. `"vote_12"`).
#' @param outcome Character or NULL. `"Carried"` or `"Lost"`.
#' @param limit Integer. Records per page (default 50).
#' @param skip Integer. Records to skip. Default 0.
#' @param all_pages Logical. Fetch all pages. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with one row per division. The
#'   `members_id_ta`, `members_id_nil` and `members_id_staon` columns hold
#'   `;`-separated member codes; use [get_division_votes()] for a long,
#'   one-row-per-member-vote layout.
#' @export
#'
#' @examples
#' \dontrun{
#' # All Dáil votes in 2023
#' get_divisions(chamber = "dail", date_start = "2023-01-01",
#'               date_end = "2023-12-31", all_pages = TRUE)
#'
#' # Votes a specific TD participated in
#' get_divisions(member_id = "Micheál-Martin.D.1989-07-12")
#' }
get_divisions <- function(chamber = "",
                          house_no = NULL,
                          chamber_type = NULL,
                          chamber_id = NULL,
                          date_start = NULL,
                          date_end = NULL,
                          member_id = NULL,
                          debate_id = NULL,
                          vote_id = NULL,
                          outcome = NULL,  # "Carried" or "Lost"
                          limit = 50L,
                          skip = 0L,
                          all_pages = FALSE) {
  date_start <- .oir_validate_date(date_start, "date_start")
  date_end <- .oir_validate_date(date_end, "date_end")
  chamber <- .oir_chamber_param(chamber)

  # The /divisions endpoint silently ignores `house_no`. With a chamber we can
  # express it as the equivalent `chamber_id`; otherwise filter the result.
  filter_house_no <- NULL
  if (!is.null(house_no)) {
    if (!is.null(chamber) && is.null(chamber_id)) {
      chamber_id <- paste0("/ie/oireachtas/house/", chamber, "/", house_no)
      chamber    <- NULL
    } else {
      filter_house_no <- as.integer(house_no)
    }
  }

  params <- list(
    chamber      = chamber,
    chamber_type = chamber_type,
    chamber_id   = chamber_id,
    date_start   = date_start,
    date_end     = date_end,
    member_id    = .oir_member_uri(member_id),
    outcome      = outcome,
    vote_id      = vote_id,
    debate_id    = debate_id
  )

  items <- .oir_fetch("/divisions", params, limit, skip, all_pages)

  out <- .parse_divisions(items)
  if (!is.null(filter_house_no) && nrow(out) > 0L) {
    out <- out[!is.na(out$house_no) & out$house_no %in% filter_house_no, ]
  }
  out
}

#' Collapse the members of one vote tally into a `;`-separated string
#' @keywords internal
.division_members <- function(tally) {
  codes <- vapply(tally$members, function(x) .chr(x$member$memberCode), character(1))
  paste(codes, collapse = ";")
}

#' @keywords internal
.parse_divisions <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    d <- item$division

    tibble::tibble(
      division_id      = .chr(d$uri),
      date             = .date(d$date),
      outcome          = .chr(d$outcome),
      is_bill          = .lgl(d$isBill),
      chamber          = .chr(d$chamber$showAs),
      house_no         = .int(d$house$houseNo),
      committee_code   = .chr(d$house$committeeCode),
      vote_id          = .chr(d$voteId),
      category         = .chr(d$category),
      subject          = .chr(d$subject$showAs),
      debate_title     = .chr(d$debate$showAs),
      debate_xml       = .chr(d$debate$formats$xml$uri),
      count_ta         = .int(d$tallies$taVotes$tally),
      count_nil        = .int(d$tallies$nilVotes$tally),
      count_staon      = .int(d$tallies$staonVotes$tally),
      members_id_ta    = .division_members(d$tallies$taVotes),
      members_id_nil   = .division_members(d$tallies$nilVotes),
      members_id_staon = .division_members(d$tallies$staonVotes)
    )
  })

  dplyr::bind_rows(rows)
}

#' Retrieve Individual Member Votes for One or More Divisions
#'
#' Expands divisions into one row per member vote. This is the long-format
#' companion to [get_divisions()], whose `members_id_*` columns hold the same
#' information as `;`-separated strings.
#'
#' Divisions that share a sitting day are served by a single request, so
#' passing every division from [get_divisions()] is efficient.
#'
#' @param division_id Character vector. Division URIs, as returned in the
#'   `division_id` column of [get_divisions()].
#' @param on_error Character. `"warn"` (default) skips a day that fails to
#'   download and emits one summary warning; `"stop"` re-throws.
#'
#' @return A [tibble][tibble::tibble] with columns `division_id`, `date`,
#'   `member_id` (member code) and `vote` (`"ta"`, `"nil"` or `"staon"`).
#'   Divisions that are not found, or recorded no named votes, contribute no
#'   rows.
#' @export
#'
#' @examples
#' \dontrun{
#' divs <- get_divisions(chamber = "dail", date_start = "2023-01-01",
#'                       date_end = "2023-01-31")
#' get_division_votes(divs$division_id[1])      # one division
#' get_division_votes(divs$division_id)         # all of them
#' }
get_division_votes <- function(division_id, on_error = c("warn", "stop")) {
  on_error <- match.arg(on_error)
  if (!is.character(division_id) || length(division_id) == 0L ||
      anyNA(division_id) || !all(nzchar(division_id))) {
    rlang::abort("`division_id` must be one or more division URIs",
                 class = "oireachtas_invalid_param")
  }
  division_id <- unique(division_id)
  parsed <- lapply(division_id, .parse_division_uri)

  # One request per (chamber, house, day)
  day_key <- vapply(parsed, function(p) paste(p$chamber, p$house_no, p$date, sep = "|"), "")
  days    <- split(seq_along(division_id), factor(day_key, levels = unique(day_key)))

  failed <- character(0)
  out <- vector("list", length(days))
  for (i in cli::cli_progress_along(days, "Fetching division votes")) {
    idx <- days[[i]]
    p   <- parsed[[idx[1L]]]
    divs <- tryCatch(
      .oir_fetch("/divisions",
                 list(chamber = p$chamber, house_no = p$house_no,
                      date_start = p$date, date_end = p$date),
                 limit = 50L, skip = 0L, all_pages = TRUE),
      error = function(e) {
        if (on_error == "stop") stop(e)
        failed <<- c(failed, sprintf("%s (%s)", p$date, conditionMessage(e)))
        list()
      }
    )
    wanted <- division_id[idx]
    divs   <- Filter(function(item) .chr(item$division$uri) %in% wanted, divs)
    out[[i]] <- dplyr::bind_rows(lapply(divs, function(item) .division_votes_long(item$division)))
  }

  if (length(failed) > 0L) {
    warning(sprintf("[oiReachtas] %d day(s) failed and were skipped:\n  %s",
                    length(failed), paste(failed, collapse = "\n  ")), call. = FALSE)
  }

  res <- dplyr::bind_rows(out)
  if (nrow(res) == 0L) .empty_division_votes() else res
}

#' Split a division URI into chamber, house number, date and vote id
#' URI shape: .../division/<chamberType>/<chamber>/<houseNo>/<date>/<voteId>
#' @keywords internal
.parse_division_uri <- function(uri) {
  parts <- strsplit(sub("^.*/division/", "", uri), "/", fixed = TRUE)[[1L]]
  if (length(parts) != 5L || !grepl("^\\d{4}-\\d{2}-\\d{2}$", parts[4L])) {
    rlang::abort(paste0("Could not parse a division URI from: ", uri),
                 class = "oireachtas_invalid_param")
  }
  list(chamber = parts[2L], house_no = parts[3L], date = parts[4L], vote_id = parts[5L])
}

#' One division (raw API list) -> long tibble of member votes
#' @keywords internal
.division_votes_long <- function(d) {
  uri <- .chr(d$uri); date <- .date(d$date)
  votes <- purrr::imap(
    list(ta = d$tallies$taVotes, nil = d$tallies$nilVotes, staon = d$tallies$staonVotes),
    function(tally, vote) {
      codes <- vapply(tally$members, function(x) .chr(x$member$memberCode), character(1))
      if (length(codes) == 0L) return(NULL)
      tibble::tibble(division_id = uri, date = date, member_id = codes, vote = vote)
    }
  )
  dplyr::bind_rows(votes)
}

#' @keywords internal
.empty_division_votes <- function() {
  tibble::tibble(division_id = character(), date = as.Date(character()),
                 member_id = character(), vote = character())
}
