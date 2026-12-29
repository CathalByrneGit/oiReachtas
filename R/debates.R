#' Retrieve Oireachtas Debates
#'
#' Returns a tibble of parliamentary debates (Dáil, Seanad, or committee)
#' matching the given filters. The API returns metadata for each debate;
#' the actual transcript can be retrieved via [get_debate_record()].
#'
#' @param chamber Character. `"dail"`, `"seanad"`, or `""` for both.
#'   Default `""`.
#' @param chamber_id Character or NULL. Full chamber URI. Default `NULL`.
#' @param chamber_type Character or NULL. Chamber type, e.g. `"house"` or
#'   `"committee"`. Default `NULL`.
#' @param date_start Character or NULL. Start date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param date_end Character or NULL. End date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param member_id Character or NULL. Member code or URI to filter debates by
#'   speaker. Default `NULL`.
#' @param debate_id Character or NULL. Specific debate URI. Default `NULL`.
#' @param limit Integer. Records per page (default 50).
#' @param skip Integer. Records to skip. Default 0.
#' @param all_pages Logical. Fetch all pages automatically. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with one row per debate: `debate_id`,
#'   `debate_type`, `chamber`, `house_no`, `committee_code`, `date` (`Date`),
#'   `counts_questions`, `counts_bill`, `counts_contributor` and `formats_xml`
#'   (pass to [get_debate_text()]).
#' @export
#'
#' @examples
#' \dontrun{
#' # Dáil debates in a date range
#' get_debates(chamber = "dail", date_start = "2023-01-01", date_end = "2023-03-31")
#'
#' # Debates by a specific member
#' get_debates(member_id = "Micheál-Martin.D.1989-07-12")
#' }
get_debates <- function(chamber = "",
                        chamber_id = NULL,
                        chamber_type = NULL,
                        member_id = NULL,
                        debate_id = NULL,
                        date_start = NULL,
                        date_end = NULL,
                        limit = 50L,
                        skip = 0L,
                        all_pages = FALSE) {
  
  date_start <- .oir_validate_date(date_start, "date_start")
  date_end <- .oir_validate_date(date_end, "date_end")
  params <- list(
    chamber      = .oir_chamber_param(chamber),
    chamber_type = chamber_type,
    chamber_id   = chamber_id,
    member_id    = .oir_member_uri(member_id),
    debate_id    = debate_id,
    date_end     = date_end,
    date_start   = date_start
  )

  items <- .oir_fetch("/debates", params, limit, skip, all_pages)

  .parse_debates(items)
}

#' Retrieve a Single Debate Record (Full Transcript Metadata)
#'
#' Returns the full record for a single debate, including format URIs that
#' can be used to download the XML (Akoma Ntoso) transcript.
#'
#' @param debate_id Character. The debate URI (from `get_debates()$debate_id`).
#' @param date Character. The date of the debate (`"YYYY-MM-DD"`).
#'
#' @return A list with full debate metadata and format URIs.
#' @export
#'
#' @examples
#' \dontrun{
#' debates <- get_debates(chamber = "dail", date_start = "2023-01-17", date_end = "2023-01-17")
#' get_debate_record(debates$debate_id[1])
#' }
get_debate_record <- function(debate_id, date = NULL) {
  date <- .oir_validate_date(date, "date")
  params <- list(
    debate_id  = debate_id,
    date       = date
  )

  .oir_get("/debates", Filter(Negate(is.null), params))
}

#' @keywords internal
.parse_debates <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    d <- item$debateRecord %||% item

    tibble::tibble(
      debate_id          = .chr(d$uri),
      debate_type        = .chr(d$debateType),
      chamber            = .chr(d$chamber$showAs %||% d$house$showAs),
      house_no           = .int(d$house$houseNo),
      committee_code     = .chr(d$house$committeeCode),
      date               = .date(d$date),
      counts_questions   = .int(d$counts$questionCount),
      counts_bill        = .int(d$counts$billCount),
      counts_contributor = .int(d$counts$contributorCount),
      formats_xml        = .chr(d$formats$xml$uri)
    )
  })

  dplyr::bind_rows(rows)
}
