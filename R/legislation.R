#' Retrieve Legislation (Bills and Acts)
#'
#' Returns a tibble of bills and acts from the Oireachtas legislation database.
#'
#' @param chamber Character. A house or committee URI to filter by, e.g.
#'   `"/ie/oireachtas/house/dail/33"`. Default `""` (no filter).
#' @param bill_source Character vector or NULL. Filter by origin, e.g.
#'   `c("Government", "Private Member")`. Default `NULL`.
#' @param bill_id Character or NULL. Specific bill URI. Default `NULL`.
#' @param bill_no Integer or NULL. Bill number. Default `NULL`.
#' @param bill_year Integer or NULL. Year of the bill. Default `NULL`.
#' @param bill_status Character vector or NULL. Status filter: any of
#'   `"Current"`, `"Enacted"`, `"Defeated"`, `"Rejected"`, `"Withdrawn"`,
#'   `"Lapsed"`. Default `NULL` (all statuses).
#' @param date_start Character or NULL. Start date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param date_end Character or NULL. End date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param member_id Character or NULL. Filter bills sponsored by a member
#'   (code or URI).
#'   Default `NULL`.
#' @param limit Integer. Records per page (default 50).
#' @param skip Integer. Records to skip. Default 0.
#' @param all_pages Logical. Fetch all pages. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with one row per bill/act.
#' @export
#'
#' @examples
#' \dontrun{
#' # Current bills before the Dáil
#' get_legislation(bill_status = "Current",
#'                  chamber = "/ie/oireachtas/house/dail/33")
#'
#' # All enacted legislation in a year
#' get_legislation(bill_status = "Enacted", bill_year = 2022, all_pages = TRUE)
#' }
get_legislation <- function(chamber = "",
                            bill_source = NULL,
                            bill_id = NULL,
                            bill_no = NULL,
                            bill_year = NULL,
                            bill_status = NULL,
                            date_start = NULL,
                            date_end = NULL,
                            member_id = NULL,
                            limit = 50L,
                            skip = 0L,
                            all_pages = FALSE) {
  date_start <- .oir_validate_date(date_start, "date_start")
  date_end <- .oir_validate_date(date_end, "date_end")
  params <- list(
    chamber_id  = .oir_chamber_param(chamber),
    bill_id     = bill_id,
    bill_source = bill_source,
    bill_no     = bill_no,
    bill_year   = bill_year,
    bill_status = bill_status,
    date_start  = date_start,
    date_end    = date_end,
    member_id   = .oir_member_uri(member_id)
  )

  items <- .oir_fetch("/legislation", params, limit, skip, all_pages)

  .parse_legislation(items)
}

#' First element of a list, or NULL when the list is empty/NULL
#' @keywords internal
.first <- function(x) if (length(x) > 0L) x[[1L]] else NULL

#' @keywords internal
.parse_legislation <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    b <- item$bill %||% item

    # Sponsors: primary sponsor(s) first, then the rest
    sponsor_names <- vapply(b$sponsors, function(x) .chr(x$sponsor$by$showAs), character(1))
    is_primary    <- vapply(b$sponsors, function(x) isTRUE(x$sponsor$isPrimary), logical(1))
    sponsors      <- paste(sponsor_names[c(which(is_primary), which(!is_primary))],
                           collapse = ";")

    recent <- b$mostRecentStage$event

    # Earliest dated stage (stages are not guaranteed to be chronological)
    stage_dates <- unlist(lapply(b$stages, function(st) {
      lapply(st$event$dates, function(dt) .chr(dt$date))
    }))
    stage_dates <- stage_dates[!is.na(stage_dates)]
    date_introduced <- if (length(stage_dates) > 0L) {
      min(as.Date(stage_dates, optional = TRUE), na.rm = TRUE)
    } else as.Date(NA)

    tibble::tibble(
      bill_id                = .chr(b$uri),
      bill_no                = .int(b$billNo),
      bill_year              = .int(b$billYear),
      bill_type              = .chr(b$billType),
      bill_status            = .chr(b$status),
      bill_source            = .chr(b$source),
      house_no               = .int(recent$house$houseNo),
      title                  = .chr(b$shortTitleEn %||% b$longTitleEn),
      title_ga               = .chr(b$shortTitleGa %||% b$longTitleGa),
      details                = .chr(b$longTitleEn),
      details_ga             = .chr(b$longTitleGa),
      chamber                = .chr(b$originHouse$showAs),
      sponsors_name          = sponsors,
      most_recent_stage      = .chr(recent$showAs),
      most_recent_stage_date = .date(.first(recent$dates)$date),
      date_introduced        = date_introduced,
      act_no                 = .chr(b$act$actNo),
      act_year               = .chr(b$act$actYear)
    )
  })

  dplyr::bind_rows(rows)
}
