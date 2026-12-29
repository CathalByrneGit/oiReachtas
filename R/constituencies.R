#' Retrieve Constituencies
#'
#' Returns a tibble of Oireachtas electoral constituencies.
#'
#' @param chamber Character. `"dail"`, `"seanad"`, or `""`. Default `""`.
#' @param house_no Integer or NULL. Specific house number. Default `NULL`.
#' @param chamber_id Character or NULL. Full chamber URI. Default `NULL`.
#' @param limit Integer. Records per page (default 50).
#' @param skip Integer. Records to skip. Default 0.
#' @param all_pages Logical. Fetch all pages. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with one row per constituency.
#' @export
#'
#' @examples
#' \dontrun{
#' get_constituencies(chamber = "dail", house_no = 33)
#' }
get_constituencies <- function(chamber = "",
                               house_no = NULL,
                               chamber_id = NULL,
                               limit = 50L,
                               skip = 0L,
                               all_pages = FALSE) {
  params <- list(
    chamber    = .oir_chamber_param(chamber),
    house_no   = house_no,
    chamber_id = chamber_id
  )

  items <- .oir_fetch("/constituencies", params, limit, skip, all_pages)

  .parse_constituencies(items)
}

#' @keywords internal
.parse_constituencies <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    con <- item$constituency %||% item
    tibble::tibble(
      panel_id   = .chr(con$uri),
      name       = .chr(con$showAs),
      panel_type = .chr(con$representType),
      chamber    = .chr(item$house$houseCode),
      house_no   = .int(item$house$houseNo)
    )
  })

  dplyr::bind_rows(rows)
}
