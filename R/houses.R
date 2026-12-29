#' Retrieve Houses of the Oireachtas
#'
#' Returns a tibble describing the houses of the Oireachtas (Dáil and Seanad
#' sittings across different parliamentary terms).
#'
#' @param chamber Character. `"dail"`, `"seanad"`, or `""`. Default `""`.
#' @param chamber_id Character or NULL. Full chamber URI. Default `NULL`.
#' @param limit Integer. Records per page (default 50).
#' @param skip Integer. Records to skip. Default 0.
#' @param all_pages Logical. Fetch all pages. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with one row per house.
#' @export
#'
#' @examples
#' \dontrun{
#' # All Dáil houses (terms)
#' get_houses(chamber = "dail")
#'
#' # Houses of the Seanad
#' get_houses(chamber = "seanad")
#' }
get_houses <- function(chamber = "",
                       chamber_id = NULL,
                       limit = 50L,
                       skip = 0L,
                       all_pages = FALSE) {
  params <- list(
    chamber    = .oir_chamber_param(chamber),
    chamber_id = chamber_id
  )

  items <- .oir_fetch("/houses", params, limit, skip, all_pages)

  .parse_houses(items)
}

#' @keywords internal
.parse_houses <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    h <- item$house %||% item
    tibble::tibble(
      house_id     = .chr(h$uri),
      chamber_type = .chr(h$chamberType),
      chamber_id   = .chr(h$chamberCode),
      house_no     = .int(h$houseNo),
      show_as      = .chr(h$showAs),
      date_start   = .date(h$dateRange$start),
      date_end     = .date(h$dateRange$end)
    )
  })

  dplyr::bind_rows(rows)
}
