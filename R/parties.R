#' Retrieve Political Parties
#'
#' Returns a tibble of political parties represented in the Oireachtas.
#'
#' @param chamber Character. `"dail"`, `"seanad"`, or `""`. Default `""`.
#' @param house_no Integer or NULL. Specific house number. Default `NULL`.
#' @param chamber_id Character or NULL. Full chamber URI. Default `NULL`.
#' @param limit Integer. Records per page (default 50).
#' @param skip Integer. Records to skip. Default 0.
#' @param all_pages Logical. Fetch all pages. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with one row per party.
#' @export
#'
#' @examples
#' \dontrun{
#' get_parties(chamber = "dail", house_no = 33)
#' }
get_parties <- function(chamber = "",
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

  items <- .oir_fetch("/parties", params, limit, skip, all_pages)

  .parse_parties(items)
}

#' @keywords internal
.parse_parties <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    tibble::tibble(
      party_id   = .chr(item$party$uri),
      party_code = .chr(item$party$partyCode),
      name       = .chr(item$party$showAs %||% item$party$name),
      chamber    = .chr(item$house$showAs),
      house_no   = .int(item$house$houseNo)
    )
  })

  dplyr::bind_rows(rows)
}
