

#' Retrieve Oireachtas Members Core Identity
#'
#' @description
#' `get_members` fetches high-level identity data for members of the Oireachtas
#' (TDs and Senators). This function focuses on the "person" rather than
#' their specific political roles or historical party shifts.
#'
#' @details
#' This function returns one row per unique member. To get a detailed
#' history of which parties a member belonged to or which constituencies
#' they represented over time, use [get_member_parties()].
#'
#' @param chamber Character. Filter by house type: `"dail"` or `"seanad"`.
#'   Default `""` returns both.
#' @param house_no Integer. The specific sitting of the house (e.g., `33` for
#'   the 33rd Dáil).
#' @param date_start,date_end Character. ISO 8601 date strings (`"YYYY-MM-DD"`)
#'   to filter members active during a specific period.
#' @param member_id Character. A member code (e.g.
#'   `"Micheál-Martin.D.1989-07-12"`) or full member URI.
#' @param party_code Character. Filter results by a specific political party
#'   code (e.g., `"FF"`, `"FG"`, `"SF"`).
#' @param const_code Character. Filter by constituency code.
#' @param fuzzy_name_search Character. Fuzzy match on the member's name.
#' @param limit Integer. Number of records to return per request.
#' @param skip Integer. Number of records to skip for manual pagination.
#' @param all_pages Logical. If `TRUE`, fetches all available pages of data.
#'
#' @return A [tibble][tibble::tibble] containing:
#' \itemize{
#'   \item `member_code`: Unique identifier for the member (also used as
#'     `member_id` in [get_member_parties()]).
#'   \item `full_name`: The member's full display name.
#'   \item `first_name` / `last_name`: Separated name components.
#'   \item `gender`: The member's gender.
#'   \item `date_of_death`: Date of death, if applicable (`Date`).
#'   \item `uri`: The Oireachtas Open Data API resource URI.
#' }
#' @export
get_members <- function(chamber = "",
                        house_no = NULL,
                        date_start = NULL,
                        date_end = NULL,
                        member_id = NULL,
                        party_code = NULL,
                        const_code = NULL,
                        fuzzy_name_search = NULL,
                        limit = 50L,
                        skip = 0L,
                        all_pages = FALSE) {

  date_start <- .oir_validate_date(date_start, "date_start")
  date_end <- .oir_validate_date(date_end, "date_end")
  params <- list(
    chamber = .oir_chamber_param(chamber),
    house_no = house_no,
    date_start = date_start,
    date_end = date_end,
    member_id = .oir_member_uri(member_id),
    party_code = party_code,
    const_code = const_code,
    fuzzy_name_search = fuzzy_name_search
  )

  .parse_members_core(.oir_fetch("/members", params, limit, skip, all_pages))
}


#' Retrieve Member Party and Constituency History
#'
#' @description
#' `get_member_parties` extracts the granular history of a member's 
#' career, including their party affiliations, the houses they sat in, 
#' and the constituencies they represented.
#'
#' @details
#' Because members often serve multiple terms, switch parties, or move 
#' between the Dáil and the Seanad, this function returns a "long" 
#' format tibble. A single member may have multiple rows representing 
#' different periods of their career.
#' 
#' @section Data Relationship:
#' This data can be joined to the output of [get_members()] using
#' `member_id` (here) = `member_code` (there).
#'
#' @param chamber Character. `"dail"` or `"seanad"`.
#' @param house_no Integer. Specific house number.
#' @param member_id Character. Member code or full member URI.
#' @param limit Integer. Records per request.
#' @param skip Integer. Records to skip for manual pagination.
#' @param all_pages Logical. Whether to fetch all results across pagination.
#'
#' @return A [tibble][tibble::tibble] containing:
#' \itemize{
#'   \item `member_id`: The member code (matches `member_code` in
#'     [get_members()]).
#'   \item `party_code` / `party_name`: Political affiliation details.
#'   \item `constituency`: The area the member represented.
#'   \item `chamber`: The house type (Dáil or Seanad).
#'   \item `house_no`: The specific sitting number.
#'   \item `start_date` / `end_date`: The validity period for this
#'     specific membership/party combination (`Date`).
#' }
#' @export
get_member_parties <- function(chamber = "", house_no = NULL, member_id = NULL,
                               limit = 50L, skip = 0L, all_pages = FALSE) {

  params <- list(
    chamber   = .oir_chamber_param(chamber),
    house_no  = house_no,
    member_id = .oir_member_uri(member_id)
  )

  .parse_member_parties(.oir_fetch("/members", params, limit, skip, all_pages))
}


#' Retrieve Each Member's Current (Most Recent) Party
#'
#' Convenience wrapper over [get_member_parties()] that returns **one row per
#' member**: the party they held most recently (an open-ended spell wins over
#' a closed one; otherwise the latest `start_date`). It makes a single paged
#' request for the whole house rather than one per member, so it is the
#' quickest way to attach a party to members, questions or votes.
#'
#' @param house_no Integer or NULL. Restrict to memberships of this house
#'   (e.g. `33`). `NULL` considers every house a member has sat in.
#' @param chamber Character. `"dail"` (default) or `"seanad"`.
#' @param with_names Logical. If `TRUE`, also fetch [get_members()] and add a
#'   `member_name` column. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with `member_id`, `party_code`,
#'   `party_name`, `constituency`, `chamber`, `house_no`, `start_date`,
#'   `end_date` (and `member_name` if requested). Join on `member_id`
#'   (= `member_code` in [get_members()], `member_uri` in [get_questions()]).
#' @export
#'
#' @examples
#' \dontrun{
#' get_current_party(house_no = 33)
#'
#' # Attach party to questions
#' qs <- get_questions(date_start = "2023-01-01", date_end = "2023-01-31")
#' dplyr::left_join(qs, get_current_party(house_no = 33),
#'                  by = c("member_uri" = "member_id"))
#' }
get_current_party <- function(house_no = NULL, chamber = "dail", with_names = FALSE) {
  pd  <- get_member_parties(chamber = chamber, house_no = house_no, all_pages = TRUE)
  out <- .latest_party(pd, house_no)

  if (isTRUE(with_names)) {
    nm <- get_members(chamber = chamber, house_no = house_no, all_pages = TRUE)
    nm <- nm[!duplicated(nm$member_code), ]
    out$member_name <- nm$full_name[match(out$member_id, nm$member_code)]
    out <- out[, c("member_id", "member_name",
                   setdiff(names(out), c("member_id", "member_name")))]
  }
  out
}

#' Pick the most recent party row per member from get_member_parties() output
#' @keywords internal
.latest_party <- function(pd, house_no = NULL) {
  if (nrow(pd) == 0L) return(pd)
  if (!is.null(house_no)) pd <- pd[!is.na(pd$house_no) & pd$house_no %in% as.integer(house_no), ]
  # Open-ended spells (end_date NA) sort as "latest"; ties broken by start_date
  end_key <- ifelse(is.na(pd$end_date), as.numeric(Sys.Date()) + 1e6, as.numeric(pd$end_date))
  ord <- order(pd$member_id, -end_key, -as.numeric(pd$start_date), na.last = TRUE)
  pd  <- pd[ord, ]
  pd[!duplicated(pd$member_id), ]
}

#' @keywords internal
.parse_members_core <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    m <- item$member
    tibble::tibble(
      member_code   = .chr(m$memberCode),
      full_name     = .chr(m$fullName),
      first_name    = .chr(m$firstName),
      last_name     = .chr(m$lastName),
      gender        = .chr(m$gender),
      date_of_death = .date(m$dateOfDeath),
      uri           = .chr(m$uri)
    )
  })
  dplyr::bind_rows(rows)
}

#' @keywords internal
.parse_member_parties <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    m    <- item$member
    m_id <- .chr(m$memberCode)

    # Iterate through every membership the person has had
    purrr::map(m$memberships, function(mem_wrapper) {
      ms <- mem_wrapper$membership

      # Constituency (representing) - `represents` may be empty
      const <- if (length(ms$represents) > 0L) {
        .chr(ms$represents[[1]]$represent$showAs)
      } else {
        NA_character_
      }

      # Every party they belonged to during THIS membership
      purrr::map(ms$parties, function(p_wrapper) {
        p <- p_wrapper$party
        tibble::tibble(
          member_id    = m_id,
          party_code   = .chr(p$partyCode),
          party_name   = .chr(p$showAs),
          constituency = const,
          chamber      = .chr(ms$house$chamberType),
          house_no     = .int(ms$house$houseNo),
          start_date   = .date(p$dateRange$start),
          end_date     = .date(p$dateRange$end)
        )
      })
    })
  })

  dplyr::bind_rows(.flatten1(.flatten1(rows)))
}
