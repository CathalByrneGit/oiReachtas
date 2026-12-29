#' Retrieve Parliamentary Questions
#'
#' Returns parliamentary questions (oral or written) submitted in the Dáil or
#' Seanad, filtered by the given criteria.
#'
#' @param date_start Character or NULL. Start date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param date_end Character or NULL. End date (`"YYYY-MM-DD"`).
#'   Default `NULL`.
#' @param member_id Character or NULL. Member code or URI of the questioner.
#'   Default `NULL`.
#' @param question_type Character or NULL. `"oral"` or `"written"`.
#'   Default `NULL` (both).
#' @param question_id Character or NULL. A specific question URI.
#' @param question_no Integer or NULL. A specific question number.
#' @param show_answers Logical. If `TRUE`, the answer text is returned in the
#'   `answer` column. Default `FALSE`.
#' @param limit Integer. Records per page (default 50).
#' @param skip Integer. Records to skip. Default 0.
#' @param all_pages Logical. Fetch all pages. Default `FALSE`.
#'
#' @return A [tibble][tibble::tibble] with one row per question. `member_uri`
#'   holds the questioner's member *code* (join to `member_code` in
#'   [get_members()] or `member_id` in [get_member_parties()]).
#' @export
#'
#' @examples
#' \dontrun{
#' # Written questions in January 2023
#' get_questions(question_type = "written", date_start = "2023-01-01",
#'               date_end = "2023-01-31")
#'
#' # Oral questions from a specific member
#' get_questions(member_id = "Mary-Lou-McDonald.D.2011-03-09",
#'               question_type = "oral")
#' }
get_questions <- function(
                          date_start = NULL,
                          date_end = NULL,
                          member_id = NULL,
                          question_type = NULL,
                          question_id = NULL,
                          question_no = NULL,
                          show_answers = FALSE,
                          limit = 50L,
                          skip = 0L,
                          all_pages = FALSE) {
  date_start <- .oir_validate_date(date_start, "date_start")
  date_end <- .oir_validate_date(date_end, "date_end")
  if (!is.null(question_type) && !question_type %in% c("oral", "written")) {
    rlang::abort("`question_type` must be 'oral', 'written', or NULL",
                 class = "oireachtas_invalid_param")
  }
  
  params <- list(
    date_start    = date_start,
    date_end      = date_end,
    member_id     = .oir_member_uri(member_id),
    question_id = question_id,
    question_no = question_no,
    show_answers = if (isTRUE(show_answers)) TRUE else NULL,
    # The API's filter is `qtype`; a parameter named `question_type` is
    # silently ignored (and would return oral AND written questions).
    qtype         = question_type
  )

  items <- .oir_fetch("/questions", params, limit, skip, all_pages)

  .parse_questions(items)
}

#' @keywords internal
.parse_questions <- function(items) {
  if (length(items) == 0) return(tibble::tibble())

  rows <- purrr::map(items, function(item) {
    q <- item$question %||% item

    # The XML link may be a bare URI string or an object holding `uri`
    xml <- q$debateSection$formats$xml
    xml <- if (is.list(xml)) xml$uri else xml

    tibble::tibble(
      question_id   = .chr(q$questionURI %||% q$uri),
      question_type = .chr(q$questionType),
      question_no   = .int(q$questionNumber),
      answer        = .chr(q$answerText),
      date          = .date(q$date),
      member_uri    = .chr(q$by$memberCode),
      member_name   = .chr(q$by$showAs),
      department    = .chr(q$to$showAs),
      show_as       = .chr(q$showAs),
      formats_xml   = .chr(xml)
    )
  })

  dplyr::bind_rows(rows)
}
