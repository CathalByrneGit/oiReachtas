# Re-record the API fixtures used by the offline tests:
#   Rscript tests/testthat/fixtures/record-fixtures.R
# Each response is a *real* API reply, trimmed (limit = 2, vote member lists cut
# to 5 names) so the repository stays small. Dates/ids therefore reflect the day
# of recording; the tests assert on structure and types, not on values.

devtools::load_all(quiet = TRUE)
out_dir <- file.path("tests", "testthat", "fixtures")

# Trim bulky parts the parsers never read
trim_votes <- function(x) {
  if (is.list(x)) {
    if (!is.null(names(x)) && "members" %in% names(x) && is.list(x$members)) {
      x$members <- head(x$members, 5L)
    }
    x$debateSections <- NULL   # large, and unused by the parsers
    x[] <- lapply(x, trim_votes)
  }
  x
}

record <- function(name, endpoint, params) {
  raw <- .oir_get_raw(endpoint, c(params, list(limit = 2L)))
  raw <- trim_votes(raw)
  jsonlite::write_json(raw, file.path(out_dir, name), auto_unbox = TRUE,
                       null = "null", pretty = FALSE)
  cat("wrote", name, file.size(file.path(out_dir, name)), "bytes\n")
}

record("members.json",       "/members",       list(chamber = "dail", house_no = 34))
record("debates.json",       "/debates",       list(chamber = "dail", date_start = "2026-12-14", date_end = "2026-12-17"))
record("divisions.json",     "/divisions",     list(chamber_id = "/ie/oireachtas/house/dail/34", date_start = "2026-12-16", date_end = "2026-12-16"))
record("questions.json",     "/questions",     list(date_start = "2026-12-16", date_end = "2026-12-17", qtype = "oral"))
record("legislation.json",   "/legislation",   list(bill_status = "Current"))
record("constituencies.json","/constituencies",list(chamber = "dail", house_no = 34))
record("houses.json",        "/houses",        list(chamber = "dail"))
record("parties.json",       "/parties",       list(chamber = "dail", house_no = 34))
