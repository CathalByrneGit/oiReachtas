# Offline API: replay recorded responses through the real HTTP layer ----------

fixture_path <- function(name) testthat::test_path("fixtures", name)

api_routes <- c(
  "/members"       = "members.json",
  "/debates"       = "debates.json",
  "/divisions"     = "divisions.json",
  "/questions"     = "questions.json",
  "/legislation"   = "legislation.json",
  "/constituencies"= "constituencies.json",
  "/houses"        = "houses.json",
  "/parties"       = "parties.json"
)

# Serve fixtures for api.oireachtas.ie requests (and `xml` for any
# data.oireachtas.ie request). Returns an environment whose `$urls` records the
# URLs requested, for assertions. The response cache is cleared first so tests
# never see each other's data.
local_api_fixtures <- function(routes = api_routes, xml = NULL, env = parent.frame()) {
  suppressMessages(oir_cache_clear())
  seen <- new.env()
  seen$urls <- character(0)
  httr2::local_mocked_responses(function(req) {
    seen$urls <- c(seen$urls, req$url)
    if (grepl("^https://data.oireachtas.ie", req$url)) {
      if (is.null(xml)) stop("no XML fixture supplied for ", req$url)
      return(httr2::response(status_code = 200L, body = charToRaw(xml)))
    }
    path <- sub("\\?.*$", "", sub("^https://api.oireachtas.ie/v1", "", req$url))
    file <- routes[[path]]
    if (is.null(file)) stop("no fixture for ", path)
    # Pagination: the fixture is the first page; every later page is empty
    if (grepl("skip=[1-9]", req$url)) {
      return(httr2::response(
        status_code = 200L,
        headers     = list(`content-type` = "application/json"),
        body        = charToRaw('{"head":{"counts":{}},"results":[]}')
      ))
    }
    httr2::response(
      status_code = 200L,
      headers     = list(`content-type` = "application/json"),
      body        = readBin(fixture_path(file), "raw", file.size(fixture_path(file)))
    )
  }, env = env)
  seen
}
