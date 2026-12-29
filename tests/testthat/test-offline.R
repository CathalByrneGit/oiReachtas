# End-to-end tests through the real HTTP layer using recorded API responses ----
# (re-record with tests/testthat/fixtures/record-fixtures.R)

test_that("get_members parses a recorded /members response", {
  seen <- local_api_fixtures()
  r <- get_members(chamber = "dail", house_no = 34, limit = 2L)
  expect_s3_class(r, "tbl_df")
  expect_equal(nrow(r), 2L)
  expect_named(r, c("member_code", "full_name", "first_name", "last_name",
                    "gender", "date_of_death", "uri"))
  expect_s3_class(r$date_of_death, "Date")
  expect_match(seen$urls[1], "/members?", fixed = TRUE)
  expect_match(seen$urls[1], "chamber=dail", fixed = TRUE)
  expect_match(seen$urls[1], "house_no=34", fixed = TRUE)
})

test_that("get_member_parties parses memberships into typed long rows", {
  local_api_fixtures()
  r <- get_member_parties(chamber = "dail", house_no = 34, limit = 2L)
  expect_true(all(c("member_id", "party_code", "constituency", "house_no",
                    "start_date", "end_date") %in% names(r)))
  expect_type(r$house_no, "integer")
  expect_s3_class(r$start_date, "Date")
})

test_that("every list endpoint round-trips a recorded response", {
  local_api_fixtures()
  checks <- list(
    debates        = list(get_debates(chamber = "dail", limit = 2L),
                          c("debate_id", "committee_code", "counts_contributor", "formats_xml")),
    divisions      = list(get_divisions(chamber = "dail", house_no = 34, limit = 2L),
                          c("division_id", "members_id_ta", "count_ta", "is_bill")),
    questions      = list(get_questions(limit = 2L),
                          c("question_id", "question_no", "member_uri", "formats_xml")),
    legislation    = list(get_legislation(bill_status = "Current", limit = 2L),
                          c("bill_id", "sponsors_name", "date_introduced")),
    constituencies = list(get_constituencies(chamber = "dail", house_no = 34, limit = 2L),
                          c("panel_id", "name", "house_no")),
    houses         = list(get_houses(chamber = "dail", limit = 2L),
                          c("house_id", "show_as", "date_start")),
    parties        = list(get_parties(chamber = "dail", house_no = 34, limit = 2L),
                          c("party_id", "party_code", "house_no"))
  )
  for (nm in names(checks)) {
    r <- checks[[nm]][[1]]
    expect_s3_class(r, "tbl_df")
    expect_gt(nrow(r), 0L)
    expect_true(all(checks[[nm]][[2]] %in% names(r)), info = nm)
  }
})

test_that("all_pages stops cleanly when a later page is empty", {
  seen <- local_api_fixtures()
  r <- get_houses(chamber = "dail", limit = 2L, all_pages = TRUE)
  expect_gt(nrow(r), 0L)
  expect_length(seen$urls, 2L)               # page 1 + the empty page 2
  expect_match(seen$urls[2], "skip=2", fixed = TRUE)
})

test_that("parsed questions carry the qtype filter on the wire", {
  seen <- local_api_fixtures()
  get_questions(question_type = "written", limit = 2L)
  expect_match(seen$urls[1], "qtype=written", fixed = TRUE)
  expect_false(grepl("question_type", seen$urls[1], fixed = TRUE))
})

# ---------------------------------------------------------------------------
# get_current_party
# ---------------------------------------------------------------------------

test_that(".latest_party returns one row per member, preferring open spells", {
  pd <- tibble::tibble(
    member_id  = c("A", "A", "A", "B", "B"),
    party_code = c("FF", "IND", "FG", "SF", "SF"),
    house_no   = c(33L, 33L, 32L, 33L, 33L),
    start_date = as.Date(c("2020-02-08", "2021-01-02", "2016-01-01", "2020-02-08", "2022-01-01")),
    end_date   = as.Date(c("2021-01-01", NA, "2020-01-01", "2021-12-31", NA))
  )
  r <- .latest_party(pd, house_no = 33)
  expect_equal(nrow(r), 2L)
  expect_equal(r$party_code[r$member_id == "A"], "IND")     # open-ended wins
  expect_equal(r$start_date[r$member_id == "B"], as.Date("2022-01-01"))
  # a member who only sat in another house is dropped when filtering by house
  expect_equal(nrow(.latest_party(pd, house_no = 32)), 1L)
  expect_equal(nrow(.latest_party(pd)), 2L)
  expect_equal(nrow(.latest_party(pd[0, ])), 0L)
})

test_that("get_current_party fetches once and can attach names", {
  seen <- local_api_fixtures()
  r <- get_current_party(house_no = 34)
  expect_equal(anyDuplicated(r$member_id), 0L)
  expect_true(all(c("member_id", "party_code", "party_name") %in% names(r)))
  n_party_requests <- length(seen$urls)

  seen2 <- local_api_fixtures()
  rn <- get_current_party(house_no = 34, with_names = TRUE)
  expect_true("member_name" %in% names(rn))
  expect_equal(names(rn)[2], "member_name")
  expect_gt(length(seen2$urls), n_party_requests)           # extra /members call
})

# ---------------------------------------------------------------------------
# Vectorised helpers
# ---------------------------------------------------------------------------

test_that("get_division_votes accepts many divisions and batches by day", {
  seen <- local_api_fixtures()
  fx   <- jsonlite::read_json(fixture_path("divisions.json"))
  uris <- vapply(fx$results, function(i) i$division$uri, "")
  expect_length(uris, 2L)

  r <- get_division_votes(uris)
  expect_named(r, c("division_id", "date", "member_id", "vote"))
  expect_setequal(unique(r$division_id), uris)
  expect_true(all(r$vote %in% c("ta", "nil", "staon")))
  expect_s3_class(r$date, "Date")
  # both divisions share a sitting day -> one paged fetch (page + empty page)
  expect_length(seen$urls, 2L)

  expect_equal(nrow(get_division_votes(uris[1])), sum(r$division_id == uris[1]))
  expect_equal(nrow(get_division_votes(paste0(uris[1], "_missing"))), 0L)
})

test_that("get_division_votes validates input and reports failed days", {
  expect_error(get_division_votes(character(0)), class = "oireachtas_invalid_param")
  expect_error(get_division_votes(c("a", NA)),   class = "oireachtas_invalid_param")

  local_mocked_bindings(.oir_fetch = function(...) stop("boom"))
  uri <- "https://data.oireachtas.ie/ie/oireachtas/division/house/dail/34/2026-12-16/vote_1"
  expect_warning(r <- get_division_votes(uri), "1 day\\(s\\) failed")
  expect_equal(nrow(r), 0L)
  expect_error(get_division_votes(uri, on_error = "stop"), "boom")
})

transcript_xml <- function(text) {
  sprintf('<akomaNtoso xmlns="http://docs.oasis-open.org/legaldocml/ns/akn/3.0">
  <debate><debateBody><debateSection eId="s1"><heading>H</heading>
    <speech by="#X"><from>X:</from><p>%s</p></speech></debateSection></debateBody></debate>
  </akomaNtoso>', text)
}

test_that("get_debate_text accepts several URIs and tags each row with its source", {
  suppressMessages(oir_cache_clear())
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200L, body = charToRaw(transcript_xml(basename(req$url))))
  })
  u <- c("https://data.oireachtas.ie/a.xml", "https://data.oireachtas.ie/b.xml")
  r <- get_debate_text(u)
  expect_equal(names(r)[1], "debate_uri")
  expect_equal(r$debate_uri, u)
  expect_equal(r$text, c("a.xml", "b.xml"))
  # a single URI keeps the original, un-tagged shape
  expect_false("debate_uri" %in% names(get_debate_text(u[1])))
})

test_that("get_debate_text skips failing transcripts with one summary warning", {
  suppressMessages(oir_cache_clear())
  httr2::local_mocked_responses(function(req) {
    if (grepl("bad", req$url)) {
      httr2::response(status_code = 404L, body = charToRaw("{}"),
                      headers = list(`content-type` = "application/json"))
    } else {
      httr2::response(status_code = 200L, body = charToRaw(transcript_xml("ok")))
    }
  })
  u <- c("https://data.oireachtas.ie/good.xml", "https://data.oireachtas.ie/bad.xml")
  expect_warning(r <- get_debate_text(u), "1 of 2 transcript")
  expect_equal(nrow(r), 1L)
  expect_error(get_debate_text(u, on_error = "stop"), class = "oireachtas_api_error")
  expect_error(get_debate_text(c("x", NA)), class = "oireachtas_invalid_param")
})

# ---------------------------------------------------------------------------
# Disk cache
# ---------------------------------------------------------------------------

test_that("the disk cache survives a 'restart' and caches XML as text", {
  dir <- withr::local_tempdir()
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    if (grepl("data.oireachtas.ie", req$url)) {
      httr2::response(status_code = 200L, body = charToRaw(transcript_xml("cached")))
    } else {
      httr2::response(status_code = 200L,
                      headers = list(`content-type` = "application/json"),
                      body = charToRaw('{"results":[1]}'))
    }
  })

  first <- oiReachtas:::.oir_init_cache(60, cache_dir = dir)
  first$get("/x", list(a = 1)); first$get("/x", list(a = 1))
  doc <- first$xml("https://data.oireachtas.ie/t.xml"); first$xml("https://data.oireachtas.ie/t.xml")
  expect_s3_class(doc, "xml_document")
  expect_equal(calls, 2L)                       # one JSON + one XML fetch

  # "restart": brand-new cache objects pointing at the same directory
  second <- oiReachtas:::.oir_init_cache(60, cache_dir = dir)
  expect_equal(second$get("/x", list(a = 1))$results[[1]], 1L)
  expect_s3_class(second$xml("https://data.oireachtas.ie/t.xml"), "xml_document")
  expect_equal(calls, 2L)                       # still served from disk
  expect_gt(length(second$cache$keys()), 0L)

  second$cache$reset()
  expect_equal(length(second$cache$keys()), 0L)
})
