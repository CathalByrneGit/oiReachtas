# Parsers for the remaining endpoints ----------------------------------------

test_that(".parse_debates reads counts, committee code and dates", {
  items <- list(
    list(debateRecord = list(
      uri = "u1", debateType = "dail", date = "2023-01-17",
      house = list(houseNo = "33", committeeCode = "pac", showAs = "33rd Dáil"),
      counts = list(questionCount = 2L, billCount = 1L, contributorCount = 18L),
      formats = list(xml = list(uri = "x1")))),
    list(debateRecord = list(uri = "u2", date = "2023-01-18"))
  )
  r <- .parse_debates(items)
  expect_equal(nrow(r), 2L)
  expect_equal(r$committee_code[1], "pac")
  expect_equal(r$counts_contributor[1], 18L)
  expect_s3_class(r$date, "Date")
  expect_true(is.na(r$house_no[2]))
  expect_false("counts_countributor" %in% names(r))
})

test_that(".parse_divisions is robust to missing fields and keeps types", {
  full <- list(division = list(
    uri = "d1", date = "2023-01-01", outcome = "Carried", isBill = TRUE,
    voteId = "vote_1", house = list(houseNo = "33"),
    tallies = list(
      taVotes = list(tally = 2L, members = list(
        list(member = list(memberCode = "A")), list(member = list(memberCode = "B")))),
      nilVotes = list(tally = 0L, members = list()),
      staonVotes = list(tally = 0L, members = list()))))
  sparse <- list(division = list(uri = "d2"))
  r <- .parse_divisions(list(full, sparse))
  expect_equal(nrow(r), 2L)
  expect_equal(r$members_id_ta[1], "A;B")
  expect_true(is.logical(r$is_bill))
  expect_true(is.na(r$is_bill[2]))
  expect_type(r$count_ta, "integer")
  expect_true(is.na(r$count_ta[2]))
  expect_false(any(c("title", "committeeCode", "member_id_ta") %in% names(r)))
})

test_that("get_division_votes validates its input", {
  expect_error(get_division_votes(NULL), class = "oireachtas_invalid_param")
  expect_error(get_division_votes("not-a-uri"), class = "oireachtas_invalid_param")
})

test_that("get_division_votes returns one row per member vote", {
  uri <- "https://data.oireachtas.ie/ie/oireachtas/division/house/dail/34/2026-12-16/vote_286"
  m <- function(code) list(member = list(memberCode = code))
  local_mocked_bindings(
    .oir_get = function(endpoint, params) {
      expect_null(params$vote_id)
      expect_equal(params$date_start, "2026-12-16")
      expect_equal(params$house_no, "34")
      list(head = list(counts = list(resultCount = 1L)),
           results = list(list(division = list(
             uri = uri, date = "2026-12-16",
             tallies = list(taVotes = list(members = list(m("A"), m("B"))),
                            nilVotes = list(members = list(m("C"))),
                            staonVotes = list(members = list()))))))
    }
  )
  r <- get_division_votes(uri)
  expect_equal(r$member_id, c("A", "B", "C"))
  expect_equal(r$vote, c("ta", "ta", "nil"))
})

test_that(".parse_questions extracts the XML uri and integer question number", {
  items <- list(list(question = list(
    uri = "q1", questionType = "oral", questionNumber = 4, date = "2023-01-02",
    by = list(memberCode = "A", showAs = "A One"),
    debateSection = list(formats = list(xml = list(uri = "https://x/y.xml"))))))
  r <- .parse_questions(items)
  expect_equal(r$formats_xml, "https://x/y.xml")
  expect_equal(r$question_no, 4L)
  expect_s3_class(r$date, "Date")
})

test_that(".parse_legislation copes with empty stages/dates/sponsors", {
  rich <- list(bill = list(
    uri = "b1", billNo = "5", billYear = "2022", status = "Enacted",
    shortTitleEn = "Short", longTitleEn = "Long",
    sponsors = list(
      list(sponsor = list(by = list(showAs = "Second"), isPrimary = FALSE)),
      list(sponsor = list(by = list(showAs = "First"), isPrimary = TRUE))),
    stages = list(
      list(event = list(dates = list(list(date = "2022-06-01")))),
      list(event = list(dates = list(list(date = "2022-03-01"))))),
    mostRecentStage = list(event = list(showAs = "Signed", house = list(houseNo = "33"),
                                        dates = list(list(date = "2022-07-01"))))))
  bare <- list(bill = list(uri = "b2"))
  r <- .parse_legislation(list(rich, bare))
  expect_equal(nrow(r), 2L)
  expect_equal(r$sponsors_name[1], "First;Second")
  expect_equal(r$date_introduced[1], as.Date("2022-03-01"))
  expect_equal(r$details[1], "Long")
  expect_true(is.na(r$date_introduced[2]))
  expect_equal(r$bill_no[1], 5L)
})

test_that(".parse_constituencies does not print and returns typed columns", {
  items <- list(list(constituency = list(uri = "c1", showAs = "Dublin", representType = "constituency"),
                     house = list(houseCode = "dail", houseNo = "33")))
  expect_silent(r <- .parse_constituencies(items))
  expect_equal(r$house_no, 33L)
})

test_that(".parse_houses and .parse_parties return typed columns", {
  h <- .parse_houses(list(list(house = list(uri = "h", houseNo = "33",
                                            dateRange = list(start = "2020-02-20")))))
  expect_s3_class(h$date_start, "Date")
  expect_true(is.na(h$date_end))
  p <- .parse_parties(list(list(party = list(uri = "p", partyCode = "FF", showAs = "FF"),
                                house = list(houseNo = "33"))))
  expect_equal(p$house_no, 33L)
})

test_that("get_houses has no house_no argument", {
  expect_false("house_no" %in% names(formals(get_houses)))
})

test_that("get_debates sends each parameter once", {
  captured <- NULL
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    captured <<- params
    list(results = list())
  })
  get_debates(chamber = "dail", debate_id = "d", member_id = "X.D.1")
  expect_equal(sum(names(captured) == "debate_id"), 1L)
  expect_equal(captured$member_id, "/ie/oireachtas/member/id/X.D.1")
})

test_that("get_legislation sends no bill_status by default", {
  captured <- NULL
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    captured <<- params
    list(results = list())
  })
  get_legislation()
  expect_null(captured$bill_status)
})

test_that("get_questions sends the API's `qtype` filter, not `question_type`", {
  captured <- NULL
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    captured <<- params
    list(results = list())
  })
  get_questions(question_type = "written")
  expect_equal(captured$qtype, "written")
  expect_null(captured$question_type)
})

test_that("get_divisions turns house_no + chamber into chamber_id", {
  captured <- NULL
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    captured <<- params
    list(results = list())
  })
  get_divisions(chamber = "dail", house_no = 34)
  expect_equal(captured$chamber_id, "/ie/oireachtas/house/dail/34")
  expect_null(captured$house_no)
  expect_null(captured$chamber)
})

test_that("get_divisions filters client-side on house_no when there is no chamber", {
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    expect_null(params$chamber_id)
    mk <- function(no) list(division = list(uri = paste0("d", no), house = list(houseNo = no)))
    list(results = list(mk("33"), mk("34"), mk("34")))
  })
  r <- get_divisions(house_no = 34)
  expect_equal(nrow(r), 2L)
  expect_true(all(r$house_no == 34L))
})
