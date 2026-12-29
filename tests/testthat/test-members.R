test_that("get_members validates date parameters", {
  expect_error(
    get_members(date_start = "01/01/2023"),
    class = "oireachtas_invalid_date"
  )
  expect_error(
    get_members(date_end = "2023-1-1"),
    class = "oireachtas_invalid_date"
  )
})

test_that(".parse_members_core returns empty tibble for empty input", {
  result <- .parse_members_core(list())
  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0L)
})

test_that(".parse_members_core returns typed columns and tolerates gaps", {
  items <- list(
    list(member = list(memberCode = "A.D.2020-02-08", fullName = "A One",
                       dateOfDeath = "2021-05-01")),
    list(member = list(memberCode = "B.D.2020-02-08"))
  )
  r <- .parse_members_core(items)
  expect_equal(nrow(r), 2L)
  expect_s3_class(r$date_of_death, "Date")
  expect_true(is.na(r$date_of_death[2]))
  expect_true(is.na(r$full_name[2]))
})

test_that(".parse_member_parties handles missing dates/constituencies and row-binds", {
  party <- function(code, start = NULL, end = NULL) {
    list(party = list(partyCode = code, showAs = code,
                      dateRange = list(start = start, end = end)))
  }
  items <- list(
    list(member = list(memberCode = "A", memberships = list(
      list(membership = list(
        represents = list(list(represent = list(showAs = "Dublin"))),
        house = list(chamberType = "house", houseNo = "33"),
        parties = list(party("FF", "2020-02-08", "2021-01-01"), party("IND", "2021-01-02"))
      )),
      list(membership = list(represents = list(),
                             house = list(chamberType = "house", houseNo = "32"),
                             parties = list(party("FG", "2016-01-01"))))
    )))
  )
  r <- .parse_member_parties(items)
  expect_equal(nrow(r), 3L)
  expect_s3_class(r$start_date, "Date")
  expect_s3_class(r$end_date, "Date")
  expect_equal(r$end_date[1], as.Date("2021-01-01"))
  expect_true(all(is.na(r$end_date[2:3])))
  expect_true(is.na(r$constituency[3]))
  expect_type(r$house_no, "integer")
})

test_that("member codes are prefixed with the member URI path", {
  expect_equal(.oir_member_uri("X.D.1"), "/ie/oireachtas/member/id/X.D.1")
  expect_equal(.oir_member_uri("/ie/oireachtas/member/id/X.D.1"),
               "/ie/oireachtas/member/id/X.D.1")
  expect_equal(.oir_member_uri(c("A", "/ie/oireachtas/member/id/B")),
               c("/ie/oireachtas/member/id/A", "/ie/oireachtas/member/id/B"))
  expect_null(.oir_member_uri(NULL))
})
