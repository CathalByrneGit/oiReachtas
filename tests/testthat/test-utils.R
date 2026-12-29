test_that(".oir_validate_date accepts valid dates", {
  expect_invisible(.oir_validate_date("2023-01-15", "test_date"))
  expect_invisible(.oir_validate_date(NULL, "test_date"))
})

test_that(".oir_validate_date rejects invalid formats", {
  expect_error(.oir_validate_date("15-01-2023", "test_date"), class = "oireachtas_invalid_date")
  expect_error(.oir_validate_date("2023/01/15", "test_date"), class = "oireachtas_invalid_date")
  expect_error(.oir_validate_date("not-a-date",  "test_date"), class = "oireachtas_invalid_date")
})

test_that(".oir_pagination returns correct list", {
  p <- .oir_pagination(limit = 10L, skip = 20L)
  expect_equal(p$limit, 10L)
  expect_equal(p$skip,  20L)
})

test_that(".oir_validate_date rejects impossible calendar dates and non-scalars", {
  expect_error(.oir_validate_date("2023-13-45"), class = "oireachtas_invalid_date")
  expect_error(.oir_validate_date("2023-02-30"), class = "oireachtas_invalid_date")
  expect_error(.oir_validate_date(c("2023-01-01", "2023-01-02")), class = "oireachtas_invalid_date")
  expect_error(.oir_validate_date(NA_character_), class = "oireachtas_invalid_date")
})

test_that(".oir_chamber_param drops empty values", {
  expect_null(.oir_chamber_param(""))
  expect_null(.oir_chamber_param(NULL))
  expect_equal(.oir_chamber_param("dail"), "dail")
})

test_that(".oir_add_months clamps the day instead of overflowing", {
  expect_equal(.oir_add_months(as.Date("2023-01-31"), 1), as.Date("2023-02-28"))
  expect_equal(.oir_add_months(as.Date("2024-01-31"), 1), as.Date("2024-02-29"))
  expect_equal(.oir_add_months(as.Date("2023-11-15"), 3), as.Date("2024-02-15"))
  expect_equal(.oir_add_months(as.Date("2023-12-01"), 1), as.Date("2024-01-01"))
})

test_that(".oir_get_all stops using the API's reported total, not page size", {
  calls <- 0L
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    calls <<- calls + 1L
    # API silently caps the page at 2 although limit = 50 was requested
    list(head = list(counts = list(resultCount = 5L)),
         results = as.list(seq(params$skip + 1L, min(params$skip + 2L, 5L))))
  })
  r <- .oir_get_all("/x", limit = 50L)
  expect_length(r, 5L)
  expect_equal(calls, 3L)
})

test_that(".oir_get_all returns partial results with a warning on mid-pagination error", {
  calls <- 0L
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    calls <<- calls + 1L
    if (calls == 1L) list(head = list(counts = list(resultCount = 10L)), results = as.list(1:2))
    else rlang::abort("boom", class = "oireachtas_api_error")
  })
  expect_warning(r <- .oir_get_all("/x", limit = 2L), "Pagination stopped")
  expect_length(r, 2L)
})

test_that("fetch_windowed builds contiguous, non-overlapping windows", {
  seen <- list()
  fn <- function(date_start, date_end, ...) {
    seen[[length(seen) + 1L]] <<- c(date_start, date_end)
    tibble::tibble(s = date_start)
  }
  r <- fetch_windowed(fn, "2023-01-31", "2023-08-15", window_months = 3L)
  expect_equal(seen[[1]], c("2023-01-31", "2023-04-29"))
  starts <- as.Date(vapply(seen, `[`, "", 1L)); ends <- as.Date(vapply(seen, `[`, "", 2L))
  expect_equal(starts[-1], ends[-length(ends)] + 1L)
  expect_equal(ends[length(ends)], as.Date("2023-08-15"))
  expect_equal(nrow(r), length(seen))
})

test_that("fetch_windowed warns once listing failed windows, or stops on request", {
  fn <- function(date_start, date_end, ...) {
    if (date_start >= "2023-04-01") stop("nope")
    tibble::tibble(s = date_start)
  }
  expect_warning(r <- fetch_windowed(fn, "2023-01-01", "2023-09-30", window_months = 3L),
                 "2 of 3 window")
  expect_equal(nrow(r), 1L)
  expect_error(fetch_windowed(fn, "2023-01-01", "2023-09-30", on_error = "stop"), "nope")
  expect_error(fetch_windowed(fn, "2023-02-01", "2023-01-01"), class = "oireachtas_invalid_date")
  expect_error(fetch_windowed(fn, "2023-01-01", "2023-02-01", window_months = 0),
               class = "oireachtas_invalid_param")
})

test_that(".oir_get_all warns when the API's 10,000-record cap is reached", {
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    list(head = list(counts = list(resultCount = 10000L)),
         results = as.list(seq_len(params$limit)))
  })
  expect_warning(r <- .oir_get_all("/x", limit = 5000L), "truncated")
  expect_length(r, 10000L)
})

test_that("dates may be passed as Date/POSIXct and are sent as ISO strings", {
  expect_equal(.oir_validate_date(as.Date("2023-01-15")), "2023-01-15")
  expect_equal(.oir_validate_date(as.POSIXct("2023-01-15 10:00:00", tz = "UTC")), "2023-01-15")
  expect_error(.oir_validate_date(as.Date(NA)), class = "oireachtas_invalid_date")
  expect_error(.oir_validate_date(as.Date(c("2023-01-01", "2023-01-02"))),
               class = "oireachtas_invalid_date")

  captured <- NULL
  local_mocked_bindings(.oir_get = function(endpoint, params) {
    captured <<- params
    list(results = list())
  })
  get_debates(date_start = as.Date("2021-08-27"), date_end = as.Date("2021-12-31"))
  expect_equal(captured$date_start, "2021-08-27")
  expect_equal(captured$date_end, "2021-12-31")
  get_questions(date_start = as.Date("2021-08-27"))
  expect_equal(captured$date_start, "2021-08-27")
})

test_that("fetch_windowed accepts Date bounds", {
  fn <- function(date_start, date_end, ...) tibble::tibble(s = date_start, e = date_end)
  r <- fetch_windowed(fn, as.Date("2023-01-01"), as.Date("2023-04-30"), window_months = 2)
  expect_equal(r$s, c("2023-01-01", "2023-03-01"))
  expect_equal(r$e, c("2023-02-28", "2023-04-30"))
})
