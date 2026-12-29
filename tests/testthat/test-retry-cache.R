# Tests for retry logic and cache management -----------------------------------

json_resp <- function(body = '{"results":[]}', status = 200L, headers = list()) {
  httr2::response(
    status_code = status,
    headers = c(list(`content-type` = "application/json"), headers),
    body = charToRaw(body)
  )
}


test_that(".oir_get_raw throws oireachtas_api_error for 404", {
  httr2::local_mocked_responses(function(req) json_resp('{"message":"not found"}', 404L))
  expect_error(oiReachtas:::.oir_get_raw("/nonexistent"), class = "oireachtas_api_error")
})

# httr2's mock hook bypasses its retry loop, so the retry *policy* is verified
# on the built request instead of by counting mocked calls.
test_that("requests retry connection failures and transient statuses with backoff", {
  req <- withr::with_options(
    list(oiReachtas.max_retries = 2L, oiReachtas.retry_wait = 3),
    oiReachtas:::.oir_build_request("https://example.org/x")
  )
  pol <- req$policies
  expect_equal(pol$retry_max_tries, 3L)   # 1 attempt + 2 retries
  expect_true(pol$retry_on_failure)
  transient <- function(status) pol$retry_is_transient(json_resp("{}", status))
  expect_true(all(vapply(c(429L, 500L, 502L, 503L, 504L), transient, logical(1))))
  expect_false(any(vapply(c(200L, 400L, 404L), transient, logical(1))))
  expect_equal(c(pol$retry_backoff(1), pol$retry_backoff(2), pol$retry_backoff(3)),
               c(3, 6, 12))
})

test_that("a 429 response is surfaced as oireachtas_api_error once retries are spent", {
  httr2::local_mocked_responses(function(req) json_resp("{}", 429L))
  expect_error(oiReachtas:::.oir_get_raw("/test"), class = "oireachtas_api_error")
})

test_that("requests carry the package user agent and drop NULL params", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req
    json_resp()
  })
  oiReachtas:::.oir_get_raw("/members", list(chamber = "dail", house_no = NULL))
  expect_match(seen$options$useragent, "oiReachtas")
  expect_match(seen$url, "chamber=dail", fixed = TRUE)
  expect_false(grepl("house_no", seen$url))
})

test_that(".oir_get_xml_raw returns a parsed document", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200L, body = charToRaw("<a><b/></a>"))
  })
  doc <- oiReachtas:::.oir_get_xml_raw("/some/path.xml")
  expect_s3_class(doc, "xml_document")
})

test_that("the package is quiet unless oiReachtas.verbose is set", {
  httr2::local_mocked_responses(function(req) json_resp())
  expect_silent(oiReachtas:::.oir_get_raw("/test"))
  msgs <- withr::with_options(
    list(oiReachtas.verbose = TRUE),
    testthat::capture_messages(oiReachtas:::.oir_get_raw("/test"))
  )
  expect_true(any(grepl("GET", msgs)))
})

# ---------------------------------------------------------------------------
# Cache management
# ---------------------------------------------------------------------------

test_that("oir_cache_clear runs without error", {
  expect_message(oir_cache_clear(), regexp = "Cache cleared")
})

test_that("oir_cache_info returns a list with n_entries and keys", {
  info <- oir_cache_info()
  expect_type(info, "list")
  expect_named(info, c("n_entries", "keys"))
  expect_type(info$n_entries, "integer")
  expect_type(info$keys, "character")
})

test_that("disabling the cache gives unmemoised fetchers and a usable cache object", {
  off <- oiReachtas:::.oir_init_cache(0)
  expect_identical(off$get, oiReachtas:::.oir_get_raw)
  expect_equal(length(off$cache$keys()), 0L)
  expect_silent(off$cache$reset())

  on <- oiReachtas:::.oir_init_cache(60)
  expect_true(memoise::is.memoised(on$get))
  expect_true(is.function(on$xml))   # parses cached text on each call
})

test_that("API errors carry status and response_body", {
  httr2::local_mocked_responses(function(req) json_resp('{"message":"bad"}', 400L))
  err <- tryCatch(oiReachtas:::.oir_get_raw("/x"), error = identity)
  expect_s3_class(err, "oireachtas_api_error")
  expect_equal(err$status, 400L)
  expect_equal(err$response_body$message, "bad")
  expect_match(conditionMessage(err), "HTTP 400")
})

test_that("a non-JSON 200 response raises a clear, single-line oireachtas_api_error", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 200L,
                    headers = list(`content-type` = "text/html"),
                    body = charToRaw("<html>\n<body>Request blocked.\n  Please enable JavaScript</body></html>"))
  })
  err <- tryCatch(oiReachtas:::.oir_get_raw("/houses"), error = identity)
  expect_s3_class(err, "oireachtas_api_error")
  expect_equal(err$status, 200L)
  msg <- conditionMessage(err)
  expect_match(msg, "non-JSON response")
  expect_match(msg, "text/html")
  expect_match(msg, "Request blocked")
  expect_false(grepl("\n", msg, fixed = TRUE))   # single line for CI annotations
})
