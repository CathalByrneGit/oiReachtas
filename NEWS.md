# oiReachtas 0.2.0

## New functions
* `get_current_party()` returns one row per member with their most recent party,
  in a single request (replaces one `get_member_parties()` call per member).
* `get_division_votes()` returns one row per member vote. It accepts many
  divisions at once and fetches each sitting day only once.
* `get_debate_text()` accepts a vector of URIs, adding a `debate_uri` column and
  a progress bar in interactive sessions.
* `fetch_windowed()` splits long date ranges to stay under the API's
  10,000-record cap; a failed window now yields one summary warning (or an
  error with `on_error = "stop"`), and month stepping no longer drifts.

## Bug fixes
* `get_questions(question_type = )` was silently ignored by the API (the filter
  is `qtype`), so "written" questions also contained oral ones.
* `get_divisions(house_no = )` was ignored by the API; it is now sent as
  `chamber_id` (or applied to the result when no `chamber` is given).
* API errors crashed with an unhelpful message because a reserved rlang field
  name was used; they now raise `oireachtas_api_error` with `$status` and
  `$response_body`.
* Requests now send the package user agent and a timeout, and connection
  failures are retried.
* Disabling the cache (`oiReachtas.cache_max_age = 0`) no longer breaks
  `oir_cache_clear()` / `oir_cache_info()`.
* Parsers return fixed column types, so rows with missing values no longer make
  `bind_rows()` fail; sparse bills, divisions and members no longer error.
* Typos fixed: `comitteeCode`, `llongTitleEn`, `counts_countributor`.
* An empty transcript returns a zero-row tibble instead of `NULL`.
* `get_houses()` no longer documents a `house_no` argument it does not have.
* A fetch that reaches the API's 10,000-record cap now warns that the result is
  probably truncated.

* Date arguments (`date_start`, `date_end`, `date`) now also accept `Date` and
  `POSIXct` values, so dates from an earlier result can be passed straight back
  in. They are sent to the API as `YYYY-MM-DD`.

## Breaking changes
* Column renames: `member_id_ta` -> `members_id_ta` and `committeeCode` ->
  `committee_code` (divisions); `counts_countributor` -> `counts_contributor`
  (debates); `house_num` -> `house_no` (legislation). The duplicate `title`
  column in divisions was dropped.
* Date columns are now `Date`, and `house_no` / counts / `question_no` /
  `bill_no` are integers.
* `get_legislation()` no longer sends every `bill_status` by default.
* `get_member_parties()` gained `limit` and `skip`.

## Improvements
* Opt-in persistent cache: `options(oiReachtas.cache_dir = "<dir>")`.
* The package is quiet by default; `options(oiReachtas.verbose = TRUE)` logs
  requests.
* Retry/backoff now uses `httr2::req_retry()` (honours `Retry-After`).
* Offline tests built from recorded API responses; GitHub Actions
  `R CMD check` workflow.
* New `agenda-shift` article comparing written questions in 2017 and 2026
  (immigration, cost of living, law and order and other themes, by party,
  continuing versus new members, and the framing of immigration questions).
  It reads a saved summary (`inst/extdata/agenda-shift-results.rds`) built by
  `data-raw/agenda-shift.R`, because fetching two full years takes about 8
  minutes.
* Documentation site built with litedown (`site/_litedown.yml`, deployed to
  GitHub Pages by `.github/workflows/github-pages.yml`); the vignettes now use
  the litedown engine. The `legislative-tracking`, `voting-cohesion` and `member-profiling`
  articles are executed against the live API when the site is built
  (`OIREACHTAS_LIVE=true`), so they show real output and plots; the site build
  falls back to static code if the API is unreachable.
* Vignettes use `fetch_windowed()` and `get_current_party()`.

# oiReachtas 0.1.0

* Initial version.
