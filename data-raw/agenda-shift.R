# Builds inst/extdata/agenda-shift-results.rds, the summary behind the
# "agenda-shift" article. Fetching two full years of written questions takes
# about 8 minutes, so the article reads this saved summary instead of calling
# the API when the site is built.
#
# Re-run from the package root:  Rscript data-raw/agenda-shift.R
# Raw questions are cached in data-raw/questions-<year>.rds (git-ignored).

suppressMessages({library(dplyr); library(tidyr); library(stringr)})
devtools::load_all(quiet = TRUE)
set.seed(11)

years   <- c(early = 2017L, late = 2026L)   # 32nd and 34th Dail
houses  <- c(`2017` = 32L, `2026` = 34L)
min_n   <- 800                              # smallest party shown (questions)

# ---- 1. questions -----------------------------------------------------------
get_year <- function(y) {
  f <- file.path("data-raw", sprintf("questions-%d.rds", y))
  if (file.exists(f)) return(readRDS(f))
  d1 <- sprintf("%d-01-01", y)
  d2 <- min(as.Date(sprintf("%d-12-31", y)), Sys.Date())
  q <- fetch_windowed(get_questions, date_start = d1, date_end = format(d2),
                      window_months = 1, question_type = "written",
                      limit = 500, all_pages = TRUE)
  saveRDS(q, f)
  q
}
q <- bind_rows(lapply(years, \(y) get_year(y) |> mutate(yr = y, house_no = houses[[as.character(y)]])))

# ---- 2. strip the boilerplate before the question itself --------------------
# "12. Deputy A B asked the Minister for <full ministry title> <question>".
# Ministry titles contain words we later count ("Migration", "Equality"), so
# titles are mined from the data (modal word prefix per year/department).
q$text <- q$show_as |> str_squish() |> str_replace("^\\d+\\.\\s*Deputy .+? asked the ", "")
title_of <- function(txt) {
  w <- lapply(str_split(txt, "\\s+"), \(x) head(x, 14)); out <- character()
  for (i in 1:14) {
    ws <- vapply(w, \(x) if (length(x) >= i) x[i] else NA_character_, "")
    tb <- sort(table(ws), decreasing = TRUE)
    if (!length(tb) || tb[[1]] / length(ws) < 0.6) break
    out <- c(out, names(tb)[1])
  }
  paste(out, collapse = " ")
}
titles <- q |> group_by(yr, department) |> filter(n() > 50) |>
  summarise(title = title_of(text), .groups = "drop") |> filter(nzchar(title))
all_titles <- unique(c(titles$title, "Minister for Justice and Equality", "Minister for Justice"))
all_titles <- all_titles[order(-nchar(all_titles))]
strip_title <- function(x) {
  x <- sub("^(Tánaiste|Taoiseach) and ", "", x)
  for (t in all_titles) if (startsWith(x, t)) return(str_squish(substr(x, nchar(t) + 1, nchar(x))))
  x
}
q$text <- vapply(q$text, strip_title, "", USE.NAMES = FALSE)

# ---- 3. party at the time of the question -----------------------------------
spells <- bind_rows(lapply(unname(houses), \(h)
  get_member_parties(chamber = "dail", house_no = h, all_pages = TRUE)))
q <- q |>
  left_join(select(spells, member_id, house_no, party_name, start_date, end_date),
            by = c("member_uri" = "member_id", "house_no"), relationship = "many-to-many") |>
  filter(is.na(start_date) | (date >= start_date & (is.na(end_date) | date <= end_date))) |>
  distinct(question_id, .keep_all = TRUE) |>
  mutate(party_name = case_when(
    party_name == "Anti-Austerity Alliance - People Before Profit" ~ "People Before Profit-Solidarity",
    TRUE ~ party_name))

# ---- 4. dictionaries --------------------------------------------------------
themes <- c(
  "Immigration & asylum" = "asylum|migrant|migration|immigra|refugee|international protection|ipas|direct provision|deport|undocumented|temporary protection|unaccompanied minor",
  "Law & order" = "garda|crime|criminal|anti-social|antisocial|assault|burglar|prison|sentenc|policing|knife|drug dealing|gangland",
  "Equality & identity" = "gender identity|lgbt|transgender|trans people|racis|hate crime|hate speech|discriminat|abortion|termination of pregnancy|gender recognition",
  "Housing" = "housing|homeless|tenant|landlord|rent pressure|social housing|mortgage|first-time buyer|vacant|derelict",
  "Cost of living" = "cost of living|electricity|energy price|fuel|inflation|price of|prices|affordab|childcare cost|utility",
  "Tax & business" = "\\btax|\\bvat\\b|\\busc\\b|corporation|enterprise|\\bsme|small business|start-?up|business",
  "Welfare & pensions" = "pension|social welfare|carer|jobseeker|allowance|disability payment|means test|supplement",
  "Government waste & failure" = "wasted|waste of|wastage|overrun|consultanc|cover-?up|scandal|value for money|taxpayer"
)
frames <- c(
  "Welfare & rights of applicants" = "welfare|wellbeing|well-being|vulnerab|trafficking|children in|suicide|mental health|legal aid|english (language )?class|integration|language class|family reunification|human rights|inhumane|conditions in|abuse|exploitation|resettle|relocat|humanitarian|school place|medical card|right to work|work permit|labour market access",
  "Cost, contracts & accountability" = "cost|expenditure|contract|procure|tender|spent|spend|value for money|audit|compliance|profit|fee|payment to|paid to|budget|overrun",
  "Enforcement & control" = "deport|removal|illegal|undocumented|border|vetting|security|criminal|abuse of|fraud|safe countr|return(ed|s)? (to|of)|refused|rejected|revoke|detention|detain|checks|identity document|bogus",
  "Accommodation & local impact" = "accommodat|centre|hotel|ipas|direct provision|tented|tent|community|local|planning|site|county|capacity|beds|pressure on"
)
low <- str_to_lower(q$text)
for (n in names(themes)) q[[n]] <- grepl(themes[[n]], low)
for (n in names(frames)) q[[n]] <- grepl(frames[[n]], low) & q[["Immigration & asylum"]]

# ---- 5. summaries -----------------------------------------------------------
long <- q |> select(yr, member_uri, party_name, all_of(names(themes))) |>
  pivot_longer(all_of(names(themes)), names_to = "theme", values_to = "hit")

overall <- long |> group_by(theme, yr) |>
  summarise(p = mean(hit), n = n(), .groups = "drop") |>
  mutate(per1000 = 1000 * p, se = 1000 * sqrt(p * (1 - p) / n),
         lo = per1000 - 1.96 * se, hi = per1000 + 1.96 * se)

by_party <- long |> group_by(theme, yr, party_name) |>
  summarise(per1000 = 1000 * mean(hit), n = n(), .groups = "drop") |> filter(n >= min_n)

ownership <- q |> group_by(yr, party_name) |>
  summarise(n = n(), imm = sum(`Immigration & asylum`), .groups = "drop") |>
  group_by(yr) |> mutate(share_questions = 100 * n / sum(n), share_immigration = 100 * imm / sum(imm)) |>
  ungroup() |> filter(n >= min_n)

# members who asked >= 40 questions in both years
continuing_ids <- q |> count(member_uri, yr) |> filter(n >= 40) |>
  count(member_uri) |> filter(n == 2) |> pull(member_uri)
continuing <- long |> mutate(group = if_else(member_uri %in% continuing_ids,
                                             "Continuing members", "Everyone else")) |>
  group_by(group, theme, yr) |> summarise(per1000 = 1000 * mean(hit), .groups = "drop")

imm <- filter(q, `Immigration & asylum`)
frame_long <- imm |> select(yr, party_name, all_of(names(frames))) |>
  pivot_longer(all_of(names(frames)), names_to = "frame", values_to = "hit")
frames_overall <- frame_long |> group_by(frame, yr) |>
  summarise(pct = 100 * mean(hit), n = n(), .groups = "drop")
frames_party <- frame_long |> filter(yr == max(years)) |> group_by(party_name) |>
  filter(n() / length(names(frames)) >= 150) |> group_by(frame, party_name) |>
  summarise(pct = 100 * mean(hit), n = n(), .groups = "drop")

samples <- imm |> group_by(yr) |> slice_sample(n = 6) |> ungroup() |>
  mutate(text = str_trunc(text, 220)) |> select(yr, party_name, text)

results <- list(
  built = Sys.Date(), n_questions = count(q, yr), date_range = q |> group_by(yr) |> summarise(from = min(date), to = max(date)),
  n_continuing = length(continuing_ids), min_party_questions = min_n,
  themes = themes, frames = frames,
  overall = overall, by_party = by_party, ownership = ownership,
  continuing = continuing, frames_overall = frames_overall, frames_party = frames_party,
  samples = samples
)
saveRDS(results, "inst/extdata/agenda-shift-results.rds", compress = "xz")
cat("Saved inst/extdata/agenda-shift-results.rds",
    format(file.size("inst/extdata/agenda-shift-results.rds"), big.mark = ","), "bytes\n")
