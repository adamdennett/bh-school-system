# R/34_primary_forecast.R — can the primary intake model forecast?
# ======================================================================
# R/33 balances each school's attractiveness to that year's published
# preferences, so it recreates the past rather than predicting it. Here
# attractiveness is held from earlier years instead:
#
#   1. Out of sample. Attractiveness fixed at its geometric mean over a
#      training window (2016-2023, and the latest three years 2021-2023),
#      then 2024, 2025 and 2026 simulated with their actual schools,
#      admission numbers and number of applicants. Compared with the naive
#      forecast that each school gets what it got the year before (capped
#      at its admission number).
#   2. Forward. 2027 to 2029, with attractiveness held at its 2024-2026
#      mean, the 2026 schools and admission numbers, and applicants from
#      births: a September-to-August school year takes four months of
#      births from five years before entry and eight from four years
#      before (ONS births by local authority, Nomis NM_206_1, 2013-2025,
#      saved in the sibling school_value_added project), times the recent
#      ratio of first preferences to births. 2030 needs 2026 births and is
#      left out.
#
# Where applicants live in forecast years is the Census 2021 pattern of
# 0 to 4 year-olds, as for 2025 and 2026 in R/33. Middle Street Primary closed in
# August 2026, so the forecasts run without it; a second scenario keeps it open,
# for comparison.
#
# A named table of projected fill is written to data-raw/private/
# (gitignored); the published output is city-level and for schools
# already named publicly.
#
# Output: data/primary_forecast.rds
# ======================================================================

source(here::here("R", "00_core.R"))
ex <- parse(here::here("R", "33_primary_intake.R"))
stop_at <- which(vapply(ex, function(e) grepl("^message\\(\"Profiling", deparse(e)[1]), logical(1)))
for (e in ex[seq_len(stop_at - 1)]) eval(e, globalenv())
X <- bh_data("primary_intake.rds")
BETA <- X$beta
set.seed(20261206)

# Geometric mean attractiveness over a window, relative across schools.
# Schools absent from part of the window use the years they were open.
hold_W <- function(win) {
  m <- bind_rows(lapply(as.character(win), function(y)
    tibble(urn = names(X$W[[y]]), lw = log(X$W[[y]]) - mean(log(X$W[[y]]))))) |>
    group_by(urn) |> summarise(lw = mean(lw), .groups = "drop")
  setNames(exp(m$lw), m$urn)
}

# ---- 1. Out of sample, 2024-2026 --------------------------------------------
test_years <- 2024:2026
oos <- bind_rows(lapply(list(`2016-2023` = 2016:2023, `2021-2023` = 2021:2023), function(win) {
  W <- hold_W(win)
  bind_rows(lapply(c(2023, test_years), function(y) {
    py <- P$panel |> filter(year == y)
    run_year(py, W[as.character(py$urn)], BETA, RUNS)$school
  }))
}), .id = "window")

# Naive: what the school got last year, capped at this year's number.
# Hybrid: last year's offers plus the model's change from last year to
# this, with attractiveness held, capped at the admission number.
cmp <- P$panel |> arrange(urn, year) |> group_by(urn) |>
  mutate(naive = pmin(lag(offers), pan), last_offers = lag(offers), pan_changed = pan != lag(pan)) |>
  ungroup() |>
  left_join(oos |> filter(window == "2021-2023") |> select(year, urn, mod = offers_mod),
            by = c("year", "urn")) |>
  group_by(urn) |> arrange(year, .by_group = TRUE) |>
  mutate(hybrid = pmin(pan, pmax(0, last_offers + mod - lag(mod)))) |> ungroup() |>
  filter(year %in% test_years)

# Schools where something changed: their own admission number, or a school
# within 1.5 km closing since the year before.
closed_last <- P$panel |> group_by(urn) |> summarise(last = max(year), .groups = "drop") |>
  filter(last < max(P$panel$year))
near_closure <- function(u, y) {
  cl <- closed_last$urn[closed_last$last == y - 1]
  if (!length(cl)) return(FALSE)
  s <- P$sch |> filter(urn %in% c(u, cl))
  a <- s |> filter(urn == u); b <- s |> filter(urn %in% cl)
  any(sqrt((a$e - b$e)^2 + (a$n - b$n)^2) < 1500)
}
cmp$changed <- (cmp$pan_changed %in% TRUE) |
  mapply(near_closure, cmp$urn, cmp$year)

score <- function(d, pred) d |> summarise(
  r2 = cor(.data[[pred]], offers, use = "complete.obs")^2,
  mae = mean(abs(.data[[pred]] - offers), na.rm = TRUE),
  fill_r2 = cor(.data[[pred]] / pan, offers / pan, use = "complete.obs")^2,
  n = sum(!is.na(.data[[pred]]) & !is.na(offers)))
held <- oos |> filter(year %in% test_years)
oos_score <- bind_rows(lapply(list(`All schools` = function(d) d,
                                   `Where something changed` = function(d) filter(d, changed)), function(f) {
  cm <- f(cmp)
  hd <- held |> semi_join(cm, by = c("year", "urn"))
  bind_rows(
    hd |> group_by(window) |> group_modify(~ score(.x, "offers_mod")) |> ungroup() |>
      mutate(method = paste("Model, attractiveness held from", window)),
    score(cm, "naive") |> mutate(method = "Same as last year"),
    score(cm, "hybrid") |> mutate(method = "Last year plus the model's change"),
    score(X$retro |> semi_join(cm, by = c("year", "urn")), "offers_mod") |>
      mutate(method = "Model, attractiveness balanced to the year (not a forecast)"))
}), .id = "schools") |>
  select(schools, method, r2, mae, fill_r2, n)

# Three years ahead: attractiveness held from 2019-2021, forecasting
# 2024-2026, against each school's 2021 offers carried forward (capped at
# the admission number). Planning decisions are made this far ahead.
W3 <- hold_W(2019:2021)
held3 <- bind_rows(lapply(test_years, function(y) {
  py <- P$panel |> filter(year == y)
  W <- W3[as.character(py$urn)]
  W[is.na(W)] <- exp(mean(log(W3)))   # a school new since 2021 takes the average
  run_year(py, W, BETA, RUNS)$school
}))
cmp3 <- P$panel |> filter(year %in% test_years) |>
  left_join(P$panel |> filter(year == 2021) |> select(urn, offers21 = offers), by = "urn") |>
  mutate(naive3 = pmin(offers21, pan)) |>
  left_join(held3 |> select(year, urn, mod3 = offers_mod), by = c("year", "urn"))
oos_score3 <- bind_rows(
  score(cmp3, "mod3") |> mutate(method = "Model, attractiveness held from 2019-2021"),
  score(cmp3, "naive3") |> mutate(method = "2021 offers carried forward")) |>
  mutate(schools = "All schools, three years ahead") |>
  select(schools, method, r2, mae, fill_r2, n)
oos_score <- bind_rows(oos_score, oos_score3)

# ---- 2. Applicants from births -------------------------------------------------
births <- read_csv(file.path(SIB, "school_value_added", "data-raw", "ons",
                             "births_la_2013_2025_nomis_NM_206_1.csv"), show_col_types = FALSE) |>
  filter(GEOGRAPHY_CODE == "E06000043") |> transmute(year = as.integer(DATE_NAME), births = OBS_VALUE)
cohort_births <- function(entry) {
  b <- setNames(births$births, births$year)
  (4 * b[as.character(entry - 5)] + 8 * b[as.character(entry - 4)]) / 12
}
apps <- P$panel |> group_by(year) |> summarise(applicants = sum(pref1), .groups = "drop") |>
  mutate(births = vapply(year, cohort_births, numeric(1)), ratio = applicants / births)
recent <- apps |> filter(year >= 2022, !is.na(ratio))
ratio_c <- mean(recent$ratio); ratio_lo <- min(recent$ratio); ratio_hi <- max(recent$ratio)
fwd_years <- 2027:2029
fwd_apps <- tibble(year = fwd_years, births = vapply(fwd_years, cohort_births, numeric(1))) |>
  mutate(central = births * ratio_c, lo = births * ratio_lo, hi = births * ratio_hi)

# ---- 3. Forward, 2027-2029 ------------------------------------------------------
W_now <- hold_W(2024:2026)
base26 <- P$panel |> filter(year == 2026)
list_ratio <- sum(base26$pref_total) / sum(base26$pref1)
forward_year <- function(y, n_apps, drop = character(0)) {
  py <- base26 |> filter(!School %in% drop) |>
    mutate(year = y, pref1 = n_apps * pref1 / sum(pref1), pref_total = pref1 * list_ratio,
           offers = NA_real_)
  run_year(py, W_now[as.character(py$urn)], BETA, RUNS)
}
scen <- list(
  "Middle Street kept open" = character(0),
  "Middle Street closed" = "Middle Street Primary")
fwd <- bind_rows(lapply(names(scen), function(s) bind_rows(lapply(fwd_years, function(y) {
  a <- fwd_apps |> filter(year == y)
  bind_rows(lapply(c(central = "central", lo = "lo", hi = "hi"), function(v) {
    r <- forward_year(y, a[[v]], scen[[s]])
    bind_cols(r$city |> select(-year), tibble(year = y, scenario = s, variant = v,
      applicants = a[[v]], under_half = sum(r$school$offers_mod / r$school$pan < 0.5),
      under_two_thirds = sum(r$school$offers_mod / r$school$pan < 2 / 3),
      schools = nrow(r$school))) |>
      mutate(school_tbl = list(r$school |> select(-year)))
  }))
}))))

named_public <- c("Middle Street Primary", "Brunswick Primary", "Coldean Primary")
public_fill <- fwd |> filter(variant == "central") |>
  select(year, scenario, school_tbl) |> tidyr::unnest(school_tbl) |>
  filter(School %in% named_public) |> select(year, scenario, School, pan, offers_mod)

private <- fwd |> filter(variant == "central", scenario == "Middle Street closed") |>
  select(year, school_tbl) |> tidyr::unnest(school_tbl) |>
  transmute(year, School, pan, offers_mod = round(offers_mod, 1), fill = round(offers_mod / pan, 3)) |>
  arrange(year, fill)
dir.create(file.path(ROOT, "data-raw", "private"), showWarnings = FALSE)
write_csv(private, file.path(ROOT, "data-raw", "private", "primary_fill_forecast_2027_2029.csv"))

saveRDS(list(oos = oos, oos_score = oos_score, oos_compare = cmp, apps = apps, fwd_apps = fwd_apps,
             ratio = c(central = ratio_c, lo = ratio_lo, hi = ratio_hi),
             fwd = fwd |> select(-school_tbl), public_fill = public_fill,
             births = births, beta = BETA, runs = RUNS, built_at = Sys.time()),
        file.path(DATA, "primary_forecast.rds"))
message("Saved data/primary_forecast.rds")
print(as.data.frame(oos_score), digits = 3)
print(as.data.frame(apps), digits = 3)
print(as.data.frame(fwd_apps), digits = 4)
print(as.data.frame(fwd |> select(scenario, variant, year, applicants, places, surplus, under_half, under_two_thirds, schools)), digits = 4)
print(as.data.frame(public_fill), digits = 3)
