# R/33_primary_intake.R — from primary preferences to offers and fill
# ======================================================================
# The preference model (R/30, R/31) says where families would like their
# children to go. This turns that into who is offered a place where, year
# by year from 2016 to 2026, so the model's fill can be checked against
# the council's published offers and used to look at closures and
# admission number cuts. See PRIMARY_INTAKE_TODO.md and primary.qmd.
#
# Four-year-olds by year. ONS mid-year small-area estimates by single year
# of age on 2021 LSOAs (Nomis NM_2014_1, mid-2011 to mid-2025;
# data-raw/census) give children aged 4 in each LSOA for every entry year
# 2016 to 2025. 2026 to 2029 age the mid-2025 estimates forward (aged 3 in
# 2025 start in 2026, and so on), with no migration. (Until December 2026
# this used 2011-LSOA estimates to 2020, aged forward to 2024, and the
# Census 0 to 4 pattern after.) Each LSOA's children are spread to its
# Output Areas by their Census 2021 share of 0 to 4 year-olds. Only the
# spatial pattern is used: each year's total is the published number of
# first preferences.
#
# Why a simulation, not the secondary model's capacity ceiling. The
# secondary engine (app/R/model.R) rations flows within catchment tiers.
# Primary admissions have no catchments; a full school takes looked-after
# children, then siblings, then the nearest applicants, by straight-line
# distance, under the equal-preference scheme: of the schools a family
# named that can offer a place, the one they ranked highest wins. That is
# a ranked-preference matching, and the clearest way to compute it is to
# simulate the applicants. Each run:
#
#   1. draws each applicant's home Output Area from that year's
#      four-year-olds;
#   2. draws how many schools they name, to match the published average
#      (total preferences over first preferences) and the maximum (three,
#      four from 2026);
#   3. draws their ranked schools from the preference model's choice
#      probabilities, without replacement;
#   4. gives each applicant a sibling link at a named school with the
#      published sibling share (oversubscribed community schools; the
#      median elsewhere);
#   5. allocates by deferred acceptance: applicants propose in rank order;
#      each school holds its best applicants by sibling link, then
#      distance, up to its admission number. This is what the equal-
#      preference scheme produces;
#   6. offers anyone left a place at the nearest school with room, as the
#      council does.
#
# Church and other own-admission schools apply their own criteria, which
# are not published in a usable form; here they are treated like community
# schools (siblings, then distance). Looked-after children and exceptional
# need are a handful a year and are not modelled separately.
#
# Output: data/primary_intake.rds
# ======================================================================

source(here::here("R", "00_core.R"))
ex <- parse(here::here("R", "31_primary_model.R"))
stop_at <- which(vapply(ex, function(e) grepl("^P <- phase_data", deparse(e)[1]), logical(1)))
for (e in ex[seq_len(stop_at - 1)]) eval(e, globalenv())
suppressPackageStartupMessages(library(arrow))

set.seed(20261205)
RUNS <- as.integer(Sys.getenv("PRIMARY_RUNS", "40"))
SIB <- sub("/+$", "", dirname(here::here()))
P <- phase_data("primary")
far <- read_csv(file.path(ROOT, "data-raw", "primary_furthest_offer.csv"), show_col_types = FALSE)
o <- I$origins |> arrange(oa21cd)

# ---- Four-year-olds by year and Output Area ----------------------------
# ONS mid-year small-area estimates by single year of age on 2021 LSOAs
# (Nomis NM_2014_1), mid-2011 to mid-2025: data-raw/census. Children aged
# 4 at mid-year y start Reception in September y. Entry years after 2025
# age the mid-2025 estimates forward (aged 3 in 2025 start in 2026, aged 0
# in 2029), with no migration.
CEN <- file.path(ROOT, "data-raw", "census")
mye4 <- read_csv(file.path(CEN, "mye_lsoa_age4_all.csv"), show_col_types = FALSE) |>
  transmute(entry = DATE_NAME, lsoa = GEOGRAPHY_CODE, kids4 = OBS_VALUE)
mye25 <- read_csv(file.path(CEN, "mye_lsoa_age0_3_2025.csv"), show_col_types = FALSE) |>
  transmute(entry = 2025 + 4 - as.integer(sub("Age ", "", C_AGE_NAME)), lsoa = GEOGRAPHY_CODE,
            kids4 = OBS_VALUE)
aged4 <- bind_rows(mye4 |> filter(entry >= 2016), mye25)
oa_share <- o |> group_by(lsoa21cd) |> mutate(w = age_0_4 / sum(age_0_4)) |> ungroup() |>
  mutate(w = ifelse(is.finite(w), w, 0))
lsoa_match <- mean(unique(o$lsoa21cd) %in% unique(aged4$lsoa))
origins_by_year <- function(y) {
  if (!y %in% aged4$entry) return(o$age_0_4 / sum(o$age_0_4))
  a <- aged4 |> filter(entry == y)
  v <- oa_share |> left_join(a, by = c("lsoa21cd" = "lsoa")) |>
    mutate(kids = ifelse(is.na(kids4), age_0_4 * sum(a$kids4) / sum(o$age_0_4), kids4 * w)) |>
    pull(kids)
  v / sum(v)
}

# Sibling share among applicants, per school-year where published.
sib_tab <- far |> filter(!is.na(sibling_offers)) |>
  mutate(share = sibling_offers / (sibling_offers + p5_applications))
sib_default <- median(sib_tab$share)


# Deprived third of the city's Output Areas, by their LSOA's IDACI score
# (from the secondary model's inputs), weighted by four-year-olds.
idaci <- readRDS(file.path(ROOT, "app", "data", "sim_inputs.rds"))$zones |>
  group_by(lsoa) |> summarise(idaci = first(idaci_score), .groups = "drop")
o_idaci <- o |> left_join(idaci, by = c("lsoa21cd" = "lsoa")) |>
  mutate(idaci = coalesce(idaci, median(idaci, na.rm = TRUE)))
ord <- order(o_idaci$idaci)
cw <- cumsum(o_idaci$age_0_4[ord]) / sum(o_idaci$age_0_4)
deprived <- logical(nrow(o)); deprived[ord] <- cw > 2 / 3

# ---- Preferences: attractiveness balanced to each year's totals ---------
# As in the secondary model: at a set decay, each school's attractiveness
# is scaled until its modelled preferences (all ranks) equal its published
# total that year. The decay itself is then set by the allocation: the
# value at which the simulated furthest offers best match the published
# ones (below).
balance_W <- function(beta, py, oy) {
  j <- match(py$urn, P$sch$urn)
  f <- exp(-beta * P$C[, j, drop = FALSE])
  W <- py$pref_total / mean(py$pref_total)
  for (it in 1:300) {
    A <- sweep(f, 2, W, `*`)
    pred <- sum(py$pref_total) * colSums(oy * (A / rowSums(A)))
    W <- W * py$pref_total / pred
    if (max(abs(pred / py$pref_total - 1)) < 1e-5) break
  }
  setNames(W / exp(mean(log(W))), py$urn)
}
pmat_W <- function(beta, py, W) {
  j <- match(py$urn, P$sch$urn)
  A <- sweep(exp(-beta * P$C[, j, drop = FALSE]), 2, W[as.character(py$urn)], `*`)
  A / rowSums(A)
}

# ---- One year, one run --------------------------------------------------
simulate_year <- function(py, Pm, oy, straight, sib_share, max_list, mean_list) {
  J <- nrow(py); n <- round(sum(py$pref1))     # forecasts give fractional totals
  home <- sample.int(length(oy), n, replace = TRUE, prob = oy)
  p_extra <- (mean_list - 1) / (max_list - 1)
  k <- 1 + rbinom(n, max_list - 1, min(max(p_extra, 0), 1))
  # ranked choices without replacement: Gumbel-max on log probabilities
  G <- log(Pm[home, , drop = FALSE]) - log(-log(matrix(runif(n * J), n, J)))
  rk <- t(apply(G, 1, order, decreasing = TRUE))[, seq_len(max_list), drop = FALSE]
  for (i in which(k < max_list)) rk[i, (k[i] + 1):max_list] <- NA
  d <- straight[home, , drop = FALSE]
  sib <- matrix(runif(n * J) < rep(sib_share, each = n), n, J)
  score <- (!sib) * 1e7 + d + runif(n * J)       # siblings, then nearest
  held <- rep(NA_integer_, n); nxt <- rep(1L, n); refused <- matrix(FALSE, n, J)
  free <- which(!is.na(rk[, 1]))
  while (length(free)) {
    s <- rk[cbind(free, nxt[free])]
    ok <- !is.na(s); free <- free[ok]; s <- s[ok]
    if (!length(free)) break
    held[free] <- s
    rejected <- integer(0)
    for (j in unique(s)) {
      at <- which(held == j)
      if (length(at) > py$pan[j]) {
        keep <- at[order(score[cbind(at, j)])][seq_len(py$pan[j])]
        out <- setdiff(at, keep); refused[out, j] <- TRUE
        rejected <- c(rejected, out)
      }
    }
    held[rejected] <- NA
    nxt[rejected] <- nxt[rejected] + 1L
    still <- nxt[rejected] <= max_list
    free <- rejected[still][!is.na(rk[cbind(rejected[still], nxt[rejected[still]])])]
  }
  on_time <- !is.na(held)
  rank_got <- ifelse(on_time, nxt, NA)
  unplaced <- which(!on_time)
  room <- py$pan - tabulate(held[on_time], J)
  for (i in unplaced[order(runif(length(unplaced)))]) {   # nearest school with room
    cand <- which(room > 0)
    if (!length(cand)) break
    j <- cand[which.min(d[i, cand])]
    held[i] <- j; room[j] <- room[j] - 1
  }
  oversub <- colSums(refused) > 0
  furthest <- vapply(seq_len(J), function(j) {
    at <- which(held == j & on_time & !sib[, j])
    if (!oversub[j] || !length(at)) NA_real_ else max(d[at, j])
  }, numeric(1))
  dist_got <- d[cbind(seq_len(n), held)]
  dep <- deprived[home]
  list(school = tibble(urn = py$urn, offers_on_time = tabulate(held[on_time], J),
                       offers_allocated = tabulate(held[!on_time & !is.na(held)], J),
                       first_pref_offers = tabulate(held[which(rank_got == 1)], J),
                       furthest_m = furthest, oversubscribed = oversub),
       city = tibble(first_pref_share = mean(rank_got == 1, na.rm = TRUE) * mean(on_time),
                     refused_all = length(unplaced),
                     dep_m = mean(dist_got[dep], na.rm = TRUE),
                     other_m = mean(dist_got[!dep], na.rm = TRUE)),
       # each applicant's home and outcome, for the flow maps (R/35)
       children = tibble(home = home, school = py$urn[held], on_time = on_time,
                         sibling = sib[cbind(seq_len(n), ifelse(is.na(held), 1L, held))] & !is.na(held),
                         dist_m = dist_got))
}

#' Simulate one entry year. `py` is the year's schools (urn, School, pan,
#' pref1, pref_total, offers); W the attractiveness of each school.
run_year <- function(py, W, beta, runs = RUNS) {
  y <- py$year[1]
  oy <- origins_by_year(y)
  Pm <- pmat_W(beta, py, W)
  straight <- P$straight[, as.character(py$urn), drop = FALSE]
  sib_share <- sib_tab |> filter(year == y)
  ss <- coalesce(sib_share$share[match(py$urn, sib_share$urn)], sib_default)
  max_list <- if (y >= 2026) 4 else 3
  mean_list <- sum(py$pref_total) / sum(py$pref1)
  sims <- lapply(seq_len(runs), function(r)
    simulate_year(py, Pm, oy, straight, ss, max_list, mean_list))
  school <- bind_rows(lapply(sims, `[[`, "school")) |> group_by(urn) |>
    summarise(offers_mod = mean(offers_on_time), allocated_mod = mean(offers_allocated),
              intake_mod = mean(offers_on_time + offers_allocated),
              first_pref_mod = mean(first_pref_offers), p_oversub = mean(oversubscribed),
              furthest_mod = median(furthest_m, na.rm = TRUE), .groups = "drop") |>
    left_join(py |> select(urn, School, pan, pref1, pref_total, offers), by = "urn") |>
    mutate(year = y, fill_mod = offers_mod / pan, fill_obs = offers / pan,
           intake_fill_mod = intake_mod / pan)
  city <- bind_rows(lapply(sims, `[[`, "city")) |> summarise(across(everything(), mean)) |>
    mutate(year = y, places = sum(py$pan), surplus = sum(py$pan) - sum(py$pref1))
  list(school = school, city = city)
}

years <- sort(unique(P$panel$year))
W_by_year <- function(beta) setNames(lapply(years, function(y) {
  py <- P$panel |> filter(year == y); balance_W(beta, py, origins_by_year(y))
}), years)
run_all <- function(beta, runs) {
  Wy <- W_by_year(beta)
  out <- lapply(years, function(y) run_year(P$panel |> filter(year == y), Wy[[as.character(y)]], beta, runs))
  list(school = bind_rows(lapply(out, `[[`, "school")), city = bind_rows(lapply(out, `[[`, "city")),
       W = Wy)
}
radius_err <- function(school) {
  rc <- far |> select(year, urn, obs_m = furthest_m) |>
    inner_join(school |> select(year, urn, furthest_mod), by = c("year", "urn"))
  lr <- log(rc$furthest_mod / rc$obs_m)
  tibble(n = sum(!is.na(lr)), median_ratio = exp(median(lr, na.rm = TRUE)),
         rmse_log = sqrt(mean(lr^2, na.rm = TRUE)))
}

# ---- Set the decay by the furthest distances offered ---------------------
message("Profiling the decay against the furthest offers ...")
GRID <- c(0.04, 0.08, 0.10, 0.12, 0.14, 0.16, 0.18, 0.20, 0.25)
profile_alloc <- bind_rows(lapply(GRID, function(b) {
  r <- run_all(b, runs = 8)
  bind_cols(tibble(beta = b), radius_err(r$school),
            tibble(offers_r2 = cor(r$school$offers_mod, r$school$offers)^2,
                   offers_mae = mean(abs(r$school$offers_mod - r$school$offers)),
                   fill_r2 = cor(r$school$fill_mod, r$school$fill_obs)^2))
}))
BETA <- profile_alloc$beta[which.min(profile_alloc$rmse_log)]
message(sprintf("Decay set at %.2f per walking minute", BETA))

message("Simulating 2016-2026 at that decay ...")
base <- run_all(BETA, RUNS)
retro <- base$school

fit_offers <- retro |> summarise(
  r2 = cor(offers_mod, offers)^2, mae = mean(abs(offers_mod - offers)),
  fill_r2 = cor(fill_mod, fill_obs)^2, fill_mae = mean(abs(fill_mod - fill_obs)),
  within_5 = mean(abs(offers_mod - offers) <= 5))
fit_by_year <- retro |> group_by(year) |>
  summarise(r2 = cor(offers_mod, offers)^2, mae = mean(abs(offers_mod - offers)),
            places = sum(pan), offers = sum(offers), .groups = "drop")
radius_cmp <- far |> select(year, urn, school, obs_m = furthest_m) |>
  inner_join(retro |> select(year, urn, furthest_mod, p_oversub), by = c("year", "urn"))

# ---- Closures ---------------------------------------------------------------
# Each closed school kept open after its last intake, at its last admission
# number and with its last attractiveness relative to the other schools'.
CLOSED <- P$panel |> group_by(urn, School) |> summarise(last = max(year), .groups = "drop") |>
  filter(last < max(years))
keep_open <- function(y, urns) {
  py <- P$panel |> filter(year == y)
  W <- base$W[[as.character(y)]]
  for (u in urns) {
    lp <- P$panel |> filter(urn == u) |> slice_max(year, n = 1)
    if (u %in% py$urn) next
    Wl <- base$W[[as.character(lp$year)]]
    W[as.character(u)] <- Wl[as.character(u)] / exp(mean(log(Wl[names(Wl) %in% names(W)]))) *
      exp(mean(log(W)))
    # applicants: preferences held at the year's totals, so a reopened
    # school takes its share from the others
    py <- bind_rows(py, lp |> mutate(year = y, pref1 = 0, pref_total = 0, offers = NA))
  }
  run_year(py, W, BETA, RUNS)
}
cf_years <- years[years > min(CLOSED$last)]
closure_cf <- bind_rows(lapply(cf_years, function(y) {
  urns <- CLOSED$urn[CLOSED$last < y]
  r <- keep_open(y, urns)
  b <- base$city |> filter(year == y)
  bind_cols(tibble(year = y, reopened = paste(CLOSED$School[CLOSED$last < y], collapse = "; ")),
            r$city |> select(dep_m_cf = dep_m, other_m_cf = other_m, places_cf = places),
            b |> select(dep_m, other_m, places),
            tibble(reopened_fill = sum(r$school$offers_mod[r$school$urn %in% urns]) /
                     sum(r$school$pan[r$school$urn %in% urns])))
}))
closure_school <- bind_rows(lapply(cf_years, function(y) {
  urns <- CLOSED$urn[CLOSED$last < y]
  keep_open(y, urns)$school |> filter(urn %in% urns) |> mutate(counterfactual = TRUE)
}))

# ---- Admission number cuts ----------------------------------------------------
# Each cut reversed in the year it was made: was the school's modelled
# surplus at the old number large, and where would the extra children
# have come from?
cuts <- P$panel |> arrange(urn, year) |> group_by(urn, School) |>
  mutate(prev = lag(pan)) |> ungroup() |> filter(!is.na(prev), pan < prev)
cut_cf <- bind_rows(lapply(seq_len(nrow(cuts)), function(i) {
  cc <- cuts[i, ]
  py <- P$panel |> filter(year == cc$year)
  py$pan[py$urn == cc$urn] <- cc$prev
  r <- run_year(py, base$W[[as.character(cc$year)]], BETA, RUNS)
  s <- r$school |> filter(urn == cc$urn)
  b <- retro |> filter(year == cc$year, urn == cc$urn)
  tibble(School = cc$School, urn = cc$urn, year = cc$year, from = cc$prev, to = cc$pan,
         offers_obs = b$offers, offers_mod_cut = b$offers_mod,
         offers_mod_old_pan = s$offers_mod, fill_mod_old_pan = s$offers_mod / cc$prev,
         spare_old_pan = cc$prev - s$offers_mod)
}))

# Each school's modelled fill and rank, latest year, for a private
# early-warning table (not published: see PRIMARY_INTAKE_TODO.md).
private_rank <- retro |> filter(year == max(year)) |> arrange(fill_mod) |>
  mutate(rank = row_number()) |> select(rank, School, urn, pan, offers, offers_mod, fill_mod, fill_obs)
dir.create(file.path(ROOT, "data-raw", "private"), showWarnings = FALSE)
write_csv(private_rank, file.path(ROOT, "data-raw", "private", "primary_fill_rank_latest.csv"))

saveRDS(list(retro = retro, city = base$city, W = base$W, beta = BETA,
             profile_alloc = profile_alloc, fit_offers = fit_offers, fit_by_year = fit_by_year,
             radius_cmp = radius_cmp, closed = CLOSED, closure_cf = closure_cf,
             closure_school = closure_school, cuts = cut_cf, runs = RUNS,
             sib_default = sib_default, lsoa_match = lsoa_match, built_at = Sys.time()),
        file.path(DATA, "primary_intake.rds"))
message("Saved data/primary_intake.rds")
print(as.data.frame(profile_alloc), digits = 3)
print(fit_offers)
print(as.data.frame(closure_cf), digits = 3)
print(as.data.frame(cut_cf), digits = 3)
print(as.data.frame(retro |> filter(urn %in% CLOSED$urn) |> select(year, School, pan, offers, offers_mod, fill_obs, fill_mod)), digits = 3)
