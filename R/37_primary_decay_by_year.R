# R/37_primary_decay_by_year.R — the distance decay year by year, partially pooled
# ======================================================================
# R/33 sets one decay for every year, by matching all 116 published
# furthest offers at once. Here each year gets its own decay, and the
# years are pooled towards a city-wide value by how much they really
# differ: a random effect for year on the decay.
#
#   1. For each year and each decay on a grid, balance attractiveness to
#      that year's preferences, simulate the allocation (R/33) and record
#      log(modelled / published) furthest offer for every school published.
#   2. Each year's fit is turned into a likelihood over the grid,
#      L_y(beta) ~ exp(-SSE_y(beta) / (2 sigma^2)), with sigma^2 the
#      residual variance at the common decay.
#   3. Hierarchical step (empirical Bayes): beta_y ~ Normal(mu_y, tau^2),
#      with mu_y either constant or a linear trend in year. mu and tau are
#      chosen by maximising the marginal likelihood, integrating each
#      year's L_y over the grid; each year's pooled decay is then the
#      posterior mean of L_y(beta) x Normal(beta; mu_y, tau^2).
#
# Output: data/primary_decay_by_year.rds
# ======================================================================

source(here::here("R", "00_core.R"))
ex <- parse(here::here("R", "33_primary_intake.R"))
stop_at <- which(vapply(ex, function(e) grepl("^message\\(\"Profiling", deparse(e)[1]), logical(1)))
for (e in ex[seq_len(stop_at - 1)]) eval(e, globalenv())
X <- bh_data("primary_intake.rds")
set.seed(20261206)
RUNS_GRID <- as.integer(Sys.getenv("DECAY_RUNS", "16"))
BGRID <- seq(0.06, 0.30, by = 0.02)
pub_years <- sort(unique(far$year))

# ---- 1. Per-year, per-decay residuals ------------------------------------------
# The simulations take about ten minutes; set DECAY_RESIM=1 to redo them,
# otherwise the residuals saved last time are reused.
cache <- file.path(DATA, "primary_decay_by_year.rds")
if (file.exists(cache) && Sys.getenv("DECAY_RESIM") != "1") {
  old <- readRDS(cache); res <- old$residuals; RUNS_GRID <- old$runs; BGRID <- old$grid
} else res <- bind_rows(lapply(pub_years, function(y) {
  py <- P$panel |> filter(year == y); oy <- origins_by_year(y)
  bind_rows(lapply(BGRID, function(b) {
    W <- balance_W(b, py, oy)
    r <- run_year(py, W, b, runs = RUNS_GRID)$school
    far |> filter(year == y) |> select(year, urn, obs_m = furthest_m) |>
      inner_join(r |> select(urn, furthest_mod), by = "urn") |>
      mutate(beta = b, lr = log(furthest_mod / obs_m))
  })) |> (\(d) { message(sprintf("  %d done", y)); d })()
}))

sse <- res |> filter(!is.na(lr)) |> group_by(year, beta) |>
  summarise(n = n(), sse = sum(lr^2), med = median(lr), .groups = "drop")
pooled <- sse |> group_by(beta) |> summarise(n = sum(n), sse = sum(sse), .groups = "drop")
b_common <- pooled$beta[which.min(pooled$sse)]
sigma2 <- min(pooled$sse) / pooled$n[which.min(pooled$sse)]

# ---- 2. Year likelihoods, smoothed onto a fine grid ------------------------------
# The simulated SSE is noisy and on a 0.02 grid. Each year's log-likelihood
# is smoothed with a spline (4 degrees of freedom) and evaluated every
# 0.001, so the random-effect integral is not dominated by grid points:
# on the raw grid a between-year spread near zero centred on a grid point
# looks infinitely likely.
bg <- seq(min(BGRID), max(BGRID), by = 0.001); db <- 0.001
Lraw <- sse |> mutate(ll = -sse / (2 * sigma2))
yrs <- sort(unique(Lraw$year))
LL <- t(vapply(yrs, function(y) {
  d <- Lraw |> filter(year == y)
  predict(smooth.spline(d$beta, d$ll, df = 4), bg)$y
}, numeric(length(bg))))
alone <- tibble(year = yrs, beta_alone = bg[apply(LL, 1, which.max)],
                n = sse |> filter(beta == min(beta)) |> arrange(year) |> pull(n))

# ---- 3. Hierarchical pooling -----------------------------------------------------
# Marginal log-likelihood for a mean vector mu (one per year) and tau, on the grid.
# The normal is integrated exactly over each grid cell (its probability
# mass there), so the integral stays right however small tau gets.
cell_mass <- function(mu, tau) {
  p <- pnorm(bg + db / 2, mu, tau) - pnorm(bg - db / 2, mu, tau); pmax(p, 1e-300)
}
marg <- function(mu, tau) {
  sum(vapply(seq_along(yrs), function(i) {
    w <- LL[i, ] + log(cell_mass(mu[i], tau))
    m <- max(w); m + log(sum(exp(w - m)))
  }, 0))
}
yc <- yrs - 2021
fit_const <- optim(c(b_common, log(0.03)), function(p) -marg(rep(p[1], length(yrs)), exp(p[2])),
                   method = "Nelder-Mead")
fit_trend <- optim(c(b_common, 0, log(0.03)), function(p) -marg(p[1] + p[2] * yc, exp(p[3])),
                   method = "Nelder-Mead")
# tau near zero means the years do not differ beyond noise
tau_grid <- exp(seq(log(0.002), log(0.2), length.out = 60))
tau_profile <- tibble(tau = tau_grid,
                      ll = vapply(tau_grid, function(t) -optimize(function(m) -marg(rep(m, length(yrs)), t),
                                                                  range(bg))$objective, 0))
post <- function(mu, tau) bind_rows(lapply(seq_along(yrs), function(i) {
  w <- LL[i, ] + log(cell_mass(mu[i], tau)); p <- exp(w - max(w)); p <- p / sum(p)
  m <- sum(bg * p); cdf <- cumsum(p)
  tibble(year = yrs[i], beta_pooled = m, lo = bg[which(cdf >= 0.05)[1]], hi = bg[which(cdf >= 0.95)[1]])
}))
mu_c <- rep(fit_const$par[1], length(yrs)); tau_c <- exp(fit_const$par[2])
mu_t <- fit_trend$par[1] + fit_trend$par[2] * yc; tau_t <- exp(fit_trend$par[3])
by_year <- alone |>
  left_join(post(mu_c, tau_c), by = "year") |>
  left_join(post(mu_t, tau_t) |> rename(beta_trend = beta_pooled, lo_trend = lo, hi_trend = hi), by = "year") |>
  mutate(mu_trend = mu_t)

# Year alone: an interval from the year's own likelihood (flat prior on the grid)
alone_ci <- bind_rows(lapply(seq_along(yrs), function(i) {
  p <- exp(LL[i, ] - max(LL[i, ])); p <- p / sum(p); cdf <- cumsum(p)
  tibble(year = yrs[i], lo_alone = bg[which(cdf >= 0.05)[1]], hi_alone = bg[which(cdf >= 0.95)[1]])
}))
by_year <- by_year |> left_join(alone_ci, by = "year")

# ---- 4. Does pooling help? Leave-one-school-year-out is costly; instead compare
#         the furthest-offer error at the common, yearly and pooled decays.
err_at <- function(tab, col) {
  snap <- function(x) vapply(x, function(v) BGRID[which.min(abs(BGRID - v))], 0)
  res |> inner_join(tab |> transmute(year, b = snap(.data[[col]])), by = "year") |>
    filter(abs(beta - b) < 1e-9, !is.na(lr)) |>
    summarise(rmse_log = sqrt(mean(lr^2)), median_ratio = exp(median(lr)))
}
compare <- bind_rows(
  tibble(decay = "One for all years", year = yrs, b = b_common) |> (\(t) {
    res |> filter(abs(beta - b_common) < 1e-9, !is.na(lr)) |>
      summarise(rmse_log = sqrt(mean(lr^2)), median_ratio = exp(median(lr))) |> mutate(decay = t$decay[1])
  })(),
  res |> filter(!is.na(lr)) |> semi_join(sse |> group_by(year) |> slice_min(sse, n = 1, with_ties = FALSE),
                                         by = c("year", "beta")) |>
    summarise(rmse_log = sqrt(mean(lr^2)), median_ratio = exp(median(lr))) |>
    mutate(decay = "Each year on its own"),
  err_at(by_year, "beta_pooled") |> mutate(decay = "Pooled, constant mean"),
  err_at(by_year, "beta_trend") |> mutate(decay = "Pooled, trend in mean"))

ll_fine <- tidyr::expand_grid(i = seq_along(yrs), j = seq(1, length(bg), by = 5)) |>
  transmute(year = yrs[i], beta = bg[j], ll = LL[cbind(i, j)])
out <- list(grid = BGRID, runs = RUNS_GRID, residuals = res, sse = sse, pooled = pooled,
            ll_raw = Lraw, ll_fine = ll_fine,
            b_common = b_common, sigma2 = sigma2, by_year = by_year,
            const = list(mu = fit_const$par[1], tau = tau_c, ll = -fit_const$value),
            trend = list(a = fit_trend$par[1], slope = fit_trend$par[2], tau = tau_t, ll = -fit_trend$value),
            tau_profile = tau_profile, compare = compare, built_at = Sys.time())
saveRDS(out, file.path(DATA, "primary_decay_by_year.rds"))
message("Saved data/primary_decay_by_year.rds")
print(as.data.frame(by_year), digits = 3)
print(out$const); print(out$trend); print(compare)
