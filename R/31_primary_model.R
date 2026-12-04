# R/31_primary_model.R — a first primary demand model, and the same
# model for the secondaries
# ======================================================================
# Production-constrained spatial interaction model of preferences:
#
#   pred_jt = T_t * SUM_i o_i * W_jt f(c_ij) / SUM_k W_kt f(c_ik)
#
#   o_i   Output Area i's share of the city's children of the right age
#         (Census 2021: 0 to 4 for Reception, 10 to 14 for Year 7)
#   T_t   preferences made to city schools in year t (observed)
#   c_ij  routed walking minutes, Output Area to school
#   f     exp(-beta * c)  (or c^-beta)
#   W_jt  exp(alpha * log PAN_jt + faith, infant and FSM-share terms),
#         and for the secondaries optionally exp(gamma) when i is in j's
#         catchment
#   k     runs over the schools open in year t
#
# Two outcomes are fitted: first preferences, and all preferences (each
# family names up to three schools, four from 2026). With only school
# totals published, W cannot be free for every school as well as beta, so
# W is a function of a few characteristics, and beta is identified by
# where children live relative to the schools.
#
# An independent check: for each oversubscribed community primary in 2025
# and 2026 the council publishes how far away the last child offered a
# place under the distance rule lives. The model's applicants, ranked by
# distance, predict that radius; data-raw/primary_furthest_offer.csv.
#
# Estimated by Poisson maximum likelihood, with a profile over beta
# (the likelihood has more than one local optimum, so the profile, not a
# single optimiser run, picks the estimate). Standard errors are from the
# Hessian at the profile optimum, scaled by the Pearson dispersion.
#
# Output: data/primary_model.rds
# ======================================================================

source(here::here("R", "00_core.R"))
I <- bh_data("primary_inputs.rds")

# ---- The data for one phase ------------------------------------------
phase_data <- function(phase) {
  pan <- if (phase == "primary") I$prim else I$sec
  pan <- pan |> filter(!is.na(pref1), !is.na(pan))
  sch <- I$schools |> filter(urn %in% pan$urn) |> arrange(urn) |>
    mutate(catholic = faith == "Catholic", cofe = faith == "Church of England",
           fsm10 = pct_fsm / 10)
  o <- I$origins |> arrange(oa21cd)
  kids <- if (phase == "primary") o$age_0_4 else o$age_10_14
  C <- I$costs |> filter(urn %in% sch$urn) |>
    tidyr::pivot_wider(id_cols = oa21cd, names_from = urn, values_from = walk_min) |>
    arrange(oa21cd)
  C <- as.matrix(C[, as.character(sch$urn)])
  incatch <- outer(o$catchment, sch$catchment, `==`)
  incatch[is.na(incatch)] <- FALSE
  straight <- sqrt(outer(o$e, sch$e, `-`)^2 + outer(o$n, sch$n, `-`)^2)
  colnames(straight) <- sch$urn
  list(phase = phase, panel = pan |> arrange(year, urn), sch = sch,
       o = kids / sum(kids), C = C, straight = straight, incatch = incatch * 1)
}

# ---- Model ------------------------------------------------------------
# p = c(beta, alpha, terms..., [gamma])
pmat <- function(p, D, form, terms, catch, py) {
  j <- match(py$urn, D$sch$urn)
  b <- if (length(terms)) p[2 + seq_along(terms)] else numeric(0)
  Cj <- D$C[, j, drop = FALSE]
  f <- if (form == "exp") exp(-p[1] * Cj) else Cj^(-p[1])
  if (catch) f <- f * exp(p[length(p)] * D$incatch[, j, drop = FALSE])
  X <- as.matrix(D$sch[j, terms]) * 1
  W <- exp(p[2] * log(py$pan) + (if (length(terms)) drop(X %*% b) else 0))
  A <- sweep(f, 2, W, `*`)
  A / rowSums(A)
}

predict_sim <- function(p, D, form, terms, catch, y = "pref1", years = NULL) {
  pan <- D$panel
  if (!is.null(years)) pan <- pan |> filter(year %in% years)
  bind_rows(lapply(split(pan, pan$year), function(py) {
    P <- pmat(p, D, form, terms, catch, py)
    flow <- D$o * P
    j <- match(py$urn, D$sch$urn)
    mutate(py, obs = py[[y]], pred = sum(py[[y]]) * colSums(flow),
           mean_min = colSums(flow * D$C[, j, drop = FALSE]) / colSums(flow))
  }))
}

negll <- function(p, D, form, terms, catch, y, years = NULL) {
  if (p[1] < 0) return(1e12)
  r <- predict_sim(p, D, form, terms, catch, y, years)
  sum(r$pred - r$obs * log(pmax(r$pred, 1e-9)))
}

# Profile beta over a grid, refitting everything else at each value, then
# polish from the best grid point.
fit_sim <- function(D, form, terms, catch = FALSE, y = "pref1", grid, years = NULL,
                    label = "") {
  inner <- function(b, start) {
    fn <- function(q) negll(c(b, q), D, form, terms, catch, y, years)
    o <- optim(start, fn, method = "BFGS", control = list(maxit = 300))
    list(value = o$value, par = o$par)
  }
  # A term with no variation among the schools (e.g. no Church of
  # England secondary in GIAS's coding) cannot be estimated: drop it.
  terms <- terms[vapply(terms, function(t) length(unique(D$sch[[t]])) > 1, logical(1))]
  start <- c(1, rep(0, length(terms)), if (catch) 1)
  prof <- lapply(grid, inner, start = start)
  pv <- sapply(prof, `[[`, "value")
  best <- which.min(pv)
  fn <- function(q) negll(q, D, form, terms, catch, y, years)
  o <- optim(c(grid[best], prof[[best]]$par), fn, method = "BFGS", hessian = TRUE,
             control = list(maxit = 500))
  if (o$value > pv[best]) o <- list(par = c(grid[best], prof[[best]]$par), value = pv[best],
                                    hessian = optimHess(c(grid[best], prof[[best]]$par), fn),
                                    convergence = 0)
  r <- predict_sim(o$par, D, form, terms, catch, y, years)
  k <- length(o$par)
  phi <- sum((r$obs - r$pred)^2 / r$pred) / (nrow(r) - k)
  V <- tryCatch(solve(o$hessian) * phi, error = function(e) matrix(NA, k, k))
  se <- sqrt(pmax(diag(V), 0))
  nm <- c("beta", "alpha (log PAN)", terms, if (catch) "gamma (own catchment)")
  list(label = label, phase = D$phase, outcome = y, form = form, terms = terms, catch = catch,
       par = setNames(o$par, nm), se = setNames(se, nm), negll = o$value, k = k, phi = phi,
       r2 = cor(r$pred, r$obs)^2, srmse = sqrt(mean((r$pred - r$obs)^2)) / mean(r$obs),
       profile = tibble(beta = grid, dev = 2 * (pv - min(pv))), pred = r)
}

P <- phase_data("primary")
S <- phase_data("secondary")
PT <- c("catholic", "cofe", "infant", "fsm10")
ST <- c("catholic", "cofe", "fsm10")
GP <- c(0, 0.005, 0.01, 0.02, 0.03, 0.04, 0.05, 0.06, 0.08, 0.1, 0.12, 0.15, 0.2)
GS <- c(0, 0.005, 0.01, 0.015, 0.02, 0.025, 0.03, 0.04, 0.06, 0.08, 0.1)

message("Fitting ...")
fits <- list(
  prim_first = fit_sim(P, "exp", PT, y = "pref1", grid = GP, label = "Primary, first preferences"),
  prim_all   = fit_sim(P, "exp", PT, y = "pref_total", grid = GP, label = "Primary, all preferences"),
  sec_first  = fit_sim(S, "exp", ST, y = "pref1", grid = GS, label = "Secondary, first preferences"),
  sec_all    = fit_sim(S, "exp", ST, y = "pref_total", grid = GS, label = "Secondary, all preferences"),
  sec_all_c  = fit_sim(S, "exp", ST, catch = TRUE, y = "pref_total", grid = GS,
                       label = "Secondary, all preferences, with catchment"))

# ---- Independent check: the furthest child offered a place -------------
# Applicants to school j from Output Area i, under the all-preferences
# model, scaled to the published count under the distance rule; ranked by
# straight-line distance (the council's measure); the predicted radius is
# where they reach the places offered under that rule.
far <- read_csv(file.path(ROOT, "data-raw", "primary_furthest_offer.csv"), show_col_types = FALSE)
radius_check <- function(beta) {
  fn <- function(q) negll(c(beta, q), P, "exp", PT, FALSE, "pref_total")
  oq <- optim(c(1, rep(0, length(PT))), fn, method = "BFGS")
  p <- c(beta, oq$par)
  bind_rows(lapply(split(far, far$year), function(fy) {
    py <- P$panel |> filter(year == fy$year[1])
    Pm <- pmat(p, P, "exp", PT, FALSE, py)
    bind_rows(lapply(seq_len(nrow(fy)), function(r) {
      jj <- match(fy$urn[r], py$urn)
      a <- P$o * Pm[, jj]; a <- a / sum(a) * fy$p5_applications[r]
      d <- P$straight[, as.character(fy$urn[r])]
      o <- order(d); cum <- cumsum(a[o])
      k <- which(cum >= fy$p5_offers[r])[1]
      tibble(year = fy$year[r], school = fy$school[r], obs_m = fy$furthest_m[r],
             pred_m = d[o][k], beta = beta, negll = oq$value)
    }))
  }))
}
GR <- c(0, 0.005, 0.01, 0.0125, 0.015, 0.0175, 0.02, 0.0225, 0.025, 0.0275, 0.03, 0.035, 0.04, 0.05, 0.06, 0.08, 0.1, 0.15)
radius <- bind_rows(lapply(GR, radius_check)) |>
  mutate(log_ratio = log(pred_m / obs_m))
radius_fit <- radius |> group_by(beta) |>
  summarise(median_ratio = exp(median(log_ratio)), rmse_log = sqrt(mean(log_ratio^2)),
            ss = sum(log_ratio^2), negll = first(negll), n = n(), .groups = "drop")

# ---- Second iteration: decay fitted to both kinds of evidence ------------
# Two profiles over the same grid, each on a chi-squared scale, added:
#   totals     2 * (negll - min) / phi, the Poisson deviance of the
#              all-preferences fit, scaled by its Pearson dispersion
#   distances  sum of squared log errors in the furthest distance offered,
#              over sigma^2, their variance at their own best decay
# The decay is where the sum is lowest; the interval is where it is within
# 3.84 of that, read off the grid by linear interpolation.
phi_all <- fits$prim_all$phi
s2 <- min(radius_fit$ss) / (radius_fit$n[1] - 1)
joint <- radius_fit |>
  mutate(totals = 2 * (negll - min(negll)) / phi_all,
         distances = (ss - min(ss)) / s2,
         combined = totals + distances,
         combined = combined - min(combined))
# The totals profile has two dips, so the interval is every decay whose
# interpolated value is within 3.84 of the best, not the two crossings
# either side of the best point.
interval_of <- function(b, v) {
  fine <- approx(b, v, xout = seq(min(b), max(b), by = 0.0005))
  ok <- fine$x[fine$y <= 3.84]
  c(est = b[which.min(v)], lo = min(ok), hi = max(ok))
}
joint_est <- bind_rows(
  tibble(evidence = "School totals (all preferences)", !!!as.list(interval_of(joint$beta, joint$totals))),
  tibble(evidence = "Furthest distance offered", !!!as.list(interval_of(joint$beta, joint$distances))),
  tibble(evidence = "Both together", !!!as.list(interval_of(joint$beta, joint$combined)))) |>
  mutate(halving_min = log(2) / est)

# ---- Out of sample: fit to 2016-2023, predict 2024-2026 ---------------
holdout <- function(D, terms, y, grid) {
  f <- fit_sim(D, "exp", terms, y = y, grid = grid, years = 2016:2023)
  r <- predict_sim(f$par, D, "exp", f$terms, FALSE, y, 2024:2026)
  tibble(phase = D$phase, outcome = y, beta_train = f$par[[1]],
         r2_test = cor(r$pred, r$obs)^2,
         srmse_test = sqrt(mean((r$pred - r$obs)^2)) / mean(r$obs), n_test = nrow(r))
}
oos <- bind_rows(holdout(P, PT, "pref_total", GP), holdout(S, ST, "pref_total", GS))

# ---- Summaries ----------------------------------------------------------
coef_tbl <- bind_rows(lapply(fits, function(f)
  tibble(model = f$label, phase = f$phase, outcome = f$outcome, term = names(f$par),
         est = unname(f$par), se = unname(f$se)))) |>
  mutate(lo = est - 1.96 * se, hi = est + 1.96 * se)
fit_tbl <- bind_rows(lapply(fits, function(f)
  tibble(model = f$label, n = nrow(f$pred), k = f$k, r2 = f$r2, srmse = f$srmse, phi = f$phi,
         beta = f$par[[1]], beta_se = f$se[[1]],
         halving_min = log(2) / f$par[[1]],
         mean_min = weighted.mean(f$pred$mean_min, f$pred$pred))))
profiles <- bind_rows(lapply(fits, function(f) mutate(f$profile, model = f$label)))
mins <- seq(0, 40, by = 0.5)
curves <- bind_rows(lapply(fits[c("prim_all", "sec_all", "sec_all_c")], function(f)
  tibble(model = f$label, min = mins, rel = exp(-f$par[[1]] * mins),
         lo = exp(-(f$par[[1]] + 1.96 * f$se[[1]]) * mins),
         hi = exp(-max(f$par[[1]] - 1.96 * f$se[[1]], 0) * mins))))
school_fit <- fits$prim_all$pred |> filter(year == max(year)) |>
  left_join(I$schools |> select(urn, gias_name, faith, pct_fsm), by = "urn") |>
  select(School, urn, pan, obs, pred, mean_min, faith, pct_fsm)

saveRDS(list(fits = fits, coef = coef_tbl, fit = fit_tbl, profiles = profiles,
             curves = curves, radius = radius, radius_fit = radius_fit, joint = joint, joint_est = joint_est, oos = oos,
             school_fit = school_fit, far = far, n_oa = nrow(P$C),
             n_prim_schools = nrow(P$sch), years = range(I$years), built_at = Sys.time()),
        file.path(DATA, "primary_model.rds"))
message("Saved data/primary_model.rds")
print(as.data.frame(fit_tbl |> mutate(across(where(is.double), ~ round(.x, 3)))))
print(as.data.frame(coef_tbl |> mutate(across(c(est, se, lo, hi), ~ round(.x, 3)))))
print(as.data.frame(radius_fit |> mutate(across(where(is.double), ~ round(.x, 3)))))
print(as.data.frame(oos |> mutate(across(where(is.double), ~ round(.x, 3)))))
print(as.data.frame(profiles |> mutate(dev = round(dev))) |> tidyr::pivot_wider(names_from = model, values_from = dev))
print(as.data.frame(joint_est), digits = 3); print(as.data.frame(joint |> select(beta, median_ratio, rmse_log, totals, distances, combined)), digits = 3)
