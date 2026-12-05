# R/38_primary_closures.R — could the city's primary closures have been seen coming?
# ======================================================================
# Brighton & Hove closed four primary schools between 2024 and 2026:
#   St Peter's Community Primary (last year 2023-24; council proposal Nov 2023)
#   St Bartholomew's CE Primary  (last pupils 2023-24, closed Dec 2024; proposal Nov 2023)
#   St Joseph's Catholic Primary (last year 2024-25; governing body proposal 2024)
#   Middle Street Primary        (last year 2025-26; interim executive board June 2025,
#                                 closure proposed January 2026, decided May 2026)
# (Hertford Junior's 2024 amalgamation with the infant school is a merger, not a
# closure, and is left out of both groups.)
#
# Three kinds of evidence, all published:
#   1. A national early-warning model. Logistic regression of closing within two
#      years on a school's own returns, as in school_value_added R/43: size, three-year
#      change in pupils, pupils as % of capacity, revenue reserve and in-year balance
#      as % of income, income per pupil, academy, and the area's change in primary
#      pupils. Fitted on England's primary schools, 2017-18 to 2020-21 only, so every
#      Brighton closure falls in years the model never saw. A second version adds the
#      School Workforce Census: teachers leaving the school over the previous year,
#      days of sickness absence per teacher, the change in teachers, and the
#      leadership share of teachers.
#   2. Local admissions signals from this repository: the share of Reception places
#      offered, first preferences per place, and popularity against size and
#      location (R/35).
#   3. The public record for Middle Street: the council's closure report (Cabinet,
#      19 March 2026) and local news, for the dates of the warning notice, interim
#      executive board and decisions (data-raw/middle_street_timeline.csv).
#
# Sources:
#   DfE Consistent Financial Reporting (maintained schools) and Academies Accounts
#     Return, via school_value_added/data/cache/finance_panel.rds (built by its
#     R/43_finance_closures.R from the FBIT workbooks; local only, so this script
#     saves its Brighton extract to data/).
#   DfE School Workforce in England, school level (turnover, sickness, workforce
#     size): school_value_added/data-raw/ees/workforce.
#   GIAS links (successor URNs): school_value_added/data-raw/gias.
#   Area trends: school_value_added/data/demographics.rds (R/42).
#
# Academic years: a CFR financial year (April to March) is labelled with the
# academic year it mostly covers (2022-23 = April 2022 to March 2023), as in R/43.
# Reception offers made in March of year y are put in academic year (y-1)-(y).
# Workforce census year 2022-23 is the November 2022 census; teachers leaving
# "over the previous year" for 2022-23 is the 2021-22 row of the turnover file
# (in post November 2021, gone by November 2022).
#
# Output: data/primary_closures.rds (public: closed schools named, others only as
# counts); data-raw/private/primary_closure_scores.csv (every school, gitignored).
# ======================================================================

source(here::here("R", "00_core.R"))
suppressPackageStartupMessages(library(data.table))
SIB <- sub("/+$", "", dirname(here::here()))
SVA <- file.path(SIB, "school_value_added")

CLOSERS <- data.table(
  cid = c(114411L, 114538L, 114542L, 114369L),
  short = c("St Peter's", "St Bartholomew's", "St Joseph's", "Middle Street"),
  last_taught = c("2023-24", "2023-24", "2024-25", "2025-26"),
  decided_in = c("2023-24", "2023-24", "2024-25", "2024-25"))   # year closure or intervention began
YEARS <- sprintf("%d-%02d", 2014:2025, (15:26) %% 100)
yi <- function(y) match(y, YEARS)

# ---- 1. National panel: finance plus workforce --------------------------------------
fp <- as.data.table(readRDS(file.path(SVA, "data", "cache", "finance_panel.rds")))
fp <- fp[stage == "Primary"]
DEM <- readRDS(file.path(SVA, "data", "demographics.rds"))
fp <- merge(fp, as.data.table(DEM$trend)[level == "Local authority", .(area, area_primary_chg = primary_chg)],
            by = "area", all.x = TRUE)

L <- fread(file.path(SVA, "data-raw", "gias", "links_edubasealldata20260610.csv"),
           select = c("URN", "LinkURN", "LinkType"))
succ <- unique(L[LinkType == "Successor", .(from = URN, to = LinkURN)])
succ <- succ[!from %in% succ[duplicated(from), from]]
final_of <- function(u) { f <- as.integer(u); for (i in 1:10) { nx <- succ$to[match(f, succ$from)]; f <- ifelse(is.na(nx), f, nx) }; f }
lab <- function(tp) sprintf("%s-%s", substr(tp, 1, 4), substr(tp, 5, 6))
WF <- file.path(SVA, "data-raw", "ees", "workforce")
to <- fread(file.path(WF, "turnover.csv"),
            select = c("time_period", "school_urn", "teacher_fte_in_census_year", "remained_in_the_same_school"))
to <- to[, .(cid = final_of(school_urn), wyear = lab(time_period),
             leave_rate = 100 * (1 - remained_in_the_same_school / teacher_fte_in_census_year))]
to <- to[is.finite(leave_rate)]
to[, year := YEARS[yi(wyear) + 1]]                       # leaving over the year before
sk <- fread(file.path(WF, "sickness.csv"),
            select = c("time_period", "school_urn", "average_number_of_days_all_teachers"))
sk <- sk[, .(cid = final_of(school_urn), year = lab(time_period),
             sick_days = suppressWarnings(as.numeric(average_number_of_days_all_teachers)))]
ws <- fread(file.path(WF, "workforce_size.csv"),
            select = c("time_period", "school_urn", "fte_all_teachers", "fte_leadership_teachers", "fte_head_teachers"))
ws <- ws[, .(cid = final_of(school_urn), year = lab(time_period),
             teachers = suppressWarnings(as.numeric(fte_all_teachers)),
             leaders = suppressWarnings(as.numeric(fte_leadership_teachers)),
             heads = suppressWarnings(as.numeric(fte_head_teachers)))]
ws <- ws[order(cid, year)][, teachers_chg := 100 * (teachers / shift(teachers) - 1), by = cid]
ws[, lead_share := 100 * leaders / teachers]
wf <- Reduce(function(a, b) merge(a, b, by = c("cid", "year"), all = TRUE),
             list(unique(to[, .(cid, year, leave_rate)], by = c("cid", "year")),
                  unique(sk, by = c("cid", "year")),
                  unique(ws[, .(cid, year, teachers, teachers_chg, lead_share, heads)], by = c("cid", "year"))))
fp <- merge(fp, wf, by = c("cid", "year"), all.x = TRUE)

# ---- 2. National models ----------------------------------------------------------------
md <- fp[(is.na(k) | k < 0) & year <= "2023-24" & !is.na(pupils) & pupils >= 10 & !is.na(income) & income > 0]
md[, y := as.integer(!is.na(k) & k %in% c(-1, -2))]
clamp <- function(x, lo, hi) pmax(pmin(x, hi), lo)
prep <- function(d) d[, `:=`(log_pupils = log(pupils), chg3 = clamp(pupils_chg3, -50, 50), util_c = clamp(util, 20, 150),
                             res = clamp(reserve_pct, -40, 40), iy = clamp(in_year_pct, -20, 20), ipp = log(income_pp),
                             leave = clamp(leave_rate, 0, 80), sick = clamp(sick_days, 0, 30),
                             tchg = clamp(teachers_chg, -50, 50), lead = clamp(lead_share, 0, 60))]
prep(md)
V_BASE <- c("log_pupils", "chg3", "util_c", "res", "iy", "ipp", "area_primary_chg", "academy")
V_WF <- c("leave", "sick", "tchg", "lead")
TRAIN <- c("2017-18", "2018-19", "2019-20", "2020-21"); TEST <- c("2021-22", "2022-23", "2023-24")
auc <- function(p, y) { r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
mm <- md[complete.cases(md[, c(V_BASE, V_WF), with = FALSE])]           # same rows for both models
fit_base <- glm(reformulate(V_BASE, "y"), binomial, data = mm[year %in% TRAIN])
fit_wf <- glm(reformulate(c(V_BASE, V_WF), "y"), binomial, data = mm[year %in% TRAIN])
te <- mm[year %in% TEST]
te[, `:=`(p_base = predict(fit_base, te, type = "response"), p_wf = predict(fit_wf, te, type = "response"))]
boot_auc <- function(d, col, B = 300) {
  ids <- unique(d$cid); set.seed(1)
  q <- replicate(B, { s <- data.table(cid = sample(ids, replace = TRUE)); e <- d[s, on = "cid", allow.cartesian = TRUE]; auc(e[[col]], e$y) })
  unname(quantile(q, c(0.025, 0.975)))
}
national <- data.table(model = c("Rolls and finance", "Plus workforce"),
                       auc = c(auc(te$p_base, te$y), auc(te$p_wf, te$y)),
                       rbind(boot_auc(te, "p_base"), boot_auc(te, "p_wf")),
                       train_rows = nrow(mm[year %in% TRAIN]), test_rows = nrow(te), test_closures = sum(te$y))
setnames(national, c("V1", "V2"), c("lo", "hi"))
co <- summary(fit_wf)$coefficients
sds <- sapply(c(V_BASE, V_WF), function(v) if (is.logical(mm[[v]])) 1 else sd(mm[[v]]))
effects <- rbindlist(lapply(c(V_BASE, V_WF), function(v) {
  term <- if (is.logical(mm[[v]])) paste0(v, "TRUE") else v; b <- co[term, ]; s <- sds[[v]]
  data.table(term = v, or = exp(b[1] * s), lo = exp((b[1] - 1.96 * b[2]) * s), hi = exp((b[1] + 1.96 * b[2]) * s), p = b[4])
}))
# Closers' workforce against other primaries, the two years before the last year
wf_profile <- md[!is.na(leave_rate) | !is.na(sick_days), .(
  leave = median(leave_rate, na.rm = TRUE), sick = median(sick_days, na.rm = TRUE),
  tchg = median(teachers_chg, na.rm = TRUE), n = .N), by = .(group = ifelse(y == 1, "Closing within two years", "Other primaries"))]

# ---- 3. Brighton & Hove: every primary, every year -------------------------------------
bh <- fp[la == "Brighton and Hove" & (is.na(k) | k <= 0)]
prep(bh)
bh <- bh[, `:=`(p_base = predict(fit_base, .SD, type = "response"))]
bh[, p_wf := ifelse(complete.cases(.SD[, c(V_BASE, V_WF), with = FALSE]), predict(fit_wf, .SD, type = "response"), NA_real_)]
bh <- merge(bh, CLOSERS[, .(cid, short, last_taught, decided_in)], by = "cid", all.x = TRUE)
bh[, closer := !is.na(short)]
bh[, merger := grepl("Hertford Junior", name)]
bh <- bh[!(closer & year > last_taught)]

# Local admissions signals
I <- bh_data("primary_inputs.rds")
FI <- bh_data("primary_flows_intake.rds")
adm <- as.data.table(I$prim)[, .(cid = final_of(urn), year = sprintf("%d-%02d", year - 1, year %% 100),
                                 rec_fill = 100 * offers / pan, pref_per_place = pref1 / pan, pan)]
pop <- as.data.table(FI$pop_all)[, .(cid = final_of(urn), year = sprintf("%d-%02d", year - 1, year %% 100), popularity)]
bh <- merge(bh, unique(adm, by = c("cid", "year")), by = c("cid", "year"), all.x = TRUE)
bh <- merge(bh, unique(pop, by = c("cid", "year")), by = c("cid", "year"), all.x = TRUE)

# Ranks among the city's primaries open that year (1 = most at risk / weakest)
rk <- function(x, desc = TRUE) { r <- frank(if (desc) -x else x, na.last = "keep", ties.method = "min"); r }
bh[!(merger), `:=`(n_sch = .N,
                   r_model = rk(p_base), r_model_wf = rk(p_wf),
                   r_rec = rk(rec_fill, FALSE), r_pop = rk(popularity, FALSE),
                   r_res = rk(reserve_pct, FALSE), r_iy = rk(in_year_pct, FALSE),
                   r_util = rk(util, FALSE), r_leave = rk(leave_rate)), by = year]
bh[, kk := ifelse(closer, yi(year) - yi(last_taught), NA_integer_)]

signals <- c(r_model = "National model (rolls and finance)", r_model_wf = "National model plus workforce",
             r_util = "Pupils as % of capacity", r_rec = "Reception places offered",
             r_pop = "Popularity against size and location", r_res = "Revenue reserve",
             r_iy = "In-year balance", r_leave = "Teachers leaving")
closer_ranks <- melt(bh[closer == TRUE & year >= "2017-18", c("short", "year", "kk", "decided_in", "n_sch", names(signals)), with = FALSE],
                     id.vars = c("short", "year", "kk", "decided_in", "n_sch"), variable.name = "signal", value.name = "rank")
closer_ranks[, signal_label := signals[as.character(signal)]]
# For each signal and year: how many open schools that did not close ranked in the top 5
alarms <- melt(bh[!(merger) & year >= "2017-18", c("year", "closer", names(signals)), with = FALSE],
               id.vars = c("year", "closer"), variable.name = "signal", value.name = "rank")[
  !is.na(rank), .(top5_closers = sum(rank <= 5 & closer), top5_others = sum(rank <= 5 & !closer)), by = .(signal, year)]
alarms[, signal_label := signals[as.character(signal)]]
# Hit rate: in the year before the decision, was each closer in the city's top 5?
lead <- closer_ranks[year == YEARS[yi(decided_in) - 1] | year == decided_in][
  , .(rank = rank[year == YEARS[yi(decided_in[1]) - 1]], rank_decision_year = rank[year == decided_in[1]]),
  by = .(short, signal, signal_label, n_sch = n_sch)]
lead <- unique(lead, by = c("short", "signal"))

# ---- 4. Middle Street in detail -------------------------------------------------------------
med_bh <- bh[!(closer) & !(merger), lapply(.SD, median, na.rm = TRUE), by = year,
             .SDcols = c("util", "in_year_pct", "reserve_pct", "staff_pct", "leave_rate", "sick_days",
                         "teachers_chg", "lead_share", "rec_fill", "popularity", "p_base")]
ms <- bh[short == "Middle Street", .(year, pupils, util, in_year_pct, reserve_pct, staff_pct, income_pp, leave_rate,
                                     sick_days, teachers, teachers_chg, lead_share, heads, rec_fill, pref_per_place,
                                     popularity, p_base, p_wf, r_model, n_sch)]
timeline <- fread(here::here("data-raw", "middle_street_timeline.csv"))

# ---- 5. Save ---------------------------------------------------------------------------------
pub_cols <- c("short", "name", "year", "kk", "last_taught", "decided_in", "pupils", "util", "pupils_chg3",
              "in_year_pct", "reserve_pct", "staff_pct", "income_pp", "leave_rate", "sick_days", "teachers",
              "teachers_chg", "lead_share", "rec_fill", "pref_per_place", "popularity", "p_base", "p_wf",
              "n_sch", names(signals))
saveRDS(list(closers = CLOSERS, national = national, effects = effects, wf_profile = wf_profile,
             closer_panel = bh[closer == TRUE, ..pub_cols], closer_ranks = closer_ranks, alarms = alarms,
             lead = lead, med_bh = med_bh, middle_street = ms, timeline = timeline,
             others_dist = bh[!(closer) & !(merger), .(year, p_base, p_wf, util, in_year_pct, reserve_pct,
                                                        leave_rate, sick_days, rec_fill, popularity)],
             signals = signals, train = TRAIN, test = TEST, built_at = Sys.time()),
        file.path(DATA, "primary_closures.rds"))
# National percentiles by year, for the warning lights in R/39 (aggregates only)
LIGHT_VARS <- c("leave_rate", "sick_days", "in_year_pct", "reserve_pct", "util", "pupils_chg3", "income_pp")
cuts <- melt(fp[(is.na(k) | k < 0) & !is.na(pupils) & pupils >= 10, c("year", LIGHT_VARS), with = FALSE],
             id.vars = "year", variable.name = "var")[!is.na(value), .(
  n = .N, p10 = quantile(value, 0.10), p25 = quantile(value, 0.25), p50 = median(value),
  p75 = quantile(value, 0.75), p90 = quantile(value, 0.90)), by = .(var, year)]
saveRDS(cuts, file.path(DATA, "primary_light_cuts.rds"))
saveRDS(bh, file.path(ROOT, "data-raw", "private", "primary_closure_panel.rds"))
fwrite(bh[order(year, r_model), .(year, cid, name, closer, p_base, p_wf, r_model, r_model_wf, util, in_year_pct,
                                  reserve_pct, leave_rate, sick_days, rec_fill, popularity)],
       file.path(ROOT, "data-raw", "private", "primary_closure_scores.csv"))
message("Saved data/primary_closures.rds and data-raw/private/primary_closure_scores.csv")
print(national); print(effects, digits = 3); print(wf_profile)
print(dcast(closer_ranks[signal %in% c("r_model", "r_model_wf", "r_rec", "r_pop", "r_res", "r_leave")],
            short + year ~ signal, value.var = "rank"))
print(lead[, .(short, signal, rank, rank_decision_year, n_sch)][order(signal, short)])
print(alarms[signal %in% c("r_model", "r_model_wf")][order(signal, year)])
print(ms, digits = 3)
