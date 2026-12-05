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
# ROC curves on the test years (aggregate points only), and the full coefficient table
roc_pts <- function(p, y, lab) {
  o <- order(-p); tp <- cumsum(y[o]) / sum(y); fp <- cumsum(1 - y[o]) / sum(1 - y)
  keep <- unique(c(1, round(seq(1, length(o), length.out = 400)), length(o)))
  data.table(model = lab, fpr = c(0, fp[keep]), tpr = c(0, tp[keep]))
}
roc <- rbind(roc_pts(te$p_base, te$y, "Rolls and finance"), roc_pts(te$p_wf, te$y, "Plus workforce"))
# share of closures caught when flagging the top 5% and 10% of schools by score
catch <- te[, .(top5 = mean(p_wf >= quantile(p_wf, 0.95)[[1]] & y == 1) / mean(y), top10 = mean(p_wf >= quantile(p_wf, 0.90)[[1]] & y == 1) / mean(y))]
coefs <- as.data.table(summary(fit_wf)$coefficients, keep.rownames = "term")
setnames(coefs, c("term", "estimate", "se", "z", "p"))
co <- summary(fit_wf)$coefficients
sds <- sapply(c(V_BASE, V_WF), function(v) if (is.logical(mm[[v]])) 1 else sd(mm[[v]]))
effects <- rbindlist(lapply(c(V_BASE, V_WF), function(v) {
  term <- if (is.logical(mm[[v]])) paste0(v, "TRUE") else v; b <- co[term, ]; s <- sds[[v]]
  data.table(term = v, or = exp(b[1] * s), lo = exp((b[1] - 1.96 * b[2]) * s), hi = exp((b[1] + 1.96 * b[2]) * s), p = b[4])
}))
# ---- 2b. Does Ofsted add anything? ---------------------------------------------------------
# Ofsted's year-end management information gives each school's latest graded overall
# effectiveness as at 31 August 2018 to 2023. It is used for the year that starts the next
# day: the 31 August 2018 file gives 2018-19.
# ofs_score: 0 = Good or Outstanding, 1 = Requires improvement, 2 = Inadequate.
# Three models, all on the same rows:
#   Ofsted alone;
#   rolls + finance + workforce;
#   both together.
# They show whether the grade adds anything once the other signals are known, and how much
# of its raw effect they already carry.
OFS <- file.path(SVA, "data-raw", "ofsted")
ofs_y <- rbindlist(lapply(2018:2023, function(y0) {
  x <- fread(file.path(OFS, sprintf("ofsted_as_at_31_aug_%d.csv", y0)), select = c("URN", "Overall effectiveness"), showProgress = FALSE)
  x[, .(cid = final_of(URN), year = sprintf("%d-%02d", y0, (y0 + 1) %% 100), grade = suppressWarnings(as.numeric(`Overall effectiveness`)))]
}))[grade %in% 1:4, .(grade = min(grade)), by = .(cid, year)]
ofs_y[, ofs_score := fcase(grade <= 2, 0L, grade == 3, 1L, default = 2L)]
fp <- merge(fp, ofs_y[, .(cid, year, ofs_score)], by = c("cid", "year"), all.x = TRUE)
md <- merge(md, ofs_y[, .(cid, year, ofs_score)], by = c("cid", "year"), all.x = TRUE)
prep(md)
mo <- md[!is.na(ofs_score) & complete.cases(md[, c(V_BASE, V_WF), with = FALSE])]
mo[, `:=`(ofs_ri = as.integer(ofs_score == 1), ofs_inad = as.integer(ofs_score == 2))]
f_o0 <- glm(reformulate(c(V_BASE, V_WF), "y"), binomial, data = mo)
f_o1 <- update(f_o0, . ~ . + ofs_ri + ofs_inad)
f_oraw <- glm(y ~ ofs_ri + ofs_inad, binomial, data = mo)
f_oord <- update(f_o0, . ~ . + ofs_score)                      # one ordinal term, for the light's weight
or_tab <- function(f, lab) { s <- summary(f)$coefficients[c("ofs_ri", "ofs_inad"), , drop = FALSE]
  data.table(model = lab, grade = c("Requires improvement", "Inadequate"), or = exp(s[, 1]),
             lo = exp(s[, 1] - 1.96 * s[, 2]), hi = exp(s[, 1] + 1.96 * s[, 2]), p = s[, 4]) }
OTRAIN <- c("2018-19", "2019-20", "2020-21"); OTEST <- c("2021-22", "2022-23", "2023-24")
ote <- mo[year %in% OTEST]
ote[, `:=`(p0 = predict(update(f_o0, data = mo[year %in% OTRAIN]), ote, type = "response"),
           p1 = predict(update(f_o1, data = mo[year %in% OTRAIN]), ote, type = "response"))]
ofsted_test <- list(
  or = rbind(or_tab(f_oraw, "Ofsted alone"), or_tab(f_o1, "With rolls, finance and workforce")),
  lr = anova(f_o0, f_o1, test = "LRT"),
  auc = data.table(model = c("Rolls, finance and workforce", "Plus Ofsted"), auc = c(auc(ote$p0, ote$y), auc(ote$p1, ote$y)),
                   rbind(boot_auc(ote, "p0"), boot_auc(ote, "p1"))),
  share = mo[, .(rows = .N, closures = sum(y), ri = mean(ofs_ri), inad = mean(ofs_inad)), by = .(closing = y == 1)],
  weight = abs(coef(f_oord)[["ofs_score"]]) * sd(mo$ofs_score),
  or_ord = exp(coef(f_oord)[["ofs_score"]]),
  rows = nrow(mo), years = range(mo$year), train = OTRAIN, test = OTEST,
  formula = "glm(y ~ log_pupils + chg3 + util_c + res + iy + ipp + area_primary_chg + academy + leave + sick + tchg + lead + ofs_ri + ofs_inad, binomial)")
setnames(ofsted_test$auc, c("V1", "V2"), c("lo", "hi"))

# Closers' workforce against other primaries, the two years before the last year
wf_profile <- md[!is.na(leave_rate) | !is.na(sick_days), .(
  leave = median(leave_rate, na.rm = TRUE), sick = median(sick_days, na.rm = TRUE),
  tchg = median(teachers_chg, na.rm = TRUE), n = .N), by = .(group = ifelse(y == 1, "Closing within two years", "Other primaries"))]

# ---- 2c. Is high income per pupil just deprivation funding? ---------------------------------
# Income per pupil is higher where pupils are deprived (pupil premium, FSM and IDACI
# factors) and where the school is small (the lump sum and sparsity funding are spread
# over fewer children). Which of the two carries the closure signal?
#   (a) what explains log income per pupil across England's primaries, 2023-24 and 2024-25;
#   (b) the workforce model refitted with % FSM added, and with % FSM in place of income per pupil.
# % FSM is from the GIAS snapshot of June 2026 (closed schools keep their last value),
# so it is one figure per school, not one per year.
gfsm <- fread(file.path(SVA, "data-raw", "gias", "edubasealldata20260610.csv"),
              select = c("URN", "PercentageFSM"), encoding = "Latin-1")
gfsm <- gfsm[, .(cid = URN, fsm = suppressWarnings(as.numeric(PercentageFSM)))][!is.na(fsm)]
xs <- merge(fp[year %in% c("2023-24", "2024-25") & pupils >= 10 & income > 0], gfsm, by = "cid")
xs[, `:=`(lipp = log(income_pp), lp = log(pupils))]
r2 <- function(f) summary(lm(f, xs))$r.squared
ipp_lm <- lm(lipp ~ lp + fsm + factor(year), xs)
xs[, top10 := income_pp >= quantile(income_pp, 0.9), by = year]
mf <- merge(mm[year %in% TRAIN], gfsm, by = "cid")
f_noF <- glm(reformulate(c(V_BASE, V_WF), "y"), binomial, data = mf)
f_F <- glm(reformulate(c(V_BASE, V_WF, "fsm"), "y"), binomial, data = mf)
f_Fonly <- glm(reformulate(c(setdiff(V_BASE, "ipp"), V_WF, "fsm"), "y"), binomial, data = mf)
cf <- function(f, v) { s <- coef(summary(f)); if (v %in% rownames(s)) s[v, c(1, 2, 4)] else c(NA, NA, NA) }
sd_ipp <- sd(mf$ipp)
ipp_check <- list(
  rows_xs = nrow(xs), r2_size = r2(lipp ~ lp + factor(year)), r2_fsm = r2(lipp ~ fsm + factor(year)),
  r2_both = r2(lipp ~ lp + fsm + factor(year)),
  pct_per_10fsm = 100 * (exp(10 * coef(ipp_lm)[["fsm"]]) - 1),
  pct_half_size = 100 * (exp(-log(2) * coef(ipp_lm)[["lp"]]) - 1),
  top10 = xs[, .(n = .N, med_pupils = median(pupils), med_fsm = median(fsm), under150 = mean(pupils < 150)), by = top10],
  rows_fit = nrow(mf), closures_fit = sum(mf$y),
  or_sd_noF = exp(cf(f_noF, "ipp")[1] * sd_ipp), or_sd_F = exp(cf(f_F, "ipp")[1] * sd_ipp),
  p_ipp_F = cf(f_F, "ipp")[3],
  or_10fsm_F = exp(10 * cf(f_F, "fsm")[1]), p_fsm_F = cf(f_F, "fsm")[3],
  or_10fsm_only = exp(10 * cf(f_Fonly, "fsm")[1]), p_fsm_only = cf(f_Fonly, "fsm")[3],
  fsm_mean = mf[, .(fsm = mean(fsm), income_pp = mean(income_pp), pupils = median(pupils)), by = y],
  formula = "glm(y ~ log_pupils + chg3 + util_c + res + iy + ipp + area_primary_chg + academy + leave + sick + tchg + lead + fsm, family = binomial)")
print(ipp_check[c("r2_size", "r2_fsm", "r2_both", "pct_per_10fsm", "pct_half_size", "or_sd_noF", "or_sd_F", "or_10fsm_F", "p_fsm_F")])

# Income per pupil allowing for deprivation, for the warning light in R/39.
# log(income per pupil) on log(pupils), % FSM and year, across England's open primaries
# 2014-15 onwards. The FSM term is the deprivation premium at a given size. Each school's
# income per pupil is then scaled to what it would be at England's average % FSM:
#   income_pp_adj = income_pp * exp(-b_fsm * (fsm - mean fsm)).
# Schools with no % FSM are left unadjusted.
fp <- merge(fp, gfsm, by = "cid", all.x = TRUE)
adj_rows <- fp[(is.na(k) | k < 0) & !is.na(pupils) & pupils >= 10 & income > 0 & is.finite(income_pp) & !is.na(fsm)]
adj_fit <- lm(log(income_pp) ~ log(pupils) + fsm + factor(year), adj_rows)
B_FSM <- coef(adj_fit)[["fsm"]]; FSM_REF <- mean(adj_rows$fsm)
fp[, income_pp_adj := income_pp * exp(-B_FSM * (fifelse(is.na(fsm), FSM_REF, fsm) - FSM_REF))]
ipp_check$adj <- list(b_fsm = B_FSM, fsm_ref = FSM_REF, rows = nrow(adj_rows),
                      formula = "lm(log(income_pp) ~ log(pupils) + fsm + factor(year))")
cat("Deprivation adjustment: b_fsm =", round(B_FSM, 5), " mean FSM =", round(FSM_REF, 1), "\n")

# ---- 3. Brighton & Hove: every primary, every year -------------------------------------
bh <- fp[la == "Brighton and Hove" & (is.na(k) | k <= 0)]
prep(bh)
bh <- bh[, `:=`(p_base = predict(fit_base, .SD, type = "response"))]
bh[, p_wf := ifelse(complete.cases(.SD[, c(V_BASE, V_WF), with = FALSE]), predict(fit_wf, .SD, type = "response"), NA_real_)]
bh <- merge(bh, CLOSERS[, .(cid, short, last_taught, decided_in)], by = "cid", all.x = TRUE)
bh[, closer := !is.na(short)]
bh[, merger := grepl("Hertford Junior", name)]
bh <- bh[!(closer & year > last_taught)]

# Ofsted for the city's primaries.
# Earlier years: the year-end grade (above).
# 2025-26: Ofsted's latest-inspection file as at 30 September 2026.
#   - A school inspected under the new report cards (from November 2025) takes its
#     worst area: "Urgent improvement" or a category of concern = 2,
#     "Needs attention" = 1.
#   - Otherwise it takes its latest graded (OEIF) inspection. Overall effectiveness is
#     used where given; where it was "Not judged" (graded inspections from September
#     2024), the worst of the four key judgements is used instead.
#   - A later ungraded inspection that raised concerns counts as 1.
gtxt <- c("Good or better", "Requires improvement", "Inadequate")
bh[!is.na(ofs_score), ofs_text := paste0(gtxt[ofs_score + 1], " (grade at 31 Aug)")]
o26 <- fread(file.path(OFS, "Management_information_-_state-funded_schools_-_latest_inspections_as_at_30_Sep_2026.csv"),
             na.strings = c("NULL", ""), showProgress = FALSE)[`Local authority` == "Brighton and Hove"]
num <- function(x) suppressWarnings(as.numeric(x))
AREAS <- c("Inclusion", "Curriculum and teaching", "Achievement", "Attendance and behaviour",
           "Personal development and wellbeing", "Leadership and governance")
KEYJ <- c("Latest OEIF quality of education", "Latest OEIF behaviour and attitudes", "Latest OEIF personal development",
          "Latest OEIF effectiveness of leadership and management")
o26 <- o26[, {
  rc <- unlist(.SD[, AREAS, with = FALSE]); has_rc <- !is.na(`Inspection start date`) & any(!is.na(rc))
  oe <- num(`Latest OEIF overall effectiveness`); kj <- suppressWarnings(max(num(unlist(.SD[, KEYJ, with = FALSE])), na.rm = TRUE))
  g <- if (!is.na(oe) && oe %in% 1:4) oe else if (is.finite(kj) && kj %in% 1:4) kj else NA_real_
  ung <- `Ungraded inspection overall outcome`
  if (has_rc) {
    na_ <- sum(rc == "Needs attention", na.rm = TRUE); ui <- sum(rc == "Urgent improvement", na.rm = TRUE)
    s <- if (ui > 0 || !is.na(`Category of concern`)) 2L else if (na_ > 0) 1L else 0L
    tx <- sprintf("Report card %s: %s", format(as.Date(`Inspection start date`, "%d/%m/%Y"), "%b %Y"),
                  if (ui > 0) sprintf("%d urgent improvement", ui) else if (na_ > 0) sprintf("%d area%s need%s attention", na_, if (na_ > 1) "s" else "", if (na_ > 1) "" else "s")
                  else "all areas expected or better")
  } else if (!is.na(g)) {
    s <- fcase(g <= 2, 0L, g == 3, 1L, default = 2L)
    if (s == 0L && !is.na(ung) && grepl("Concerns", ung)) s <- 1L
    tx <- sprintf("%s %s%s", gtxt[s + 1], format(as.Date(`Inspection start date of latest OEIF graded inspection`, "%d/%m/%Y"), "%b %Y"),
                  if (!is.na(ung) && grepl("Concerns", ung)) "; later ungraded visit raised concerns" else "")
    if (g <= 2 && !(s == 1L)) tx <- sub("Good or better", if (g == 1) "Outstanding" else "Good", tx)
  } else if (!is.na(ung)) {
    # Only an ungraded (section 8) visit on file: it confirms or questions the last grade.
    prev <- ofs_y[cid == .BY$cid][order(year)][.N, grade]
    pg <- if (length(prev) && !is.na(prev)) prev else NA_real_
    s <- if (grepl("Concerns", ung)) 1L else if (grepl("remains (Good|Outstanding)|Improved", ung)) 0L
         else if (!is.na(pg)) fcase(pg <= 2, 0L, pg == 3, 1L, default = 2L) else NA_integer_
    base <- if (grepl("remains Outstanding", ung) || (!is.na(pg) && pg == 1 && !grepl("remains Good", ung))) "Outstanding"
            else if (s %in% 0L) "Good" else if (!is.na(s)) gtxt[s + 1] else NA_character_
    tx <- if (is.na(s)) NA_character_ else sprintf("%s; ungraded visit %s: %s", base,
            format(as.Date(`Date of latest ungraded inspection`, "%d/%m/%Y"), "%b %Y"), sub(" - S5 Next", "", ung))
  } else { s <- NA_integer_; tx <- NA_character_ }
  .(ofs_now = s, ofs_now_text = tx)
}, by = .(cid = final_of(URN))]
o26 <- unique(o26[!is.na(ofs_now)], by = "cid")
saveRDS(o26, file.path(DATA, "primary_ofsted_2026.rds"))   # latest Ofsted status per school (public data), for R/39
bh[o26, on = "cid", `:=`(ofs_score = fifelse(year == "2025-26", i.ofs_now, ofs_score),
                         ofs_text = fifelse(year == "2025-26", i.ofs_now_text, ofs_text))]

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
             ofsted_test = ofsted_test, ipp_check = ipp_check, roc = roc, catch = catch, coefs = coefs,
             signals = signals, train = TRAIN, test = TEST, built_at = Sys.time()),
        file.path(DATA, "primary_closures.rds"))
# National percentiles by year, for the warning lights in R/39 (aggregates only)
LIGHT_VARS <- c("leave_rate", "sick_days", "in_year_pct", "reserve_pct", "util", "pupils_chg3", "income_pp", "income_pp_adj")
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
print(ofsted_test[c("or", "lr", "auc", "share", "weight", "or_ord", "rows")], digits = 3)
print(bh[year == "2025-26", .N, by = .(ofs_score)])
