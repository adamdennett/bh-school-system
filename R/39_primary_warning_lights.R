# R/39_primary_warning_lights.R — green/amber/red warning lights for every primary
# ======================================================================
# One light per signal that R/38 found useful in looking back at the closures
# (Middle Street above all), weighted by how strongly that signal predicted
# closure in the national model.
#
# Lights and their colours:
#   Signals in the national model are judged against England's primaries in the
#   same year (data/primary_light_cuts.rds, from R/38):
#     red   = in the worst 10% of England's primaries,
#     amber = in the worst 10-25%,
#     green = otherwise.
#   "Worst" follows the sign of the model coefficient. A high income per pupil
#   counts against a school, because in the model it marks a small or shrinking
#   school costing more per child. It is not deprivation funding: R/38 section 2c
#   finds the signal gets stronger once % FSM is held fixed, and more deprived
#   schools were, if anything, less likely to close. It is a marker, not a lever: a
#   school cannot sensibly cut its income, so its lever text points to the roll and
#   to shared costs.
#   The two local admissions signals have no national comparison, so they use
#   fixed lines:
#     Reception places offered: red below 75%, amber below 90%;
#     popularity (first preferences against what size and location predict):
#       red below 0.75, amber below 0.90.
#
# Weights:
#   |log odds ratio per SD| from R/38's national model with workforce terms. This is
#   how much one standard deviation of each signal moves the odds of closing within
#   two years.
#   The admissions signals are not in that model, so each takes the weight of
#   pupils as % of capacity, the national measure closest to them. This is a choice,
#   not an estimate.
#
# Score:
#   the weighted share of lights showing, where red counts 1 and amber 0.5,
#   scaled to 0-100.
#   Each signal uses the school's latest value up to that year, no more than two
#   years old (sickness absence is published later than finance).
#
# Inputs:
#   data-raw/private/primary_closure_panel.rds (R/38; every school named)
#   data/primary_light_cuts.rds
#   data/primary_closures.rds
# Output (public; the page names every open school, by decision of the author, 5 Dec 2026):
#   data/primary_warning_lights.rds (lights, scores, levers; read by primary_warning_lights.qmd)
# ======================================================================

source(here::here("R", "00_core.R"))
suppressPackageStartupMessages({ library(data.table); library(sf) })

bh <- as.data.table(readRDS(file.path(ROOT, "data-raw", "private", "primary_closure_panel.rds")))
cuts <- as.data.table(readRDS(file.path(DATA, "primary_light_cuts.rds")))
C <- readRDS(file.path(DATA, "primary_closures.rds"))
eff <- as.data.table(C$effects)

w_of <- function(t) abs(log(eff$or[match(t, eff$term)]))
LIGHTS <- data.table(
  var    = c("leave_rate", "in_year_pct", "pupils_chg3", "income_pp", "util", "reserve_pct", "sick_days", "rec_fill", "popularity", "ofs_score"),
  label  = c("Teachers leaving", "In-year balance", "Change in pupils (3 yrs)", "Income per pupil", "Pupils vs capacity",
             "Revenue reserve", "Teacher sickness", "Reception places filled", "Popularity", "Ofsted"),
  short  = c("Staff", "Budget", "Roll", "Cost", "Full", "Reserve", "Sick", "Reception", "Demand", "Ofsted"),
  term   = c("leave", "iy", "chg3", "ipp", "util_c", "res", "sick", NA, NA, NA),
  source = c(rep("national", 7), "local", "local", "ofsted"),
  fmt    = c("%.0f%% of teachers", "%+.1f%% of income", "%+.0f%%", "£%s", "%.0f%% full", "%+.1f%% of income",
             "%.1f days per teacher", "%.0f%% of places", "%.2f", "%s"))
LIGHTS[, weight := ifelse(is.na(term), w_of("util_c"), sapply(term, function(t) if (is.na(t)) NA_real_ else w_of(t)))]
LIGHTS[, dir := ifelse(is.na(term), -1, sign(log(eff$or[match(term, eff$term)])))]
LIGHTS[var == "rec_fill" | var == "popularity", dir := -1]
# Ofsted: weight of a one-SD step on 0 (Good+), 1 (RI / needs attention), 2 (Inadequate / urgent) in R/38's test
LIGHTS[var == "ofs_score", `:=`(weight = C$ofsted_test$weight, dir = 1)]
LIGHTS <- LIGHTS[order(-weight)]

YEARS <- sort(unique(bh$year))
bh <- bh[!(merger)]
long <- melt(bh[, c("cid", "year", LIGHTS$var), with = FALSE], id.vars = c("cid", "year"),
             variable.name = "var", value.name = "value", variable.factor = FALSE)
long[, yi := match(year, YEARS)]

# Latest value up to each year, at most two years old
grid <- CJ(cid = unique(bh$cid), var = LIGHTS$var, yi = seq_along(YEARS))
obs <- long[!is.na(value), .(cid, var, oyi = yi, value)]
setkey(obs, cid, var, oyi)
grid[, oyi := yi]
cur <- obs[grid, .(cid, var, yi = i.yi, oyi = x.oyi, value), on = .(cid, var, oyi), roll = 2]
cur <- cur[!is.na(value)]
cur[, `:=`(year = YEARS[yi], obs_year = YEARS[oyi])]
# Current Ofsted status (as at 30 September 2026) for the latest year, for every school.
# R/38 can only attach it to schools with a finance row for that year; academies, whose
# accounts come a year later, would otherwise keep their 31 August 2023 grade.
O26 <- as.data.table(readRDS(file.path(DATA, "primary_ofsted_2026.rds")))
NOWY <- YEARS[length(YEARS)]
cur <- cur[!(var == "ofs_score" & year == NOWY & cid %in% O26$cid)]
cur <- rbind(cur, O26[cid %in% bh$cid, .(cid, var = "ofs_score", yi = length(YEARS), oyi = length(YEARS), value = ofs_now,
                                          year = NOWY, obs_year = NOWY)])

# Colour each light
cur <- merge(cur, LIGHTS[, .(var, dir, source)], by = "var")
cy <- cuts[, .(var = as.character(var), obs_year = year, p10, p25, p75, p90)]
cur <- merge(cur, cy, by = c("var", "obs_year"), all.x = TRUE)
# national cut missing for the year (e.g. sickness not yet published): use the nearest year's
for (v in unique(cur[source == "national" & is.na(p10), var])) {
  have <- cy[var == v]
  idx <- cur[, which(var == v & is.na(p10))]
  near <- have[sapply(cur$obs_year[idx], function(y) which.min(abs(match(have$obs_year, YEARS) - match(y, YEARS))))]
  cur[idx, c("p10", "p25", "p75", "p90") := near[, .(p10, p25, p75, p90)]]
}
cur[, light := fcase(
  var == "rec_fill",   fcase(value < 75, "red", value < 90, "amber", default = "green"),
  var == "popularity", fcase(value < 0.75, "red", value < 0.90, "amber", default = "green"),
  var == "ofs_score",  fcase(value >= 2, "red", value >= 1, "amber", default = "green"),
  dir > 0, fcase(value > p90, "red", value > p75, "amber", default = "green"),
  default = fcase(value < p10, "red", value < p25, "amber", default = "green"))]
cur[, band_text := fcase(
  source == "local", fcase(light == "red", "well below the line", light == "amber", "below the line", default = ""),
  source == "ofsted", "",
  light == "red", "worst 10% in England", light == "amber", "worst 25% in England", default = "")]
cur <- merge(cur, LIGHTS[, .(var, weight)], by = "var")
ofs_txt <- unique(bh[!is.na(ofs_text), .(cid, obs_year = year, ofs_text)], by = c("cid", "obs_year"))
cur <- merge(cur, ofs_txt, by = c("cid", "obs_year"), all.x = TRUE)
cur[var != "ofs_score", ofs_text := NA_character_]
cur[O26, on = .(cid), ofs_text := fifelse(var == "ofs_score" & year == NOWY, i.ofs_now_text, ofs_text)]

score <- cur[, .(score = 100 * sum(weight * fcase(light == "red", 1, light == "amber", 0.5, default = 0)) / sum(weight),
                 n_lights = .N, n_red = sum(light == "red"), n_amber = sum(light == "amber"),
                 weight_shown = sum(weight),
                 score_no_ofsted = 100 * sum((var != "ofs_score") * weight * fcase(light == "red", 1, light == "amber", 0.5, default = 0)) /
                   sum((var != "ofs_score") * weight)), by = .(cid, year)]
score[, weight_shown := weight_shown / sum(LIGHTS$weight)]
# School details from its latest row; yearly figures where that year has a row.
# Academies' accounts come a year later, so a school with no row for the latest year
# keeps its place for one year using its carried-forward lights.
fixed <- bh[order(cid, year)][, .SD[.N], by = cid][
  , .(cid, name, short, closer, last_taught, decided_in, academy, easting, northing, last_yi = match(year, YEARS))]
yearly <- unique(bh[, .(cid, year, pupils, p_wf, p_base)], by = c("cid", "year"))
score <- merge(score, fixed, by = "cid")
score <- merge(score, yearly, by = c("cid", "year"), all.x = TRUE)
score <- score[match(year, YEARS) <= last_yi + 1 & (!closer | year <= last_taught)]
score[, pupils := nafill(pupils, "locf"), by = cid]
score[, rank := frank(-score, ties.method = "min"), by = year]
score[, overall := fcase(score >= 35, "red", score >= 15, "amber", default = "green")]

# Back-test: the four closures, in the years before the decision
nsch <- score[, .(n_sch = .N), by = year]
back <- merge(score[closer == TRUE, .(short, year, decided_in, score, score_no_ofsted, rank)], nsch, by = "year")
city <- score[closer == FALSE, .(p50 = median(score), p75 = quantile(score, 0.75),
                                                 p90 = quantile(score, 0.90), n = .N), by = year]

# Snapshot: open schools, latest year
NOW <- max(score[closer == FALSE, year])
now <- score[year == NOW & closer == FALSE]
now[, rank := frank(-score, ties.method = "min")]          # among open schools only
pts <- st_transform(st_as_sf(now, coords = c("easting", "northing"), crs = 27700), 4326)
now[, `:=`(lon = st_coordinates(pts)[, 1], lat = st_coordinates(pts)[, 2])]
now_lights <- cur[year == NOW & cid %in% now$cid]

# ---- What would move the dial ------------------------------------------------------------
# For each light that is not green: the value that would make it amber and the value that
# would make it green, as the same thresholds (England's 10th/25th percentile for that year,
# or the local lines), in practical units where possible, and how many score points
# turning it green is worth.
# Path out of the zone: lights are fixed in order of points gained until the score drops
# below the next line down (red 35 -> amber, amber 15 -> green).
pop_all <- as.data.table(bh_data("primary_flows_intake.rds")$pop_all)
pop_last <- pop_all[order(year)][, .SD[.N], by = urn][, .(cid = as.integer(urn), pref_total, expected)]
ctx <- bh[order(cid, year)][!is.na(income), .SD[.N], by = cid][, .(cid, income, capacity, pupils_fin = pupils)]
ctx_adm <- bh[order(cid, year)][!is.na(pan), .SD[.N], by = cid][, .(cid, pan, offers = rec_fill * pan / 100)]
ctx <- merge(merge(merge(now[, .(cid, score, weight_shown_abs = weight_shown * sum(LIGHTS$weight))], ctx, by = "cid", all.x = TRUE),
                   ctx_adm, by = "cid", all.x = TRUE), pop_last, by = "cid", all.x = TRUE)
# % FSM (GIAS, via primary_inputs.rds): where it is high, much of a high income per pupil is
# deprivation funding, which R/38 section 2c found did not go before closure.
FSM_HIGH <- 40
fsm_now <- as.data.table(bh_data("primary_inputs.rds")$schools)[, .(cid = as.integer(urn), fsm = pct_fsm)]
ctx <- merge(ctx, unique(fsm_now, by = "cid"), by = "cid", all.x = TRUE)
ctx[is.na(fsm), fsm := 0]
lv <- merge(now_lights[light != "green", .(cid, var, value, light, weight, p10, p25, p75, p90, obs_year)],
            LIGHTS[, .(var, label, dir)], by = "var")
lv <- merge(lv, ctx, by = "cid")
lv[, `:=`(to_green = fcase(var == "rec_fill", 90, var == "popularity", 0.90, var == "ofs_score", 0, dir > 0, p75, default = p25),
          to_amber = fcase(var == "rec_fill", 75, var == "popularity", 0.75, var == "ofs_score", 1, dir > 0, p90, default = p10))]
lv[, points := 100 * weight * fifelse(light == "red", 1, 0.5) / weight_shown_abs]
k <- function(x) sprintf("£%sk", prettyNum(round(x / 1000), big.mark = ","))
lv[, action := fcase(
  var == "in_year_pct", sprintf("Bring the in-year balance up to %+.1f%% of income (now %+.1f%%): about %s a year better.",
                                to_green, value, k((to_green - value) / 100 * income)),
  var == "reserve_pct", sprintf("Rebuild the reserve to %+.1f%% of income (now %+.1f%%): about %s.",
                                to_green, value, k((to_green - value) / 100 * income)),
  var == "leave_rate", sprintf("Keep teachers leaving to %.0f%% a year or less (last year %.0f%%).", to_green, value),
  var == "sick_days", sprintf("Teacher sickness below %.1f days per teacher (now %.1f).", to_green, value),
  var == "util", sprintf("Fill %.0f%% of capacity (now %.0f%%): about %d more pupils, or about %d fewer places.",
                         to_green, value, pmax(0L, as.integer(ceiling(to_green / 100 * capacity - pupils_fin))),
                         pmax(0L, as.integer(ceiling(capacity - pupils_fin / (to_green / 100))))),
  var == "income_pp" & fsm >= FSM_HIGH,
    sprintf("Not something to cut. Much of this school's income per pupil (now £%s) is deprivation funding: %.0f%% of its pupils are eligible for free school meals. Nationally, that part did not go before closure (more deprived schools were, if anything, less likely to close), so this light overstates the risk here.%s",
            prettyNum(round(value, -1), big.mark = ","), fsm,
            fifelse(pupils_fin < 210, " The roll is also small, which is the part that did matter: more pupils, or costs shared with other schools, would bring it down.", "")),
  var == "income_pp", sprintf("Not something to cut: income per pupil (now £%2$s) is high because fixed costs are spread over few children. It comes back towards £%1$s with more pupils (about %3$d at today's income), or with costs shared with other schools: a shared head or business manager, or federation. That is a question for the council and trust, not the school alone.",
                              prettyNum(round(to_green, -1), big.mark = ","), prettyNum(round(value, -1), big.mark = ","),
                              pmax(0L, as.integer(ceiling(income / to_green - pupils_fin)))),
  var == "pupils_chg3", sprintf("A roll falling no faster than %+.0f%% over three years (now %+.0f%%), which mostly follows the area's birth numbers.", to_green, value),
  var == "rec_fill", sprintf("Offer 90%% of Reception places (now %.0f%%): about %d more offers, or an admission number of %d.",
                             value, pmax(0L, as.integer(ceiling(0.9 * pan - offers))), as.integer(floor(offers / 0.9 / 15) * 15)),
  var == "popularity", sprintf("First preferences at 0.9 of what size and location predict (now %.2f): about %d more first preferences.",
                               value, pmax(0L, as.integer(ceiling(0.9 * expected - pref_total)))),
  var == "ofs_score", "A Good, or Expected standard, outcome at the next inspection.",
  default = NA_character_)]
lv[var == "rec_fill" & as.integer(floor(offers / 0.9 / 15) * 15) < 15,
   action := sprintf("Offer 90%% of Reception places (now %.0f%%): about %d more offers.", value, as.integer(ceiling(0.9 * pan - offers)))]
setorder(lv, cid, -points)
lv[, `:=`(after = score - cumsum(points)), by = cid]
lv[, line := fifelse(score >= 35, 35, 15)]
lv[, on_path := { a <- after; first_below <- which(a < line)[1]; if (is.na(first_below)) rep(TRUE, .N) else seq_len(.N) <= first_below }, by = cid]
path <- lv[on_path == TRUE, .(n_steps = .N, final = min(after), reaches = fifelse(min(after) < line[1], fifelse(line[1] == 35, "amber", "green"), "not below the line")),
           by = cid]
lv[, to_green_path := { fb <- which(after < 15)[1]; if (is.na(fb)) rep(TRUE, .N) else seq_len(.N) <= fb }, by = cid]
path <- merge(path, lv[to_green_path == TRUE, .(n_to_green = .N, final_green = min(after)), by = cid], by = "cid")
now <- merge(now, path, by = "cid", all.x = TRUE)

saveRDS(list(lights = LIGHTS, back = back, city = city, now = now, now_lights = now_lights, levers = lv,
             score_hist = score[closer == FALSE, .(cid, year, score)],
             now_year = NOW, built_at = Sys.time()),
        file.path(DATA, "primary_warning_lights.rds"))
message("Saved data/primary_warning_lights.rds")
print(lv[cid == now[which.max(score), cid], .(label, light, points = round(points, 1), after = round(after), on_path, action)])
print(LIGHTS[, .(label, weight = round(weight, 3), dir, source)])
print(back[order(short, year), .(short, year, decided_in, score = round(score), no_ofs = round(score_no_ofsted), rank, n_sch)])
print(city, digits = 3)
print(now[order(-score), .(name, score = round(score), overall, n_red, n_amber, n_lights)][1:15])
print(now[, .N, by = overall])
print(now[, .(cor_with_without = cor(score, score_no_ofsted))])
print(cur[year == NOW & var == "ofs_score", .N, by = .(light, obs_year)])
