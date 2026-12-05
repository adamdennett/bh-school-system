# R/35_primary_popularity_flows.R — popularity, risk and intake flows
# ======================================================================
# Three things from the primary intake model (R/33, R/34):
#
#   1. Popularity. Each school's published preferences (all ranks) against
#      what a school of its size and location would draw if families had
#      no other reason to prefer one school over another: attractiveness
#      proportional to the admission number, the decay from R/33, that
#      year's four-year-olds. Above 1, more popular than its place in the
#      city implies; below 1, less. Averaged over 2024-2026 and traced back
#      to 2016.
#   2. Pressure on numbers. For each open school: its published fill in
#      2026, the change since 2023, its popularity, and the model's 2029
#      fill (central births, Middle Street closed; R/34). Named results go
#      to data-raw/private/ only.
#   3. Modelled intake flows. The 2026 allocation simulated 40 times,
#      keeping each applicant's home Output Area and the school they were
#      offered, for the flow maps; plus each oversubscribed school's
#      published and modelled furthest offer that year.
#
# Output: data/primary_flows_intake.rds (public: flows, radii, popularity), and
#         data-raw/private/primary_popularity_risk.rds (risk; named, not published)
# ======================================================================

source(here::here("R", "00_core.R"))
ex <- parse(here::here("R", "33_primary_intake.R"))
stop_at <- which(vapply(ex, function(e) grepl("^message\\(\"Profiling", deparse(e)[1]), logical(1)))
for (e in ex[seq_len(stop_at - 1)]) eval(e, globalenv())
X <- bh_data("primary_intake.rds")
BETA <- X$beta
set.seed(20261207)

# ---- 1. Popularity against size and location --------------------------------
neutral <- function(y) {
  py <- P$panel |> filter(year == y)
  W <- setNames(py$pan, py$urn)
  Pm <- pmat_W(BETA, py, W)
  py |> mutate(expected = sum(pref_total) * colSums(origins_by_year(y) * Pm),
               popularity = pref_total / expected)
}
pop_all <- bind_rows(lapply(sort(unique(P$panel$year)), neutral))
pop_now <- pop_all |> filter(year >= 2024) |> group_by(urn) |>
  summarise(School = last(School), popularity = exp(mean(log(popularity))),
            prefs = mean(pref_total), expected = mean(expected), .groups = "drop")
pop_trend <- pop_all |> group_by(urn) |>
  summarise(trend = if (n() >= 5) coef(lm(log(popularity) ~ year))[2] else NA_real_, .groups = "drop")

# ---- 2. Pressure on numbers -----------------------------------------------------
fc <- read_csv(file.path(ROOT, "data-raw", "private", "primary_fill_forecast_2027_2029.csv"),
               show_col_types = FALSE)
risk <- P$panel |> filter(year == 2026, School != "Middle Street Primary") |>
  select(urn, School, pan, offers26 = offers) |>
  left_join(P$panel |> filter(year == 2023) |> select(urn, offers23 = offers, pan23 = pan), by = "urn") |>
  left_join(pop_now |> select(urn, popularity), by = "urn") |>
  left_join(pop_trend, by = "urn") |>
  left_join(fc |> filter(year == 2029) |> select(School, fill29 = fill), by = "School") |>
  mutate(fill26 = offers26 / pan, fill23 = offers23 / pan23,
         flags = (fill26 < 0.6) + (fill29 < 0.6) + (popularity < 0.8) + ((fill26 - fill23) < -0.1),
         band = case_when(flags >= 3 ~ "High", flags == 2 ~ "Watch", TRUE ~ "Lower")) |>
  arrange(desc(flags), fill26)

# ---- 3. Modelled intake flows, 2026 -----------------------------------------------
yr <- 2026
py <- P$panel |> filter(year == yr)
W <- X$W[[as.character(yr)]][as.character(py$urn)]
Pm <- pmat_W(BETA, py, W)
straight <- P$straight[, as.character(py$urn), drop = FALSE]
sib_share <- sib_tab |> filter(year == yr)
ss <- coalesce(sib_share$share[match(py$urn, sib_share$urn)], sib_default)
oy <- origins_by_year(yr)
mean_list <- sum(py$pref_total) / sum(py$pref1)
kids <- bind_rows(lapply(seq_len(RUNS), function(r)
  simulate_year(py, Pm, oy, straight, ss, 4, mean_list)$children |> mutate(run = r)))
flows <- kids |> filter(!is.na(school)) |>
  count(home, school, on_time) |> mutate(children = n / RUNS) |>
  group_by(home, school) |> summarise(children = sum(children),
                                       on_time = sum(children[on_time]), .groups = "drop") |>
  mutate(oa21cd = o$oa21cd[home])

to_ll <- function(e, n) sf::st_coordinates(sf::st_transform(
  sf::st_as_sf(data.frame(e = e, n = n), coords = c("e", "n"), crs = 27700), 4326))
oll <- to_ll(o$e, o$n)
flows <- flows |> mutate(olon = oll[home, 1], olat = oll[home, 2])
sch <- P$sch |> filter(urn %in% py$urn) |> left_join(py |> select(urn, School, pan, offers), by = "urn")
sll <- to_ll(sch$e, sch$n); sch$lon <- sll[, 1]; sch$lat <- sll[, 2]
sch <- sch |> left_join(X$retro |> filter(year == yr) |> select(urn, offers_mod, furthest_mod), by = "urn")
radius <- X$radius_cmp |> filter(!is.na(furthest_mod))

# Popularity is published (agreed 5 Dec 2026); the risk table stays private.
saveRDS(list(year = yr, flows = flows, schools = sch, radius = radius, beta = BETA, runs = RUNS,
             pop_all = pop_all |> select(year, urn, School, pan, pref_total, expected, popularity),
             pop_now = pop_now, pop_trend = pop_trend, built_at = Sys.time()),
        file.path(DATA, "primary_flows_intake.rds"))
saveRDS(list(pop_all = pop_all, pop_now = pop_now, pop_trend = pop_trend, risk = risk,
             built_at = Sys.time()),
        file.path(ROOT, "data-raw", "private", "primary_popularity_risk.rds"))
message("Saved data/primary_flows_intake.rds and data-raw/private/primary_popularity_risk.rds")
print(as.data.frame(pop_now |> arrange(popularity) |> mutate(across(where(is.double), ~ round(.x, 2)))))
print(as.data.frame(risk |> mutate(across(where(is.double), ~ round(.x, 2)))))
