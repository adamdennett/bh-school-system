# R/32_primary_flows.R — modelled flows from the primary demand model
# ======================================================================
# Uses the joint decay from R/31 (school totals and furthest distances
# together), refits the attractiveness terms at that decay, and writes the
# modelled flow of applicants (all preferences) from every Output Area to
# every primary school, for the latest year, plus each school's predicted
# and published furthest distance. Read by primary_summary.qmd.
#
# The model functions are R/31's: its definitions (everything above the
# point where it starts fitting) are evaluated here rather than copied, so
# the two cannot drift apart.
#
# Output: data/primary_flows.rds
# ======================================================================

source(here::here("R", "00_core.R"))
ex <- parse(here::here("R", "31_primary_model.R"))
stop_at <- which(vapply(ex, function(e) grepl("^P <- phase_data", deparse(e)[1]), logical(1)))
for (e in ex[seq_len(stop_at - 1)]) eval(e, globalenv())

M <- bh_data("primary_model.rds")
P <- phase_data("primary")
PT <- c("catholic", "cofe", "infant", "fsm10")
beta <- M$joint_est$est[M$joint_est$evidence == "Both together"]

fn <- function(q) negll(c(beta, q), P, "exp", PT, FALSE, "pref_total")
q <- optim(c(1, rep(0, length(PT))), fn, method = "BFGS")$par
par <- setNames(c(beta, q), c("beta", "alpha", PT))

yr <- max(P$panel$year)
py <- P$panel |> filter(year == yr)
Pm <- pmat(par, P, "exp", PT, FALSE, py)
j <- match(py$urn, P$sch$urn)
scale <- sum(py$pref_total)
o <- I$origins |> arrange(oa21cd)

to_ll <- function(e, n) {
  p <- sf::st_transform(sf::st_as_sf(data.frame(e = e, n = n), coords = c("e", "n"), crs = 27700), 4326)
  sf::st_coordinates(p)
}
oll <- to_ll(o$e, o$n)
sch <- P$sch[j, ] |> mutate(School = py$School, pan = py$pan, obs = py$pref_total)
sll <- to_ll(sch$e, sch$n)
sch$lon <- sll[, 1]; sch$lat <- sll[, 2]

flows <- bind_rows(lapply(seq_along(j), function(k) tibble(
  urn = sch$urn[k], oa21cd = o$oa21cd, olon = oll[, 1], olat = oll[, 2],
  flow = scale * P$o * Pm[, k], walk_min = P$C[, j[k]],
  straight_m = P$straight[, j[k]])))
sch <- sch |> left_join(flows |> group_by(urn) |>
  summarise(pred = sum(flow), mean_min = weighted.mean(walk_min, flow),
            share_10min = sum(flow[walk_min <= 10]) / sum(flow), .groups = "drop"), by = "urn")

# Predicted and published furthest distance at the joint decay, every year
radius <- M$radius |> filter(abs(beta - !!beta) < 1e-9) |>
  left_join(M$far |> select(year, school, urn, places, p5_offers), by = c("year", "school"))

saveRDS(list(par = par, year = yr, flows = flows, schools = sch, radius = radius,
             oa = tibble(oa21cd = o$oa21cd, lon = oll[, 1], lat = oll[, 2],
                         kids = o$age_0_4),
             built_at = Sys.time()),
        file.path(DATA, "primary_flows.rds"))
message(sprintf("Saved data/primary_flows.rds: beta %.3f, %d schools, %d flows", beta,
                nrow(sch), nrow(flows)))
