# R/30_primary_inputs.R — inputs for a first primary demand model
# ======================================================================
# A first try at the secondary model's spatial interaction approach for
# Reception (age 4) entry to the city's infant and primary schools.
#
# Published sources only:
#   * Preferences and offers for every infant and primary school, 2016 to
#     2026, transcribed from the council's Reception allocation
#     factsheets in the sibling BH_Schools_2 project
#     (brighton_and_hove_allocations.qmd, which links each factsheet).
#   * The same factsheets' Year 7 counterparts for the ten city
#     secondaries (data/factsheet_panel.rds), for a like-for-like
#     comparison.
#   * Children aged 0 to 4 and 10 to 14 in each Census 2021 Output Area,
#     and routed walking times from every Output Area to every school
#     within 120 minutes, from the School active travel data
#     (doi:10.5281/zenodo.24188820; routes © OpenStreetMap contributors,
#     ODbL; schools from GIAS, OGL). Read from the sibling
#     school_active_travel folder and saved here as a Brighton and Hove
#     subset, so this repository rebuilds without it.
#   * Three schools closed between 2024 and 2025 are not in that data.
#     Their walking times are straight-line distance times the city's
#     median route circuity, at the same 4.8 km/h.
#
# There is no published count of where each school's applicants live,
# so the model is fitted to school totals. See primary.qmd.
#
# Output: data/primary_inputs.rds
# ======================================================================

source(here::here("R", "00_core.R"))
suppressPackageStartupMessages({ library(arrow) })

# Without the trailing slash a drive root comes back with ("E:/"), which
# arrow reads as "E://...", an unknown filesystem.
SIB <- sub("/+$", "", dirname(here::here()))
SAT <- file.path(SIB, "school_active_travel", "data", "out")
YEARS <- 2016:2026
LA <- "E06000043"

# ---- Primary preferences, 2016 to 2026 ------------------------------
# The factsheet tables are data frames in the allocations document. Only
# the parser and the primary_YYYY assignments are evaluated.
qmd <- file.path(SIB, "BH_Schools_2", "brighton_and_hove_allocations.qmd")
tmp <- tempfile(fileext = ".R")
invisible(knitr::purl(qmd, output = tmp, quiet = TRUE, documentation = 0))
env <- new.env()
for (e in parse(tmp, keep.source = FALSE)) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      grepl("^(split_nm|parse_prefs|primary_20[0-9]{2})$", deparse(e[[2]])))
    eval(e, env)
}
prim_raw <- bind_rows(lapply(grep("^primary_20", ls(env), value = TRUE), function(n)
  get(n, env) |> mutate(year = as.integer(sub("primary_", "", n))))) |>
  filter(year %in% YEARS)

# Factsheet name -> the URN of the school's site in the walking data.
# Schools that re-registered on the same site (Benfield, Hangleton,
# Moulsecoomb, Woodingdean) take the current URN. West Hove Infant's two
# sites share one URN and one GIAS location, so they are counted together.
LOOKUP <- tribble(
  ~School, ~urn,
  "Aldrington CE Primary", 114555, "Balfour Primary", 114382,
  "Benfield Primary", 151063, "Bevendean Primary", 114485,
  "Bilingual Primary", 138261, "Brackenbury Primary", 114413,
  "Brunswick Primary", 114446, "Carden Primary", 131789,
  "Carlton Hill Primary", 114381, "City Academy Whitehawk", 139677,
  "Coldean Primary", 114384, "Coombe Road Primary", 114365,
  "Cottesmore St Mary Catholic Primary", 114567, "Downs Infant", 114367,
  "Elm Grove Primary", 114477, "Fairlight Primary", 114487,
  "Goldstone Primary", 114398, "Hangleton Primary", 151062,
  "Hertford Primary", 114368, "Middle Street Primary", 114369,
  "Mile Oak Primary", 114430, "Moulsecoomb Primary", 147680,
  "Our Lady of Lourdes Catholic Primary", 114544, "Patcham Infant", 114373,
  "Peter Gladwin Primary", 114443, "Queens Park Primary", 114478,
  "Rudyard Kipling Primary", 114486, "Saltdean Primary", 114479,
  "St Andrew's CE Primary", 114556, "St Bernadette's Catholic Primary", 114546,
  "St John The Baptist Catholic Primary", 114540, "St Luke's Primary", 114374,
  "St Margaret's CE Primary", 114537, "St Mark's CE Primary", 114545,
  "St Martin's CE Primary", 114539, "St Mary Magdalen Catholic Primary", 114541,
  "St Mary's Catholic Primary", 114570, "St Nicolas CE Primary", 114560,
  "St Paul's CE Primary", 114543, "Stanford Infant", 114377,
  "West Blatchington Primary", 149963, "West Hove Infant", 114428,
  "Westdene Primary", 114380, "Woodingdean Primary", 152424,
  # closed: not in the walking data
  "St Bartholomew's CE Primary", 114538, "St Joseph's Catholic Primary", 114542,
  "St Peter's Community Primary", 114411)

prim <- prim_raw |>
  mutate(School = sub("^West Hove Infant.*", "West Hove Infant", School)) |>
  group_by(year, School) |>
  summarise(pan = sum(PAN), pref1 = sum(No_1st_pref), pref2 = sum(No_2nd_pref),
            pref3 = sum(No_3rd_pref), pref_total = sum(Total), offers = sum(Total_offer),
            .groups = "drop") |>
  left_join(LOOKUP, by = "School")
stopifnot(!anyNA(prim$urn))

# ---- Secondary first preferences, the same years ---------------------
CITY_SEC <- c("Varndean School" = 114579, "Dorothy Stringer School" = 114580,
              "Longhill High School" = 114581, "Blatchington Mill School" = 114606,
              "Hove Park School" = 114607, "Patcham High School" = 114608,
              "Cardinal Newman Catholic School" = 114611,
              "Brighton Aldridge Community Academy" = 136164,
              "Portslade Aldridge Community Academy" = 137063, "King's School" = 139409)
SEC_CATCH <- c("114579" = "DS_Varndean", "114580" = "DS_Varndean", "114581" = "Longhill",
               "114606" = "Hove_Blatch", "114607" = "Hove_Blatch", "114608" = "Patcham",
               "136164" = "BACA", "137063" = "PACA")
sec_pan <- readRDS(file.path(ROOT, "app", "data", "sim_inputs.rds"))$schools |>
  filter(city) |> transmute(urn = as.integer(urn), pan)
sec <- bh_data("factsheet_panel.rds")$factsheets |>
  filter(year %in% YEARS, name %in% names(CITY_SEC)) |>
  transmute(year, School = name, urn = unname(CITY_SEC[name]), pref1, pref_total) |>
  left_join(sec_pan, by = "urn")

# ---- Schools, origins and walking times -------------------------------
sch_all <- read_parquet(file.path(SAT, "schools.parquet"))
schools <- sch_all |>
  filter(urn %in% c(prim$urn, sec$urn)) |>
  transmute(urn, gias_name = name, e, n, religion, pct_fsm,
            faith = case_when(religion == "Roman Catholic" ~ "Catholic",
                              religion == "Church of England" ~ "Church of England",
                              TRUE ~ "None"),
            infant = high_age <= 7)
gias <- readRDS(file.path(SIB, "school_attainment_tool", "data", "gias", "gias_establishments.rds"))
closed <- gias |> filter(as.integer(urn) %in% setdiff(prim$urn, schools$urn)) |>
  transmute(urn = as.integer(urn), gias_name = establishment_name,
            e = as.numeric(easting), n = as.numeric(northing),
            religion = NA_character_,
            faith = case_when(grepl("Catholic", establishment_name) ~ "Catholic",
                              grepl("CofE|CE ", establishment_name) ~ "Church of England",
                              TRUE ~ "None"),
            infant = FALSE)
# Free school meal share (GIAS, latest census) is the one published
# measure of each school's intake to hand for every school. It is missing
# for the three closed schools and one other, which take their phase's
# median and are flagged.
schools <- bind_rows(schools, closed) |>
  mutate(phase = ifelse(urn %in% prim$urn, "primary", "secondary"),
         fsm_imputed = is.na(pct_fsm)) |>
  group_by(phase) |>
  mutate(pct_fsm = ifelse(is.na(pct_fsm), median(pct_fsm, na.rm = TRUE), pct_fsm)) |>
  ungroup() |>
  mutate(
         catchment = unname(SEC_CATCH[as.character(urn)]))
stopifnot(all(prim$urn %in% schools$urn), all(sec$urn %in% schools$urn))

origins <- read_parquet(file.path(SAT, "origins.parquet")) |>
  filter(lad25cd == LA) |>
  transmute(oa21cd, lsoa21cd, e, n, age_0_4, age_10_14)

od <- open_dataset(file.path(SAT, "od", paste0("la=", LA, "_brighton_and_hove"))) |>
  filter(urn %in% schools$urn) |>
  select(oa21cd, urn, straight_m, route_m, walk_min_r5) |>
  collect() |>
  filter(oa21cd %in% origins$oa21cd)

# Every Output Area to every school. A pair beyond the 120-minute search,
# or a school closed before the walking data was built, gets its
# straight-line distance times the median circuity, walked at 4.8 km/h.
circuity <- median(od$route_m / od$straight_m, na.rm = TRUE)
costs <- tidyr::expand_grid(oa21cd = origins$oa21cd, urn = schools$urn) |>
  left_join(od, by = c("oa21cd", "urn")) |>
  left_join(origins |> select(oa21cd, oe = e, on = n), by = "oa21cd") |>
  left_join(schools |> select(urn, se = e, sn = n), by = "urn") |>
  mutate(straight_est = sqrt((oe - se)^2 + (on - sn)^2),
         imputed = is.na(walk_min_r5),
         walk_min = ifelse(imputed, straight_est * circuity / 80, walk_min_r5),
         walk_min = pmax(walk_min, 1)) |>
  select(oa21cd, urn, walk_min, imputed)

# ---- Which secondary catchment each Output Area is in -----------------
# From the secondary model's zones (LSOA by catchment); an LSOA split
# between two catchments goes to the one holding more of its children.
zones <- readRDS(file.path(ROOT, "app", "data", "sim_inputs.rds"))$zones
lsoa_catch <- zones |> group_by(lsoa) |> slice_max(Oi, n = 1, with_ties = FALSE) |>
  ungroup() |> select(lsoa21cd = lsoa, catchment)
origins <- origins |> left_join(lsoa_catch, by = "lsoa21cd")

out <- list(prim = prim, sec = sec, schools = schools, origins = origins, costs = costs,
            circuity = circuity, years = YEARS,
            n_imputed = sum(costs$imputed), n_pairs = nrow(costs),
            n_no_catch = sum(is.na(origins$catchment)), built_at = Sys.time())
saveRDS(out, file.path(DATA, "primary_inputs.rds"))
message(sprintf(
  "Saved data/primary_inputs.rds: %d primary school-years (%d schools), %d secondary school-years, %d OAs; %d of %d pairs imputed; %d OAs without a catchment; circuity %.2f",
  nrow(prim), n_distinct(prim$urn), nrow(sec), nrow(origins), out$n_imputed, out$n_pairs,
  out$n_no_catch, circuity))
