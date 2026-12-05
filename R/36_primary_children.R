# R/36_primary_children.R — where the city's primary-age children live
# ======================================================================
# Children aged 4 to 10 (Reception to Year 6) by residential postcode,
# with neighbourhood measures to colour them by.
#
# Counts, three steps:
#   1. ONS mid-2025 small-area population estimates, single year of age,
#      ages 4 to 10, by LSOA (Nomis NM_2014_1):
#      data-raw/census/mye_lsoa_age4_10.csv.
#   2. Spread to 2021 Output Areas by each OA's share of its LSOA's
#      Census 2021 children aged 4 to 10, estimated from the five-year
#      bands as 5-9 + 1/5 of 0-4 + 1/5 of 10-14 (Census 2021 TS007A,
#      Nomis NM_2020_1): data-raw/census/ts007a_age5_oa.csv.
#   3. Spread to postcodes by each postcode's share of its OA's households
#      with dependent children (Census 2021 households, ONS postcode
#      directory; the same postcode file the secondary maps use, from
#      BH_Schools_Consultation/bn_postcodes_pop1.csv). Where an OA has no
#      such households recorded at postcode level, its share of all
#      households is used.
#
# Colours:
#   - IDACI and IMD deciles, 2019, by LSOA (from the postcode file).
#   - Share of residents 16+ with Level 4 qualifications or above, and
#     with none, Census 2021 TS067 by OA (Nomis NM_2084_1):
#     data-raw/census/ts067_qualifications_oa.csv.
#   - Share of households deprived in two or more dimensions, Census 2021
#     TS011 by OA (BH_Schools_2/data/TS011_Households_By_Deprivation.csv).
#   - Share of dependent children who are not White, Census 2021 by OA
#     (from the postcode file).
#
# Output: data/primary_children_postcode.csv
# ======================================================================

source(here::here("R", "00_core.R"))
SIB <- dirname(here::here())
CEN <- file.path(ROOT, "data-raw", "census")

# 1. Ages 4 to 10 by LSOA, mid-2025
mye <- read_csv(file.path(CEN, "mye_lsoa_age4_10.csv"), show_col_types = FALSE) |>
  group_by(lsoa = GEOGRAPHY_CODE) |> summarise(kids_lsoa = sum(OBS_VALUE), year = first(DATE_NAME), .groups = "drop")

# 2. OA shares from Census 2021 five-year bands
bands <- read_csv(file.path(CEN, "ts007a_age5_oa.csv"), show_col_types = FALSE) |>
  filter(C2021_AGE_19_NAME %in% c("Aged 4 years and under", "Aged 5 to 9 years", "Aged 10 to 14 years")) |>
  mutate(w = ifelse(C2021_AGE_19_NAME == "Aged 5 to 9 years", 1, 0.2)) |>
  group_by(oa = GEOGRAPHY_CODE) |> summarise(c21 = sum(w * OBS_VALUE), .groups = "drop")

pc <- read_csv(file.path(SIB, "BH_Schools_Consultation", "bn_postcodes_pop1.csv"), show_col_types = FALSE) |>
  transmute(postcode = pcds, oa = oa21, lsoa = lsoa21,
            easting = as.numeric(oseast1m), northing = as.numeric(osnrth1m),
            hh = household_count, hh_ch = pcd_dep_ch_hh_count,
            idaci_decile, imd_decile = index_of_multiple_deprivation_decile,
            oa_ch = total_dep_ch_0_18, oa_ch_nonwhite = non_white_dep_ch_0_18) |>
  filter(!is.na(easting), !is.na(northing), !is.na(oa))

oa <- pc |> distinct(oa, lsoa) |> left_join(bands, by = "oa") |>
  group_by(lsoa) |> mutate(share = c21 / sum(c21)) |> ungroup() |>
  left_join(mye, by = "lsoa") |> mutate(kids_oa = kids_lsoa * share)

# 3. Postcodes
pcd <- pc |> group_by(oa) |>
  mutate(w = if (sum(hh_ch, na.rm = TRUE) > 0) coalesce(hh_ch, 0) / sum(hh_ch, na.rm = TRUE)
             else coalesce(hh, 0) / sum(hh, na.rm = TRUE)) |>
  ungroup() |>
  left_join(oa |> select(oa, kids_oa), by = "oa") |>
  mutate(children = kids_oa * w)

# Neighbourhood measures
q <- read_csv(file.path(CEN, "ts067_qualifications_oa.csv"), show_col_types = FALSE) |>
  tidyr::pivot_wider(id_cols = GEOGRAPHY_CODE, names_from = C2021_HIQUAL_8_NAME, values_from = OBS_VALUE) |>
  transmute(oa = GEOGRAPHY_CODE,
            level4 = `Level 4 qualifications or above` / `Total: All usual residents aged 16 years and over`,
            noqual = `No qualifications` / `Total: All usual residents aged 16 years and over`)
dep <- read_csv(file.path(SIB, "BH_Schools_2", "data", "TS011_Households_By_Deprivation.csv"),
                skip = 8, show_col_types = FALSE, col_names = FALSE) |>
  filter(grepl("^E00", X1)) |>
  transmute(oa = X1, hh_dep2 = (as.numeric(X9) + as.numeric(X11) + as.numeric(X13)) / as.numeric(X3))

out <- pcd |> left_join(q, by = "oa") |> left_join(dep, by = "oa") |>
  mutate(nonwhite_ch = ifelse(oa_ch > 0, oa_ch_nonwhite / oa_ch, NA_real_)) |>
  select(postcode, oa, lsoa, easting, northing, children, idaci_decile, imd_decile,
         level4, noqual, hh_dep2, nonwhite_ch) |>
  filter(children > 0)

write_csv(out, file.path(DATA, "primary_children_postcode.csv"))
message(sprintf("Saved data/primary_children_postcode.csv: %s postcodes, %.0f children aged 4-10 (mid-%s); LSOA total %.0f",
                format(nrow(out), big.mark = ","), sum(out$children), mye$year[1], sum(mye$kids_lsoa)))
print(summary(out |> select(children, level4, noqual, hh_dep2, nonwhite_ch)))
print(sum(is.na(oa$c21))); print(setdiff(mye$lsoa, oa$lsoa))
