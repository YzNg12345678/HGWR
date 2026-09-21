# Step 01 -- build the ward-year panel (plan sec4, technical guide sec2-sec7).
# Geography harmonisation -> crime ingest -> exposures -> covariates -> assembly.
# Centrality (step 02) is NOT here; it's its own script per the plan's pipeline.

suppressMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(purrr)
})

source("R/helpers/config.R")
source("R/helpers/nomis.R")
source("R/helpers/geography.R")

cfg <- load_config("config.yml")
set.seed(cfg$seed)
log_path <- "logs/01_build_panel.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("data/interim", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

log_line(paste("Study years included:", paste(cfg$years$include, collapse = ", ")), log_path)

## ---- sec2: geography harmonisation -----------------------------------------
wards <- load_wards(cfg)
log_line(paste("Ward geography pinned:", cfg$geography$ward_vintage,
                "| J =", nrow(wards), "(expected", cfg$geography$ward_count, ")"), log_path)
stopifnot(nrow(wards) == cfg$geography$ward_count)
saveRDS(wards, "data/interim/wards.rds")

ward_recode <- build_ward_recode(cfg)  # WD22CD (raw, 25 city codes) -> ward_code (final, 680)
lsoa_to_ward <- ward_recode |> select(LSOA21CD, ward_code) |> distinct()
stopifnot(!any(duplicated(lsoa_to_ward$LSOA21CD)))  # each LSOA maps to exactly one final ward

## ---- sec3: crime ingest -----------------------------------------------------
read_crime_long <- function(path) {
  raw <- read_csv(path, show_col_types = FALSE, progress = FALSE)
  raw |>
    pivot_longer(matches("^20\\d{4}$"), names_to = "yearmonth", values_to = "count") |>
    mutate(
      year  = as.integer(substr(yearmonth, 1, 4)),
      count = replace_na(count, 0L)
    )
}

crime_hist   <- read_crime_long(cfg$paths$crime_hist)
crime_recent <- read_crime_long(cfg$paths$crime_recent)

hist_months   <- sort(unique(crime_hist$yearmonth))
recent_months <- sort(unique(crime_recent$yearmonth))
log_line(paste0("Historical file months: ", hist_months[1], "..", tail(hist_months, 1)), log_path)
log_line(paste0("Recent file months: ", recent_months[1], "..", tail(recent_months, 1)), log_path)
overlap <- intersect(hist_months, recent_months)
if (length(overlap)) log_line(paste("Overlapping months (deduplicated, recent file wins):", paste(overlap, collapse = ",")), log_path)

crime_all <- bind_rows(
  crime_hist   |> filter(!(yearmonth %in% overlap)),
  crime_recent
)

burglary <- crime_all |> filter(Group == "BURGLARY")

category_map <- cfg$category_map
unmapped <- setdiff(unique(burglary$SubGroup), names(category_map))
if (length(unmapped)) {
  stop("Unmapped burglary categories: ", paste(unmapped, collapse = ", "),
       " -- update config.yml category_map before proceeding (technical guide sec3).")
}
burglary$outcome <- unlist(category_map[burglary$SubGroup])

# Verify no spurious step-change at the category-rename boundary (technical guide sec3)
monthly_check <- burglary |>
  group_by(yearmonth, outcome) |>
  summarise(n = sum(count), .groups = "drop") |>
  arrange(yearmonth)
write_csv(monthly_check, "data/interim/monthly_outcome_totals.csv")
log_line("Monthly RES/COM totals written to data/interim/monthly_outcome_totals.csv for visual step-change check.", log_path)

burglary <- burglary |>
  filter(year %in% cfg$years$include) |>
  rename(LSOA21CD = `LSOA Code`) |>
  left_join(lsoa_to_ward, by = "LSOA21CD")

unmatched_lsoa <- burglary |> filter(is.na(ward_code)) |> pull(LSOA21CD) |> unique()
log_line(paste("LSOAs in crime file with no ward match (outside London, dropped):", length(unmatched_lsoa)), log_path)
burglary <- burglary |> filter(!is.na(ward_code))

crime_ward_year <- burglary |>
  group_by(ward_code, year, outcome) |>
  summarise(count = sum(count), .groups = "drop") |>
  pivot_wider(names_from = outcome, values_from = count, values_fill = 0) |>
  rename(res_count = RES, com_count = COM)

# Zero-count completion: every ward x year in scope must have a row, even all-zero.
panel_skeleton <- expand_grid(ward_code = wards$ward_code, year = cfg$years$include)
crime_ward_year <- panel_skeleton |>
  left_join(crime_ward_year, by = c("ward_code", "year")) |>
  mutate(res_count = replace_na(res_count, 0L), com_count = replace_na(com_count, 0L))

stopifnot(nrow(crime_ward_year) == nrow(wards) * length(cfg$years$include))
log_line(paste("Crime panel assembled:", nrow(crime_ward_year), "ward-year rows,",
                "RES total =", sum(crime_ward_year$res_count),
                "COM total =", sum(crime_ward_year$com_count)), log_path)
saveRDS(crime_ward_year, "data/interim/crime_ward_year.rds")

## ---- sec4/5: buildings -- premises + mixed-use shares ----------------------
buildings <- readRDS("data/interim/buildings_raw.rds")
b_attr <- st_drop_geometry(buildings)

commercial_labels <- unlist(cfg$commercial_use_labels)

# Building-level: any-of across a building's property rows (D9)
building_flags <- b_attr |>
  group_by(unique_building_number) |>
  summarise(
    is_mixed_dwelling    = any(use %in% commercial_labels[c("12", "23")]),
    is_mixed_nondwelling = any(use %in% commercial_labels[c("22", "50")]),
    .groups = "drop"
  )

# One representative point per building for the spatial join (all property
# rows in a building share its footprint -- one point-in-polygon test suffices).
building_geom <- buildings |>
  distinct(unique_building_number, .keep_all = TRUE) |>
  select(unique_building_number) |>
  st_point_on_surface()

building_ward <- st_join(building_geom, wards["ward_code"], join = st_within, left = FALSE) |>
  st_drop_geometry()

building_flags <- building_flags |>
  inner_join(building_ward, by = "unique_building_number")

mixeduse_by_ward <- building_flags |>
  group_by(ward_code) |>
  summarise(
    total_buildings      = n(),
    n_mixed_dwelling     = sum(is_mixed_dwelling),
    n_mixed_nondwelling  = sum(is_mixed_nondwelling),
    .groups = "drop"
  ) |>
  mutate(
    pct_mixed_dwelling    = n_mixed_dwelling / total_buildings * 100,
    pct_mixed_nondwelling = n_mixed_nondwelling / total_buildings * 100
  )

# Property-level: premises count = property ROWS in the 4 commercial use-classes
# (plan sec2's "non-domestic premises count", distinct from the building-level
# mixed-use share above -- see DECISIONS.md D11).
premises_by_ward <- b_attr |>
  filter(use %in% commercial_labels) |>
  inner_join(building_ward, by = "unique_building_number") |>
  count(ward_code, name = "premises")

log_line(paste("Buildings joined to wards:", nrow(building_ward), "of", nrow(building_flags) + sum(is.na(building_ward$ward_code)), "distinct buildings (some may fall outside all 680 ward polygons -- edge buffer/coastline)."), log_path)
saveRDS(mixeduse_by_ward, "data/interim/mixeduse_by_ward.rds")
saveRDS(premises_by_ward, "data/interim/premises_by_ward.rds")

## ---- sec4: residential exposure + covariates from census -------------------
households <- read_nomis_flat(cfg$paths$households, skip = 6) |>
  rename(dwellings = `2021`) |> select(ward_code, dwellings)

accommodation <- read_csv(cfg$paths$accommodation_type, show_col_types = FALSE) |>
  rename(ward_code = `geography code`,
         total_hh  = `Accommodation type: Total: All households`,
         flats     = `Accommodation type: In a purpose-built block of flats or tenement`) |>
  filter(str_starts(ward_code, "E05") | ward_code == "E09000001") |>
  transmute(ward_code, pct_flats = flats / total_hh * 100)

turnover <- read_nomis_flat(cfg$paths$residential_turnover, skip = 6) |>
  transmute(ward_code,
            residential_turnover = 1 - `Address one year ago is the same as the address of enumeration` /
              `Total: All usual residents`)

rm140_total  <- read_nomis_block(cfg$paths$tenure_social_rent, "Total") |> select(ward_code, total_hrp = Total)
rm140_social <- read_nomis_block(cfg$paths$tenure_social_rent, "Rented: Social rented") |> select(ward_code, social_hrp = Total)
pct_social_rented <- rm140_total |>
  left_join(rm140_social, by = "ward_code") |>
  transmute(ward_code, pct_social_rented = social_hrp / total_hrp * 100)

resident_density <- read_nomis_flat(cfg$paths$population_density, skip = 7) |>
  rename(resident_density = `2021`) |> select(ward_code, resident_density)

econ <- read_nomis_flat(cfg$paths$economic_activity, skip = 7)
employed_cols <- c(
  "Economically active (excluding full-time students):In employment",
  "Economically active and a full-time student:In employment"
)
econ <- econ |>
  mutate(employed_residents = rowSums(across(all_of(employed_cols)))) |>
  select(ward_code, employed_residents)

## ---- deprivation: IMD2019 (LSOA11) -> LSOA21 -> ward, population-weighted --
imd <- read_csv(cfg$paths$imd2019_lsoa, show_col_types = FALSE) |>
  transmute(
    LSOA11CD = `LSOA code (2011)`,
    imd_score = `Index of Multiple Deprivation (IMD) Score`,
    imd_pop = `Total population: mid 2015 (excluding prisoners)`
  )

xwalk <- read_csv(cfg$paths$lsoa11_lsoa21_lookup, show_col_types = FALSE) |>
  select(LSOA11CD, LSOA21CD) |>
  distinct()

imd_lsoa21 <- xwalk |>
  left_join(imd, by = "LSOA11CD") |>
  group_by(LSOA11CD) |>
  mutate(n_children = n(), weight = imd_pop / n_children) |>
  ungroup() |>
  inner_join(lsoa_to_ward, by = "LSOA21CD")

deprivation <- imd_lsoa21 |>
  group_by(ward_code) |>
  summarise(deprivation = weighted.mean(imd_score, w = weight, na.rm = TRUE), .groups = "drop")

## ---- assemble covariates ----------------------------------------------------
covariates <- wards |>
  st_drop_geometry() |>
  select(ward_code, area_km2) |>
  left_join(households, by = "ward_code") |>
  left_join(accommodation, by = "ward_code") |>
  left_join(turnover, by = "ward_code") |>
  left_join(pct_social_rented, by = "ward_code") |>
  left_join(resident_density, by = "ward_code") |>
  left_join(econ, by = "ward_code") |>
  left_join(deprivation, by = "ward_code") |>
  left_join(mixeduse_by_ward |> select(ward_code, pct_mixed_dwelling, pct_mixed_nondwelling), by = "ward_code") |>
  left_join(premises_by_ward, by = "ward_code") |>
  mutate(
    premises = replace_na(premises, 0L),
    employment_density = employed_residents / area_km2,
    premises_density = premises / area_km2
  )

log_line("Covariate missingness:", log_path)
miss <- colSums(is.na(covariates))
for (nm in names(miss)) log_line(paste0("  ", nm, ": ", miss[nm], " / ", nrow(covariates)), log_path)
saveRDS(covariates, "data/interim/covariates.rds")

## ---- panel assembly (technical guide sec6) ---------------------------------
panel <- crime_ward_year |>
  left_join(covariates, by = "ward_code") |>
  mutate(
    year_c = year - 2021,
    res_eligible = dwellings > 0 & !is.na(dwellings),
    com_eligible = premises > 0 & !is.na(premises)
  )

n_res_excluded <- sum(!panel$res_eligible[panel$year == cfg$years$include[1]])
n_com_excluded <- sum(!panel$com_eligible[panel$year == cfg$years$include[1]])
log_line(paste("Wards excluded from RES model (dwellings==0 or NA):", n_res_excluded), log_path)
log_line(paste("Wards excluded from COM model (premises==0 or NA):", n_com_excluded), log_path)

# Assert staticity: every non-crime, non-year covariate must be constant within ward.
static_vars <- setdiff(names(covariates), "ward_code")
staticity_check <- panel |>
  group_by(ward_code) |>
  summarise(across(all_of(static_vars), ~ n_distinct(.x, na.rm = TRUE)), .groups = "drop")
non_static <- static_vars[sapply(static_vars, \(v) any(staticity_check[[v]] > 1))]
if (length(non_static)) stop("Non-static covariates found (violates L() requirement): ", paste(non_static, collapse = ", "))

stopifnot(
  nrow(panel) == nrow(wards) * length(cfg$years$include),
  !any(is.na(panel$res_count)), !any(is.na(panel$com_count))
)

saveRDS(panel, "data/processed/panel.rds")

coords <- wards |>
  st_centroid() |>
  st_coordinates() |>
  as.data.frame() |>
  mutate(ward_code = wards$ward_code) |>
  slice(match(sort(unique(panel$ward_code)), ward_code))
saveRDS(coords, "data/processed/coords.rds")

log_line(paste("Panel written: data/processed/panel.rds --", nrow(panel), "rows,", ncol(panel), "columns"), log_path)
log_line("01_build_panel.R complete.", log_path)
cat("\n=== 01_build_panel.R OK ===\n")
