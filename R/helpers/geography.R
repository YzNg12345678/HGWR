# Geography harmonisation (technical guide sec2). One pinned ward definition
# for the whole study: WD22, London = LAD22CD prefix E09, City of London's 25
# civic wards unioned into one E09000001 unit (DECISIONS.md D5 -- every
# census-derived covariate this study needs is only ever published at that
# grain nationally, never per civic ward).

suppressMessages({
  library(sf)
  library(dplyr)
})

CITY_CODE <- "E09000001"

#' Load the pinned London ward geography.
#' @return sf with one row per final ward_code (680 rows), area_km2, centroid geometry retained as polygon (caller computes centroids as needed).
load_wards <- function(cfg) {
  w <- st_read(cfg$paths$wards, quiet = TRUE)
  ldn <- w[grepl("^E09", w$LAD22CD), ]
  ldn <- st_transform(ldn, cfg$crs)

  city <- ldn[ldn$LAD22CD == CITY_CODE, ]
  noncity <- ldn[ldn$LAD22CD != CITY_CODE, ]

  city_union <- st_union(st_geometry(city))
  city_row <- st_sf(
    ward_code = CITY_CODE,
    ward_name = "City of London",
    borough_code = CITY_CODE,
    geometry = st_sfc(city_union, crs = cfg$crs)
  )

  noncity_row <- st_sf(
    ward_code = noncity$WD22CD,
    ward_name = noncity$WD22NM,
    borough_code = noncity$LAD22CD,
    geometry = st_geometry(noncity)
  )

  wards <- rbind(noncity_row, city_row)
  wards$area_km2 <- as.numeric(st_area(wards)) / 1e6

  stopifnot(
    nrow(wards) == 680,
    !anyNA(wards$ward_code),
    !any(duplicated(wards$ward_code))
  )
  wards
}

#' Crosswalk from raw WD22CD (as it appears in the LSOA-ward-LAD lookup,
#' still 25 individual City civic-ward codes) to the final modelled
#' ward_code (those 25 collapsed to E09000001, everything else unchanged).
build_ward_recode <- function(cfg) {
  lookup <- read.csv(cfg$paths$lsoa_ward_lad_lookup, fileEncoding = "UTF-8-BOM", check.names = FALSE)
  ldn <- lookup[grepl("^E09", lookup$LAD22CD), ]
  data.frame(
    WD22CD = ldn$WD22CD,
    ward_code = ifelse(ldn$LAD22CD == CITY_CODE, CITY_CODE, ldn$WD22CD),
    LSOA21CD = ldn$LSOA21CD,
    stringsAsFactors = FALSE
  )
}
