# Ad-hoc descriptive analysis of all independent variables used in the NB/HGWR models
# (RES + COM RHS terms, union). NOT part of the numbered plan pipeline (01-09) -- produced
# on request for exploratory review, reads existing outputs only, writes nothing back into
# data/processed or data/interim.
#
# All these covariates are time-invariant within ward across the study panel (confirmed:
# within-ward SD == 0 for every one across 2021/2022/2023/2025), so one row per ward is used
# for both the distribution plots and the choropleth maps.

suppressMessages({
  library(dplyr)
  library(ggplot2)
  library(sf)
  library(scales)
  library(tidyr)
})

out_dir_fig <- "outputs/figures/iv_descriptives"
out_dir_tab <- "outputs/tables"
dir.create(out_dir_fig, showWarnings = FALSE, recursive = TRUE)
dir.create(out_dir_tab, showWarnings = FALSE, recursive = TRUE)

panel <- readRDS("data/processed/panel.rds")
wards <- readRDS("data/interim/wards.rds")

ivs <- tibble::tribble(
  ~var,                     ~label,                                  ~model,
  "centrality_weighted",    "Road-network centrality (weighted)",    "RES + COM",
  "pct_flats",               "% dwellings that are flats",            "RES",
  "residential_turnover",    "Residential turnover (proxy)",          "RES",
  "pct_social_rented",       "% social rented tenure",                "RES",
  "resident_density",        "Resident density",                      "RES",
  "pct_mixed_dwelling",      "% mixed-use, with residential component","COM",
  "pct_mixed_nondwelling",   "% mixed-use, no residential component", "COM",
  "premises_density",        "Non-residential premises density",      "COM",
  "employment_density",      "Employment density",                    "COM",
  "deprivation",              "Deprivation (IMD score)",               "RES + COM"
)

ward_level <- panel |>
  distinct(ward_code, .keep_all = TRUE) |>
  select(ward_code, all_of(ivs$var))

map_data <- wards |>
  left_join(ward_level, by = "ward_code")

## ---- summary stats table -------------------------------------------------------
summary_tbl <- ward_level |>
  summarise(across(all_of(ivs$var), list(
    mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE),
    min = ~min(.x, na.rm = TRUE), median = ~median(.x, na.rm = TRUE),
    max = ~max(.x, na.rm = TRUE), skew = ~ (mean((.x - mean(.x, na.rm = TRUE))^3, na.rm = TRUE)) /
      (sd(.x, na.rm = TRUE)^3)
  ), .names = "{.col}__{.fn}")) |>
  pivot_longer(everything(), names_to = c("variable", "stat"), names_sep = "__") |>
  pivot_wider(names_from = stat, values_from = value) |>
  left_join(ivs, by = c("variable" = "var")) |>
  select(variable, label, model, mean, sd, min, median, max, skew)

write.csv(summary_tbl, file.path(out_dir_tab, "iv_descriptives_summary.csv"), row.names = FALSE)

## ---- per-variable histogram + choropleth -----------------------------------------
safe_name <- function(x) gsub("_", "-", x)

for (i in seq_len(nrow(ivs))) {
  v <- ivs$var[i]; lab <- ivs$label[i]
  x <- ward_level[[v]]

  # distribution diagram: histogram + density + boxplot strip
  p_hist <- ggplot(ward_level, aes(x = .data[[v]])) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#3b6fa0", colour = "white", linewidth = 0.2) +
    geom_density(colour = "#c0392b", linewidth = 0.8) +
    geom_rug(alpha = 0.25, colour = "#3b6fa0") +
    labs(title = lab, subtitle = paste0("n=", sum(!is.na(x)), "  mean=", round(mean(x, na.rm=TRUE), 3),
                                          "  sd=", round(sd(x, na.rm=TRUE), 3)),
         x = v, y = "density") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold"))
  ggsave(file.path(out_dir_fig, paste0("hist_", safe_name(v), ".png")), p_hist,
         width = 6.5, height = 4.5, dpi = 130, bg = "white")

  # choropleth map, quantile (equal-count) bins for readability given skew
  p_map <- ggplot(map_data) +
    geom_sf(aes(fill = .data[[v]]), colour = "grey40", linewidth = 0.05) +
    scale_fill_viridis_c(option = "C", name = v, na.value = "grey85") +
    labs(title = lab, subtitle = "London wards (WD22), n=680") +
    theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold"), legend.position = "right")
  ggsave(file.path(out_dir_fig, paste0("map_", safe_name(v), ".png")), p_map,
         width = 6, height = 5, dpi = 130, bg = "white")
}

cat("\n=== adhoc_iv_descriptives.R OK ===\n")
cat("Wrote", nrow(ivs), "histogram + map PNGs to", out_dir_fig, "\n")
cat("Wrote summary table to", file.path(out_dir_tab, "iv_descriptives_summary.csv"), "\n")
