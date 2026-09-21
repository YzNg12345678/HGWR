# Ad-hoc descriptive analysis of the crime OUTCOME variables (RES + COM burglary), extending
# adhoc_iv_descriptives.R. Not part of the numbered plan pipeline; reads existing outputs only.
#
# Unlike the covariates, crime counts/rates DO vary by year (confirmed: nonzero within-ward SD
# across 2021/2022/2023/2025), so two complementary ward-level summaries are used:
#   - total raw count summed across the 4 study years (crime volume)
#   - mean EB-shrunk rate across the 4 study years (the model's actual dependent variable,
#     after empirical-Bayes shrinkage per plan's EB step -- 03_eb_shrinkage.R)

suppressMessages({
  library(dplyr)
  library(ggplot2)
  library(sf)
  library(scales)
  library(tidyr)
})

out_dir_fig <- "outputs/figures/crime_descriptives"
out_dir_tab <- "outputs/tables"
dir.create(out_dir_fig, showWarnings = FALSE, recursive = TRUE)
dir.create(out_dir_tab, showWarnings = FALSE, recursive = TRUE)

panel <- readRDS("data/processed/panel.rds")
wards <- readRDS("data/interim/wards.rds")

ward_level <- panel |>
  group_by(ward_code) |>
  summarise(
    res_total   = sum(res_count),
    com_total   = sum(com_count),
    res_eb_mean = mean(res_eb_rate),
    com_eb_mean = mean(com_eb_rate),
    .groups = "drop"
  )

map_data <- wards |> left_join(ward_level, by = "ward_code")

outcomes <- tibble::tribble(
  ~var,          ~label,                                  ~unit,
  "res_total",   "Residential burglary, total count",     "count (2021+2022+2023+2025)",
  "res_eb_mean", "Residential burglary, EB rate",          "mean EB-shrunk rate/dwelling, 4yr",
  "com_total",   "Commercial burglary, total count",       "count (2021+2022+2023+2025)",
  "com_eb_mean", "Commercial burglary, EB rate",           "mean EB-shrunk rate/premises, 4yr"
)

## ---- summary stats -------------------------------------------------------------
summary_tbl <- ward_level |>
  summarise(across(all_of(outcomes$var), list(
    mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE),
    min = ~min(.x, na.rm = TRUE), median = ~median(.x, na.rm = TRUE),
    max = ~max(.x, na.rm = TRUE)
  ), .names = "{.col}__{.fn}")) |>
  pivot_longer(everything(), names_to = c("variable", "stat"), names_sep = "__") |>
  pivot_wider(names_from = stat, values_from = value) |>
  left_join(outcomes, by = c("variable" = "var")) |>
  select(variable, label, unit, mean, sd, min, median, max)
write.csv(summary_tbl, file.path(out_dir_tab, "crime_descriptives_summary.csv"), row.names = FALSE)

## ---- top/bottom 5 wards per outcome (context for the maps) ---------------------
top_bottom <- purrr::map_dfr(outcomes$var, function(v) {
  d <- ward_level |> select(ward_code, value = all_of(v)) |>
    left_join(st_drop_geometry(wards) |> select(ward_code, ward_name, borough_code), by = "ward_code") |>
    arrange(desc(value))
  bind_rows(
    head(d, 5) |> mutate(rank_type = "top5"),
    tail(d, 5) |> mutate(rank_type = "bottom5")
  ) |> mutate(variable = v)
})
write.csv(top_bottom, file.path(out_dir_tab, "crime_top_bottom_wards.csv"), row.names = FALSE)

## ---- per-outcome histogram + choropleth -----------------------------------------
safe_name <- function(x) gsub("_", "-", x)

for (i in seq_len(nrow(outcomes))) {
  v <- outcomes$var[i]; lab <- outcomes$label[i]
  x <- ward_level[[v]]

  p_hist <- ggplot(ward_level, aes(x = .data[[v]])) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#8a2e22", colour = "white", linewidth = 0.2) +
    geom_density(colour = "#1f2a22", linewidth = 0.8) +
    geom_rug(alpha = 0.25, colour = "#8a2e22") +
    labs(title = lab, subtitle = paste0("n=", sum(!is.na(x)), "  mean=", signif(mean(x, na.rm=TRUE), 4),
                                          "  sd=", signif(sd(x, na.rm=TRUE), 4)),
         x = v, y = "density") +
    theme_minimal(base_size = 13) +
    theme(plot.title = element_text(face = "bold"))
  ggsave(file.path(out_dir_fig, paste0("hist_", safe_name(v), ".png")), p_hist,
         width = 6.5, height = 4.5, dpi = 130, bg = "white")

  p_map <- ggplot(map_data) +
    geom_sf(aes(fill = .data[[v]]), colour = "grey40", linewidth = 0.05) +
    scale_fill_viridis_c(option = "B", name = v, na.value = "grey85") +
    labs(title = lab, subtitle = "London wards (WD22), n=680") +
    theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold"), legend.position = "right")
  ggsave(file.path(out_dir_fig, paste0("map_", safe_name(v), ".png")), p_map,
         width = 6, height = 5, dpi = 130, bg = "white")
}

cat("\n=== adhoc_crime_descriptives.R OK ===\n")
cat("Wrote", nrow(outcomes), "histogram + map PNGs to", out_dir_fig, "\n")
cat("Wrote summary + top/bottom-ward tables to", out_dir_tab, "\n")
