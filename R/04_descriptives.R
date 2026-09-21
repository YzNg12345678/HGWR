# Step 04 -- distributions, global VIF, z-standardisation for later HGWR use
# (pipeline list; technical guide sec8 transformation/standardisation rule).

suppressMessages({
  library(dplyr)
  library(car)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")
log_path <- "logs/04_descriptives.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)

panel <- readRDS("data/processed/panel.rds")

## ---- 2026 partiality confirmation (plan sec3) --------------------------------
log_line(paste("2026 confirmed excluded: 'recent' crime file only covers",
               cfg$years$month_coverage$recent_file[1], "to", cfg$years$month_coverage$recent_file[2],
               "-- 2026 would be Jan-Aug only (8/12 months), correctly excluded as trailing-partial."), log_path)

## ---- Table 1: descriptives ---------------------------------------------------
desc_vars <- c("res_count", "com_count", "res_raw_rate", "res_eb_rate", "com_raw_rate", "com_eb_rate",
               "dwellings", "premises", "centrality_weighted", "centrality_raw", "centrality_local",
               "pct_flats", "residential_turnover", "pct_social_rented", "deprivation", "resident_density",
               "employment_density", "premises_density", "pct_mixed_dwelling", "pct_mixed_nondwelling")

table1 <- panel |>
  summarise(across(all_of(desc_vars), list(
    mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE),
    min = ~min(.x, na.rm = TRUE), max = ~max(.x, na.rm = TRUE)
  ), .names = "{.col}__{.fn}")) |>
  tidyr::pivot_longer(everything(), names_to = c("variable", "stat"), names_sep = "__") |>
  tidyr::pivot_wider(names_from = stat, values_from = value)
write.csv(table1, "outputs/tables/table1_descriptives.csv", row.names = FALSE)
log_line("Table 1 (descriptives) written to outputs/tables/table1_descriptives.csv", log_path)

## ---- distribution plots -------------------------------------------------------
png("outputs/figures/distributions_counts.png", width = 1000, height = 500)
par(mfrow = c(1, 2))
hist(panel$res_count, main = "RES burglary count (ward-year)", xlab = "count", breaks = 30)
hist(panel$com_count, main = "COM burglary count (ward-year)", xlab = "count", breaks = 30)
dev.off()

png("outputs/figures/distributions_rates.png", width = 1000, height = 500)
par(mfrow = c(1, 2))
hist(panel$log_eb_res_rate, main = "log EB RES rate", xlab = "log rate", breaks = 30)
hist(panel$log_eb_com_rate, main = "log EB COM rate", xlab = "log rate", breaks = 30)
dev.off()
log_line("Distribution plots written to outputs/figures/.", log_path)

## ---- global VIF (technical guide implied -- diagnostic OLS on each RHS) ------
res_terms <- c("centrality_weighted", "pct_flats", "residential_turnover",
               "pct_social_rented", "deprivation", "resident_density")
com_terms <- c("centrality_weighted", "pct_mixed_nondwelling", "employment_density",
               "pct_mixed_dwelling", "premises_density", "deprivation")

fit_res <- lm(reformulate(res_terms, response = "log_eb_res_rate"), data = panel)
fit_com <- lm(reformulate(com_terms, response = "log_eb_com_rate"), data = panel)

vif_res <- car::vif(fit_res)
vif_com <- car::vif(fit_com)

vif_table <- bind_rows(
  data.frame(model = "RES", term = names(vif_res), vif = as.numeric(vif_res)),
  data.frame(model = "COM", term = names(vif_com), vif = as.numeric(vif_com))
)
write.csv(vif_table, "outputs/tables/global_vif.csv", row.names = FALSE)
log_line(paste(capture.output(print(vif_table)), collapse = "\n"), log_path)
high_vif <- vif_table |> filter(vif > 5)
if (nrow(high_vif)) {
  log_line(paste("VIF > 5 flagged:", paste(paste0(high_vif$model, ":", high_vif$term, "=", round(high_vif$vif, 2)), collapse = ", ")), log_path)
} else {
  log_line("No global VIF > 5 -- no multicollinearity flag at this stage.", log_path)
}

## ---- z-standardisation for HGWR (technical guide sec8) -----------------------
z_vars <- c("centrality_weighted", "centrality_raw", "centrality_local",
            "pct_flats", "residential_turnover", "pct_social_rented", "deprivation", "resident_density",
            "employment_density", "premises_density", "pct_mixed_dwelling", "pct_mixed_nondwelling")

panel_z <- panel |>
  mutate(across(all_of(z_vars), ~ as.numeric(scale(.x)), .names = "{.col}_z"))

saveRDS(panel_z, "data/processed/panel.rds")
log_line(paste("z-standardised covariates added (suffix _z):", paste(z_vars, collapse = ", ")), log_path)
log_line(paste("Panel now:", ncol(panel_z), "columns,", nrow(panel_z), "rows"), log_path)
log_line("04_descriptives.R complete.", log_path)
cat("\n=== 04_descriptives.R OK ===\n")
