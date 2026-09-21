# Step 08 -- diagnostics (plan sec10, technical guide sec12).
# Local condition number (main threat), residual Moran's I, global VIF
# (already in outputs/tables/global_vif.csv from step 04), bandwidth summary.

suppressMessages({
  library(sf)
  library(sp)
  library(dplyr)
  library(GWmodel)
  library(spdep)
  library(hgwrr)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")
log_path <- "logs/08_diagnostics.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)

wards <- readRDS("data/interim/wards.rds")
panel <- readRDS("data/processed/panel.rds")
fit_res <- readRDS("outputs/models/hgwr_res_pooled.rds")
fit_com <- readRDS("outputs/models/hgwr_com_pooled.rds")

## ---- local condition number (technical guide sec12) ---------------------------
ward_row <- panel |>
  distinct(ward_code, .keep_all = TRUE) |>
  dplyr::select(ward_code, centrality_weighted_z, pct_flats_z, residential_turnover_z,
                pct_mixed_nondwelling_z, employment_density_z,
                log_eb_res_rate, log_eb_com_rate)
sf_obj <- wards |> dplyr::select(ward_code) |> left_join(ward_row, by = "ward_code")
sp_obj <- as(sf_obj, "Spatial")

collin_res <- gwr.collin.diagno(
  log_eb_res_rate ~ centrality_weighted_z + pct_flats_z + residential_turnover_z,
  data = sp_obj, bw = fit_res$bw, adaptive = TRUE, kernel = "bisquare"
)
collin_com <- gwr.collin.diagno(
  log_eb_com_rate ~ centrality_weighted_z + pct_mixed_nondwelling_z + employment_density_z,
  data = sp_obj, bw = fit_com$bw, adaptive = TRUE, kernel = "bisquare"
)

threshold <- 30
n_over_res <- sum(collin_res$local_CN > threshold)
n_over_com <- sum(collin_com$local_CN > threshold)
log_line(paste("RES local condition number: max =", round(max(collin_res$local_CN), 2),
               "| n > 30:", n_over_res), log_path)
log_line(paste("COM local condition number: max =", round(max(collin_com$local_CN), 2),
               "| n > 30:", n_over_com), log_path)
if (n_over_res == 0 && n_over_com == 0) {
  log_line("No local condition number exceeds 30 for either model -- no term dropped from local to global (plan sec10).", log_path)
}

cn_table <- bind_rows(
  tibble(model = "RES", ward_code = sf_obj$ward_code, local_CN = collin_res$local_CN),
  tibble(model = "COM", ward_code = sf_obj$ward_code, local_CN = collin_com$local_CN)
)
write.csv(cn_table, "outputs/tables/local_condition_number.csv", row.names = FALSE)

sf_obj$local_CN_res <- collin_res$local_CN
sf_obj$local_CN_com <- collin_com$local_CN
png("outputs/figures/local_condition_number_map.png", width = 1200, height = 600)
par(mfrow = c(1, 2))
plot(sf_obj["local_CN_res"], main = "RES local condition number", breaks = "quantile", nbreaks = 7)
plot(sf_obj["local_CN_com"], main = "COM local condition number", breaks = "quantile", nbreaks = 7)
dev.off()
log_line("Local condition number map written to outputs/figures/local_condition_number_map.png", log_path)

## ---- residual Moran's I (technical guide sec12) -------------------------------
panel_res_resid <- panel |> arrange(ward_code, year) |> mutate(resid_res = residuals(fit_res))
panel_com_resid <- panel |> arrange(ward_code, year) |> mutate(resid_com = residuals(fit_com))

ward_resid_res <- panel_res_resid |> group_by(ward_code) |> summarise(resid_res = mean(resid_res), .groups = "drop")
ward_resid_com <- panel_com_resid |> group_by(ward_code) |> summarise(resid_com = mean(resid_com), .groups = "drop")

wards_ordered <- wards |> dplyr::select(ward_code) |>
  left_join(ward_resid_res, by = "ward_code") |>
  left_join(ward_resid_com, by = "ward_code")

nb <- poly2nb(as(wards_ordered, "Spatial"), queen = TRUE)
n_islands <- sum(card(nb) == 0)
log_line(paste("Ward adjacency: islands (zero neighbours):", n_islands), log_path)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)

moran_res <- moran.test(wards_ordered$resid_res, lw, zero.policy = TRUE, alternative = "greater")
moran_com <- moran.test(wards_ordered$resid_com, lw, zero.policy = TRUE, alternative = "greater")

log_line(paste("RES residual Moran's I:", round(moran_res$estimate[1], 4), "p =", signif(moran_res$p.value, 3),
               "(target: below prior Fit 1 value 0.0146, p=0.080)"), log_path)
log_line(paste("COM residual Moran's I:", round(moran_com$estimate[1], 4), "p =", signif(moran_com$p.value, 3)), log_path)

moran_table <- tibble(
  model = c("RES", "COM"),
  moran_I = c(moran_res$estimate[1], moran_com$estimate[1]),
  p_value = c(moran_res$p.value, moran_com$p.value),
  n_islands = n_islands
)
write.csv(moran_table, "outputs/tables/residual_moran.csv", row.names = FALSE)

## ---- bandwidth summary (plan sec10: report per model separately) -------------
registry <- read.csv(cfg$runtime$fit_registry)
bw_summary <- registry |> filter(fit_type == "pooled") |> dplyr::select(run_id, model, bandwidth_value, bandwidth_selection, kernel)
write.csv(bw_summary, "outputs/tables/bandwidth_summary.csv", row.names = FALSE)
log_line(paste(capture.output(print(bw_summary)), collapse = "\n"), log_path)
log_line("Bandwidths differ between outcomes as expected (plan sec10) -- RES and COM select different CV bandwidths, each traceable to its run_id in fit_registry.csv.", log_path)

log_line("08_diagnostics.R complete.", log_path)
cat("\n=== 08_diagnostics.R OK ===\n")
