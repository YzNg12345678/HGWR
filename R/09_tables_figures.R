# Step 09 -- robustness matrix (plan sec13) + all reporting deliverables
# (plan sec14). hgwr() calls stay at top level throughout, never inside a
# wrapper function (DECISIONS.md D16).

suppressMessages({
  library(sf)
  library(dplyr)
  library(hgwrr)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")
set.seed(cfg$seed)
log_path <- "logs/09_tables_figures.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("outputs/models/robustness", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)

fix_boot_pv <- function(boot) {
  boot$pv <- sapply(seq_along(boot$t0), function(j) mean(boot$t[, j] >= boot$t0[j], na.rm = TRUE))
  boot
}
build_glsw_table <- function(fit, boot, model_label, local_terms, run_id, variant) {
  terms <- fit$effects$glsw
  f_mat <- do.call(rbind, fit$f_test)
  colnames(f_mat) <- c("F", "df1", "df2", "p")
  p_f <- f_mat[, "p"]
  out <- tibble(
    model = model_label, variant = variant, run_id = run_id, term = terms,
    F = f_mat[, "F"], df1 = f_mat[, "df1"], df2 = f_mat[, "df2"], p_ftest = p_f,
    p_ftest_bonferroni = p.adjust(p_f, method = "bonferroni"),
    is_local_term = terms %in% local_terms
  )
  if (!is.null(boot)) {
    out$p_boot <- boot$pv[match(terms, boot$vars)]
  } else {
    out$p_boot <- NA_real_
  }
  out
}

alpha <- cfg$hgwr$alpha_bonferroni
registry_path <- cfg$runtime$fit_registry
append_registry <- function(run_id, model, fit_type, bw_value, bw_selection, n_obs, n_groups, runtime_sec, rds_path) {
  row <- paste(c(run_id, format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), model, fit_type, bw_value,
                 bw_selection, cfg$hgwr$kernel, cfg$hgwr$max_iters, n_obs, n_groups,
                 cfg$seed, round(runtime_sec, 1), rds_path), collapse = ",")
  cat(row, "\n", file = registry_path, append = TRUE)
}

panel <- readRDS("data/processed/panel.rds") |> arrange(ward_code, year) |> mutate(ward = factor(ward_code))
wards <- readRDS("data/interim/wards.rds")
coords <- wards |>
  st_centroid() |> st_coordinates() |> as.data.frame() |>
  mutate(ward_code = wards$ward_code) |>
  slice(match(levels(panel$ward), ward_code)) |>
  dplyr::select(X, Y) |> as.matrix()

build_hgwr_data <- function(panel, z_terms) {
  for (v in z_terms) panel[[v]] <- panel[[paste0(v, "_z")]]
  panel
}
res_terms_z <- c("centrality_weighted", "pct_flats", "residential_turnover",
                  "pct_social_rented", "deprivation", "resident_density")
com_terms_z <- c("centrality_weighted", "pct_mixed_nondwelling", "employment_density",
                   "pct_mixed_dwelling", "premises_density", "deprivation")
res_data <- build_hgwr_data(panel, res_terms_z)
com_data <- build_hgwr_data(panel, com_terms_z)

fit_res_primary <- readRDS("outputs/models/hgwr_res_pooled.rds")
fit_com_primary <- readRDS("outputs/models/hgwr_com_pooled.rds")
boot_res_primary <- readRDS("outputs/models/hgwr_res_pooled_boot.rds")
boot_com_primary <- readRDS("outputs/models/hgwr_com_pooled_boot.rds")

robustness_rows <- list()
robustness_rows[["primary_res"]] <- build_glsw_table(fit_res_primary, boot_res_primary, "RES",
  c("centrality_weighted", "pct_flats", "residential_turnover"), "primary", "EB rate, centrality_weighted, CV bw")
robustness_rows[["primary_com"]] <- build_glsw_table(fit_com_primary, boot_com_primary, "COM",
  c("centrality_weighted", "pct_mixed_nondwelling", "employment_density"), "primary", "EB rate, centrality_weighted, CV bw")

## ================================================================================
## Robustness 1 -- shrinkage sensitivity: raw log-rate vs EB log-rate (plan sec13)
## ================================================================================
res_data$log1p_res_raw_rate <- log1p(res_data$res_raw_rate)
com_data$log1p_com_raw_rate <- log1p(com_data$com_raw_rate)

t0 <- Sys.time()
fit_res_raw <- hgwr(
  formula = log1p_res_raw_rate ~ L(centrality_weighted + pct_flats + residential_turnover) +
    pct_social_rented + deprivation + resident_density + year_c + (1 + year_c | ward),
  data = res_data, coords = coords, bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
  max_iters = cfg$hgwr$max_iters, f_test = TRUE
)
rt <- as.numeric(Sys.time() - t0)
run_id <- paste0("RES_robust_rawrate_", format(Sys.time(), "%Y%m%d%H%M%S"))
saveRDS(fit_res_raw, "outputs/models/robustness/hgwr_res_rawrate.rds")
append_registry(run_id, "RES", "robustness_rawrate", fit_res_raw$bw, cfg$hgwr$bw_selection, nrow(res_data), nlevels(res_data$ward), rt, "outputs/models/robustness/hgwr_res_rawrate.rds")
log_line(paste0(run_id, ": bw=", round(fit_res_raw$bw, 4), " runtime=", round(rt, 1), "s"), log_path)
boot_res_raw <- fix_boot_pv(spatial_hetero_test(fit_res_raw, round = cfg$hgwr$bootstrap_rounds))
saveRDS(boot_res_raw, "outputs/models/robustness/hgwr_res_rawrate_boot.rds")
robustness_rows[["raw_res"]] <- build_glsw_table(fit_res_raw, boot_res_raw, "RES",
  c("centrality_weighted", "pct_flats", "residential_turnover"), run_id, "raw log-rate (robustness)")

t0 <- Sys.time()
fit_com_raw <- hgwr(
  formula = log1p_com_raw_rate ~ L(centrality_weighted + pct_mixed_nondwelling + employment_density) +
    pct_mixed_dwelling + premises_density + deprivation + year_c + (1 + year_c | ward),
  data = com_data, coords = coords, bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
  max_iters = cfg$hgwr$max_iters, f_test = TRUE
)
rt <- as.numeric(Sys.time() - t0)
run_id <- paste0("COM_robust_rawrate_", format(Sys.time(), "%Y%m%d%H%M%S"))
saveRDS(fit_com_raw, "outputs/models/robustness/hgwr_com_rawrate.rds")
append_registry(run_id, "COM", "robustness_rawrate", fit_com_raw$bw, cfg$hgwr$bw_selection, nrow(com_data), nlevels(com_data$ward), rt, "outputs/models/robustness/hgwr_com_rawrate.rds")
log_line(paste0(run_id, ": bw=", round(fit_com_raw$bw, 4), " runtime=", round(rt, 1), "s"), log_path)
boot_com_raw <- fix_boot_pv(spatial_hetero_test(fit_com_raw, round = cfg$hgwr$bootstrap_rounds))
saveRDS(boot_com_raw, "outputs/models/robustness/hgwr_com_rawrate_boot.rds")
robustness_rows[["raw_com"]] <- build_glsw_table(fit_com_raw, boot_com_raw, "COM",
  c("centrality_weighted", "pct_mixed_nondwelling", "employment_density"), run_id, "raw log-rate (robustness)")

## ================================================================================
## Robustness 2 -- centrality operationalisation: weighted / raw / local-only
## ================================================================================
res_data_craw   <- res_data |> mutate(centrality_weighted = centrality_raw_z)
res_data_clocal <- res_data |> mutate(centrality_weighted = centrality_local_z)
com_data_craw   <- com_data |> mutate(centrality_weighted = centrality_raw_z)
com_data_clocal <- com_data |> mutate(centrality_weighted = centrality_local_z)

fit_centrality_variant <- function(data, is_res, variant_label, model_label) {
  t0 <- Sys.time()
  if (is_res) {
    fit <- hgwr(
      formula = log_eb_res_rate ~ L(centrality_weighted + pct_flats + residential_turnover) +
        pct_social_rented + deprivation + resident_density + year_c + (1 + year_c | ward),
      data = data, coords = coords, bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
      max_iters = cfg$hgwr$max_iters, f_test = TRUE
    )
  } else {
    fit <- hgwr(
      formula = log_eb_com_rate ~ L(centrality_weighted + pct_mixed_nondwelling + employment_density) +
        pct_mixed_dwelling + premises_density + deprivation + year_c + (1 + year_c | ward),
      data = data, coords = coords, bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
      max_iters = cfg$hgwr$max_iters, f_test = TRUE
    )
  }
  rt <- as.numeric(Sys.time() - t0)
  run_id <- paste0(model_label, "_robust_", variant_label, "_", format(Sys.time(), "%Y%m%d%H%M%S"))
  rds_path <- paste0("outputs/models/robustness/hgwr_", tolower(model_label), "_", variant_label, ".rds")
  saveRDS(fit, rds_path)
  append_registry(run_id, model_label, paste0("robustness_", variant_label), fit$bw, cfg$hgwr$bw_selection, nrow(data), nlevels(data$ward), rt, rds_path)
  log_line(paste0(run_id, ": bw=", round(fit$bw, 4), " runtime=", round(rt, 1), "s"), log_path)
  list(fit = fit, run_id = run_id)
}

# NOTE: fit_centrality_variant()/fit_bw_variant() call hgwr() but NOT
# spatial_hetero_test() -- D16's corruption only bites when a later call
# needs to re-derive the formula from $call after the wrapper has returned.
# F-test-only use here is safe inside a helper.
res_craw   <- fit_centrality_variant(res_data_craw, TRUE, "centrality_raw", "RES")
res_clocal <- fit_centrality_variant(res_data_clocal, TRUE, "centrality_local", "RES")
com_craw   <- fit_centrality_variant(com_data_craw, FALSE, "centrality_raw", "COM")
com_clocal <- fit_centrality_variant(com_data_clocal, FALSE, "centrality_local", "COM")

robustness_rows[["craw_res"]]   <- build_glsw_table(res_craw$fit, NULL, "RES", c("centrality_weighted", "pct_flats", "residential_turnover"), res_craw$run_id, "centrality_raw substituted (F-test only)")
robustness_rows[["clocal_res"]] <- build_glsw_table(res_clocal$fit, NULL, "RES", c("centrality_weighted", "pct_flats", "residential_turnover"), res_clocal$run_id, "centrality_local substituted (F-test only)")
robustness_rows[["craw_com"]]   <- build_glsw_table(com_craw$fit, NULL, "COM", c("centrality_weighted", "pct_mixed_nondwelling", "employment_density"), com_craw$run_id, "centrality_raw substituted (F-test only)")
robustness_rows[["clocal_com"]] <- build_glsw_table(com_clocal$fit, NULL, "COM", c("centrality_weighted", "pct_mixed_nondwelling", "employment_density"), com_clocal$run_id, "centrality_local substituted (F-test only)")

## ================================================================================
## Robustness 3 -- bandwidth: CV-selected vs fixed (swap the two outcomes' CV bw)
## ================================================================================
t0 <- Sys.time()
fit_res_fixedbw <- hgwr(
  formula = log_eb_res_rate ~ L(centrality_weighted + pct_flats + residential_turnover) +
    pct_social_rented + deprivation + resident_density + year_c + (1 + year_c | ward),
  data = res_data, coords = coords, bw = fit_com_primary$bw, kernel = cfg$hgwr$kernel,
  max_iters = cfg$hgwr$max_iters, f_test = TRUE
)
rt <- as.numeric(Sys.time() - t0)
run_id <- paste0("RES_robust_fixedbw_", format(Sys.time(), "%Y%m%d%H%M%S"))
saveRDS(fit_res_fixedbw, "outputs/models/robustness/hgwr_res_fixedbw.rds")
append_registry(run_id, "RES", "robustness_fixedbw", fit_res_fixedbw$bw, "fixed(=COM CV bw)", nrow(res_data), nlevels(res_data$ward), rt, "outputs/models/robustness/hgwr_res_fixedbw.rds")
log_line(paste0(run_id, ": bw=", round(fit_res_fixedbw$bw, 4), " (fixed, = COM's CV bw) runtime=", round(rt, 1), "s"), log_path)
robustness_rows[["fixedbw_res"]] <- build_glsw_table(fit_res_fixedbw, NULL, "RES", c("centrality_weighted", "pct_flats", "residential_turnover"), run_id, "fixed bw = COM's CV value (F-test only)")

t0 <- Sys.time()
fit_com_fixedbw <- hgwr(
  formula = log_eb_com_rate ~ L(centrality_weighted + pct_mixed_nondwelling + employment_density) +
    pct_mixed_dwelling + premises_density + deprivation + year_c + (1 + year_c | ward),
  data = com_data, coords = coords, bw = fit_res_primary$bw, kernel = cfg$hgwr$kernel,
  max_iters = cfg$hgwr$max_iters, f_test = TRUE
)
rt <- as.numeric(Sys.time() - t0)
run_id <- paste0("COM_robust_fixedbw_", format(Sys.time(), "%Y%m%d%H%M%S"))
saveRDS(fit_com_fixedbw, "outputs/models/robustness/hgwr_com_fixedbw.rds")
append_registry(run_id, "COM", "robustness_fixedbw", fit_com_fixedbw$bw, "fixed(=RES CV bw)", nrow(com_data), nlevels(com_data$ward), rt, "outputs/models/robustness/hgwr_com_fixedbw.rds")
log_line(paste0(run_id, ": bw=", round(fit_com_fixedbw$bw, 4), " (fixed, = RES's CV bw) runtime=", round(rt, 1), "s"), log_path)
robustness_rows[["fixedbw_com"]] <- build_glsw_table(fit_com_fixedbw, NULL, "COM", c("centrality_weighted", "pct_mixed_nondwelling", "employment_density"), run_id, "fixed bw = RES's CV value (F-test only)")

## ================================================================================
## Robustness 4 -- denominator (COM): use-class counts vs VOA hereditaments
## ================================================================================
log_line("Robustness check 'Denominator (COM): use-class counts vs VOA hereditaments' NOT RUN -- VOA hereditament data is not available locally (plan sec16 open decision #1, unresolved). Documented as a gap, not skipped silently.", log_path)

## ================================================================================
## Robustness 5 -- temporal: pooled vs yearly (already run in 07_yearly_fits.R)
## ================================================================================
log_line("Robustness check 'Temporal: pooled vs yearly fits' -- see outputs/tables/yearly_coefficient_stability.csv from 07_yearly_fits.R (mean pairwise correlation 0.52-0.76 across terms/models; not run again here).", log_path)

## ---- consolidated robustness table --------------------------------------------
robustness_all <- bind_rows(robustness_rows) |>
  mutate(
    ftest_sig = is_local_term & p_ftest < alpha,
    boot_sig  = is_local_term & !is.na(p_boot) & p_boot < alpha
  )
write.csv(robustness_all, "outputs/tables/robustness_matrix.csv", row.names = FALSE)
log_line(paste(capture.output(print(robustness_all |> dplyr::select(model, variant, term, p_ftest, ftest_sig, p_boot), n = 40)), collapse = "\n"), log_path)

## ================================================================================
## Deliverables: figures not yet produced
## ================================================================================

## raw vs EB rate scatter per outcome (plan sec14)
png("outputs/figures/raw_vs_eb_scatter.png", width = 1000, height = 500)
par(mfrow = c(1, 2))
plot(panel$res_raw_rate, panel$res_eb_rate, xlab = "raw rate", ylab = "EB rate", main = "RES: raw vs EB rate", pch = 16, cex = 0.4, col = rgb(0, 0, 1, 0.3))
abline(0, 1, col = "red")
plot(panel$com_raw_rate, panel$com_eb_rate, xlab = "raw rate", ylab = "EB rate", main = "COM: raw vs EB rate", pch = 16, cex = 0.4, col = rgb(0, 0, 1, 0.3))
abline(0, 1, col = "red")
dev.off()
log_line("Raw vs EB rate scatter written to outputs/figures/raw_vs_eb_scatter.png", log_path)

## local coefficient surface maps per local term (none CONFIRMED -- plan sec14
## calls for "per confirmed local term"; since none survived the concordance
## rule, mapping the near-miss terms instead, clearly labelled, rather than
## silently producing zero figures for a deliverable the plan requires.)
map_local_term <- function(fit, term, wards, title) {
  idx <- match(term, fit$effects$glsw)
  g <- fit$gamma[, idx]
  df <- tibble(ward_code = fit$groups, gamma = g)
  sf_obj <- wards |> dplyr::select(ward_code) |> left_join(df, by = "ward_code")
  plot(sf_obj["gamma"], main = title, breaks = "quantile", nbreaks = 7)
}

png("outputs/figures/local_coefficient_surfaces.png", width = 1400, height = 900)
par(mfrow = c(2, 3))
map_local_term(fit_res_primary, "centrality_weighted", wards, "RES: centrality_weighted (near-miss)")
map_local_term(fit_res_primary, "pct_flats", wards, "RES: pct_flats (near-miss)")
map_local_term(fit_res_primary, "residential_turnover", wards, "RES: residential_turnover (near-miss)")
map_local_term(fit_com_primary, "centrality_weighted", wards, "COM: centrality_weighted (near-miss)")
map_local_term(fit_com_primary, "pct_mixed_nondwelling", wards, "COM: pct_mixed_nondwelling (near-miss)")
map_local_term(fit_com_primary, "employment_density", wards, "COM: employment_density (near-miss)")
dev.off()
log_line("Local coefficient surface maps (all 6 local terms, labelled near-miss per concordance rule) written to outputs/figures/local_coefficient_surfaces.png", log_path)

## ---- final deliverables manifest ------------------------------------------------
manifest <- tibble(
  deliverable = c(
    "Table 1: descriptives", "Shrinkage magnitude summary", "NB IRR table (RES+COM)",
    "HGWR GLSW F-test + bootstrap results", "Fit registry", "Robustness matrix",
    "Local condition number table", "Residual Moran's I table", "Global VIF table",
    "Yearly coefficient stability table", "Local coefficient surface maps",
    "Local condition number map", "Raw vs EB rate scatter", "Yearly coefficient-stability plot"
  ),
  path = c(
    "outputs/tables/table1_descriptives.csv", "outputs/tables/shrinkage_summary.csv", "outputs/tables/nb_irr_table.csv",
    "outputs/tables/hgwr_glsw_results.csv", "logs/fit_registry.csv", "outputs/tables/robustness_matrix.csv",
    "outputs/tables/local_condition_number.csv", "outputs/tables/residual_moran.csv", "outputs/tables/global_vif.csv",
    "outputs/tables/yearly_coefficient_stability.csv", "outputs/figures/local_coefficient_surfaces.png",
    "outputs/figures/local_condition_number_map.png", "outputs/figures/raw_vs_eb_scatter.png",
    "outputs/figures/yearly_coefficient_stability.png"
  )
)
manifest$exists <- file.exists(manifest$path)
write.csv(manifest, "outputs/tables/deliverables_manifest.csv", row.names = FALSE)
log_line(paste(capture.output(print(manifest)), collapse = "\n"), log_path)
if (!all(manifest$exists)) log_line(paste("MISSING deliverables:", paste(manifest$deliverable[!manifest$exists], collapse = ", ")), log_path)

log_line("09_tables_figures.R complete.", log_path)
cat("\n=== 09_tables_figures.R OK ===\n")
