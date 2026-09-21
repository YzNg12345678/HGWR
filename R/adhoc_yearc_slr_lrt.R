# Ad hoc -- LRT test of SLR vs SLF specification for year_c (the sole
# sample-level/within-ward-varying term in this panel). Follow-up to the
# already-completed 06_hgwr_fits.R pooled fits: those specify year_c as SLR
# via `(1 + year_c | ward)`; this script fits the SLF-only reduced
# counterpart (`(1 | ward)`, year_c enters only as a fixed/global slope) and
# compares via a boundary-corrected likelihood ratio test, per the thesis's
# own recommended forward-selection-by-LRT procedure for random effects
# (Hu 2025 thesis sec5.3.3) and the technical guide's minimum-two-obs-per-
# group constraint (met: 4 study years per ward).
#
# Every fit logged to logs/fit_registry.csv with a run_id, same as the
# pipeline scripts (plan sec11).

suppressMessages({
  library(sf)
  library(dplyr)
  library(hgwrr)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")

set.seed(cfg$seed)
log_path <- "logs/adhoc_yearc_slr_lrt.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("outputs/models/robustness", showWarnings = FALSE, recursive = TRUE)

panel <- readRDS("data/processed/panel.rds") |> arrange(ward_code, year) |> mutate(ward = factor(ward_code))
wards <- readRDS("data/interim/wards.rds")

coords <- wards |>
  st_centroid() |>
  st_coordinates() |>
  as.data.frame() |>
  mutate(ward_code = wards$ward_code) |>
  slice(match(levels(panel$ward), ward_code)) |>
  dplyr::select(X, Y) |>
  as.matrix()

stopifnot(
  nrow(coords) == nlevels(panel$ward),
  identical(wards$ward_code[match(levels(panel$ward), wards$ward_code)], levels(panel$ward))
)

registry_path <- cfg$runtime$fit_registry
append_registry <- function(run_id, model, fit_type, bw_value, bw_selection, n_obs, n_groups, runtime_sec, rds_path) {
  row <- paste(c(run_id, format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), model, fit_type, bw_value,
                 bw_selection, cfg$hgwr$kernel, cfg$hgwr$max_iters, n_obs, n_groups,
                 cfg$seed, round(runtime_sec, 1), rds_path), collapse = ",")
  cat(row, "\n", file = registry_path, append = TRUE)
}

build_hgwr_data <- function(panel, z_terms) {
  for (v in z_terms) panel[[v]] <- panel[[paste0(v, "_z")]]
  panel
}

# Boundary-corrected LRT p-value for adding one random slope (+ its
# covariance with the existing random intercept) -- 2 new variance-
# covariance parameters, but the null sits on the boundary of the
# parameter space (variance >= 0), so the naive chi-sq(2) reference is
# conservative. Standard fix (Self & Liang 1987; Stram & Lee 1994): use an
# equal mixture of chi-sq(1) and chi-sq(2).
lrt_boundary_p <- function(lr_stat) {
  0.5 * pchisq(lr_stat, df = 1, lower.tail = FALSE) +
    0.5 * pchisq(lr_stat, df = 2, lower.tail = FALSE)
}

run_lrt <- function(model_label, formula_full, formula_reduced, data, full_fit_path, reduced_rds_path) {
  fit_full <- readRDS(full_fit_path)

  run_id <- paste0(model_label, "_robust_yearc_slf_", format(Sys.time(), "%Y%m%d%H%M%S"))
  t0 <- Sys.time()
  fit_reduced <- hgwr(
    formula = formula_reduced,
    data = data, coords = coords,
    bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
    max_iters = cfg$hgwr$max_iters, f_test = FALSE
  )
  runtime <- as.numeric(Sys.time() - t0)
  saveRDS(fit_reduced, reduced_rds_path)
  append_registry(run_id, model_label, "robustness_yearc_slf", fit_reduced$bw, cfg$hgwr$bw_selection,
                   nrow(data), nlevels(data$ward), runtime, reduced_rds_path)

  lr_stat <- 2 * (fit_full$logLik - fit_reduced$logLik)
  p_boundary <- lrt_boundary_p(lr_stat)

  log_line(paste0(run_id, ": bw=", round(fit_reduced$bw, 4), " | runtime=", round(runtime, 1), "s"), log_path)
  log_line(paste0(model_label, " logLik full (SLR, (1+year_c|ward)): ", round(fit_full$logLik, 3)), log_path)
  log_line(paste0(model_label, " logLik reduced (SLF, (1|ward)): ", round(fit_reduced$logLik, 3)), log_path)
  log_line(paste0(model_label, " LR statistic: ", round(lr_stat, 3),
                   " | boundary-corrected p (0.5*chisq1 + 0.5*chisq2): ", signif(p_boundary, 4)), log_path)

  tibble(
    model = model_label, run_id = run_id,
    logLik_full_SLR = fit_full$logLik, logLik_reduced_SLF = fit_reduced$logLik,
    lr_stat = lr_stat, p_boundary_corrected = p_boundary,
    slr_var_year_c = fit_full$D[2, 2], slr_sd_year_c = sqrt(fit_full$D[2, 2]),
    fixed_coef_year_c = fit_full$beta["year_c", 1],
    verdict = if (p_boundary < 0.05) "SLR confirmed (random slope significant)" else "SLF sufficient (random slope not significant)"
  )
}

## ---- RESIDENTIAL --------------------------------------------------------------
res_terms_z <- c("centrality_weighted", "pct_flats", "residential_turnover",
                  "pct_social_rented", "deprivation", "resident_density")
res_data <- build_hgwr_data(panel, res_terms_z)

res_result <- run_lrt(
  "RES",
  formula_full    = log_eb_res_rate ~ L(centrality_weighted + pct_flats + residential_turnover) +
    pct_social_rented + deprivation + resident_density + year_c + (1 + year_c | ward),
  formula_reduced = log_eb_res_rate ~ L(centrality_weighted + pct_flats + residential_turnover) +
    pct_social_rented + deprivation + resident_density + year_c + (1 | ward),
  data = res_data,
  full_fit_path = "outputs/models/hgwr_res_pooled.rds",
  reduced_rds_path = "outputs/models/robustness/hgwr_res_yearc_slf.rds"
)

## ---- COMMERCIAL ---------------------------------------------------------------
com_terms_z <- c("centrality_weighted", "pct_mixed_nondwelling", "employment_density",
                   "pct_mixed_dwelling", "premises_density", "deprivation")
com_data <- build_hgwr_data(panel, com_terms_z)

com_result <- run_lrt(
  "COM",
  formula_full    = log_eb_com_rate ~ L(centrality_weighted + pct_mixed_nondwelling + employment_density) +
    pct_mixed_dwelling + premises_density + deprivation + year_c + (1 + year_c | ward),
  formula_reduced = log_eb_com_rate ~ L(centrality_weighted + pct_mixed_nondwelling + employment_density) +
    pct_mixed_dwelling + premises_density + deprivation + year_c + (1 | ward),
  data = com_data,
  full_fit_path = "outputs/models/hgwr_com_pooled.rds",
  reduced_rds_path = "outputs/models/robustness/hgwr_com_yearc_slf.rds"
)

results <- bind_rows(res_result, com_result)
write.csv(results, "outputs/tables/yearc_slr_lrt_test.csv", row.names = FALSE)
log_line(paste(capture.output(print(results)), collapse = "\n"), log_path)
log_line("adhoc_yearc_slr_lrt.R complete.", log_path)
cat("\n=== adhoc_yearc_slr_lrt.R OK ===\n")
