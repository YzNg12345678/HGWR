# Step 06 -- HGWR fits: stationarity test layered on top of the NB results
# (plan sec8). Pooled fits, both outcomes. GLSW F-test + bootstrap via hgwrr's
# own native tools (DECISIONS.md D15), concordance rule applied per plan sec8.
# Every fit logged to logs/fit_registry.csv with a run_id (plan sec11,
# mandatory -- never report a bandwidth without one).

suppressMessages({
  library(sf)
  library(dplyr)
  library(hgwrr)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")

# hgwrr's spatial_hetero_test() computes pv without na.rm; if any bootstrap
# round returns NA internally, EVERY term's pv comes back NA with no warning
# (observed on the COM model: 4/199 rounds). Recompute defensively.
# See DECISIONS.md D17.
fix_boot_pv <- function(boot) {
  boot$pv <- sapply(seq_along(boot$t0), function(j) mean(boot$t[, j] >= boot$t0[j], na.rm = TRUE))
  boot
}
set.seed(cfg$seed)
log_path <- "logs/06_hgwr_fits.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("outputs/models", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)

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
if (!file.exists(registry_path)) {
  writeLines(paste(c("run_id", "timestamp", "model", "fit_type", "bandwidth_value",
                      "bandwidth_selection", "kernel", "max_iters", "n_obs", "n_groups",
                      "seed", "runtime_sec", "rds_path"), collapse = ","), registry_path)
}

append_registry <- function(run_id, model, fit_type, bw_value, bw_selection, n_obs, n_groups, runtime_sec, rds_path) {
  row <- paste(c(run_id, format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), model, fit_type, bw_value,
                 bw_selection, cfg$hgwr$kernel, cfg$hgwr$max_iters, n_obs, n_groups,
                 cfg$seed, round(runtime_sec, 1), rds_path), collapse = ",")
  cat(row, "\n", file = registry_path, append = TRUE)
}

# Substitute z-standardised covariates under their base names (technical
# guide sec8: HGWR needs standardised covariates; NB used natural units).
build_hgwr_data <- function(panel, z_terms) {
  for (v in z_terms) panel[[v]] <- panel[[paste0(v, "_z")]]
  panel
}

# NOTE: hgwr() calls are made at TOP LEVEL, not inside a wrapper function.
# hgwrr stores the unevaluated call for later use (spatial_hetero_test
# re-derives the formula from it); calling hgwr() from inside a function
# whose own arguments are named `formula`/`data` corrupts that stored call
# once the function returns (confirmed empirically: identical code fails
# inside a wrapper, succeeds at top level -- see DECISIONS.md D16).

## ---- RESIDENTIAL --------------------------------------------------------------
res_terms_z <- c("centrality_weighted", "pct_flats", "residential_turnover",
                  "pct_social_rented", "deprivation", "resident_density")
res_data <- build_hgwr_data(panel, res_terms_z)
res_run_id <- paste0("RES_pooled_", format(Sys.time(), "%Y%m%d%H%M%S"))

t0 <- Sys.time()
fit_res <- hgwr(
  formula = log_eb_res_rate ~ L(centrality_weighted + pct_flats + residential_turnover) +
    pct_social_rented + deprivation + resident_density + year_c + (1 + year_c | ward),
  data = res_data, coords = coords,
  bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
  max_iters = cfg$hgwr$max_iters, f_test = TRUE
)
res_runtime <- as.numeric(Sys.time() - t0)
saveRDS(fit_res, "outputs/models/hgwr_res_pooled.rds")
append_registry(res_run_id, "RES", "pooled", fit_res$bw, cfg$hgwr$bw_selection,
                 nrow(res_data), nlevels(res_data$ward), res_runtime, "outputs/models/hgwr_res_pooled.rds")
log_line(paste0(res_run_id, ": bw=", round(fit_res$bw, 4), " | runtime=", round(res_runtime, 1), "s"), log_path)

t0 <- Sys.time()
boot_res <- spatial_hetero_test(fit_res, round = cfg$hgwr$bootstrap_rounds)
log_line(paste("RES bootstrap (", cfg$hgwr$bootstrap_rounds, "rounds):", round(as.numeric(Sys.time() - t0), 1), "sec"), log_path)
n_na_res <- sum(is.na(boot_res$t))
if (n_na_res > 0) log_line(paste("RES bootstrap: NA in", n_na_res, "cells of $t -- recomputing pv with na.rm=TRUE"), log_path)
boot_res <- fix_boot_pv(boot_res)
saveRDS(boot_res, "outputs/models/hgwr_res_pooled_boot.rds")

## ---- COMMERCIAL ---------------------------------------------------------------
com_terms_z <- c("centrality_weighted", "pct_mixed_nondwelling", "employment_density",
                   "pct_mixed_dwelling", "premises_density", "deprivation")
com_data <- build_hgwr_data(panel, com_terms_z)
com_run_id <- paste0("COM_pooled_", format(Sys.time(), "%Y%m%d%H%M%S"))

t0 <- Sys.time()
fit_com <- hgwr(
  formula = log_eb_com_rate ~ L(centrality_weighted + pct_mixed_nondwelling + employment_density) +
    pct_mixed_dwelling + premises_density + deprivation + year_c + (1 + year_c | ward),
  data = com_data, coords = coords,
  bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
  max_iters = cfg$hgwr$max_iters, f_test = TRUE
)
com_runtime <- as.numeric(Sys.time() - t0)
saveRDS(fit_com, "outputs/models/hgwr_com_pooled.rds")
append_registry(com_run_id, "COM", "pooled", fit_com$bw, cfg$hgwr$bw_selection,
                 nrow(com_data), nlevels(com_data$ward), com_runtime, "outputs/models/hgwr_com_pooled.rds")
log_line(paste0(com_run_id, ": bw=", round(fit_com$bw, 4), " | runtime=", round(com_runtime, 1), "s"), log_path)

t0 <- Sys.time()
boot_com <- spatial_hetero_test(fit_com, round = cfg$hgwr$bootstrap_rounds)
log_line(paste("COM bootstrap (", cfg$hgwr$bootstrap_rounds, "rounds):", round(as.numeric(Sys.time() - t0), 1), "sec"), log_path)
n_na_com <- sum(is.na(boot_com$t))
if (n_na_com > 0) log_line(paste("COM bootstrap: NA in", n_na_com, "cells of $t -- recomputing pv with na.rm=TRUE"), log_path)
boot_com <- fix_boot_pv(boot_com)
saveRDS(boot_com, "outputs/models/hgwr_com_pooled_boot.rds")

## ---- GLSW F-test + bootstrap concordance (plan sec8) --------------------------
build_glsw_table <- function(fit, boot, model_label, local_terms, run_id) {
  terms <- fit$effects$glsw
  # fit$f_test is a list of ONE VECTOR PER TERM, each c(F, df1, df2, p) --
  # NOT one vector per statistic across terms. Transpose. Confirmed
  # empirically against hgwrr's own mulsam.test example before trusting
  # this on real data -- see DECISIONS.md D17.
  f_mat <- do.call(rbind, fit$f_test)
  colnames(f_mat) <- c("F", "df1", "df2", "p")
  p_f <- f_mat[, "p"]
  # boot$pv is UNNAMED (unlike boot$t0, which is); match positionally via
  # boot$vars rather than name-indexing, which silently returns all-NA on
  # an unnamed vector -- also see DECISIONS.md D17.
  tibble(
    model = model_label, run_id = run_id, term = terms,
    F = f_mat[, "F"], df1 = f_mat[, "df1"], df2 = f_mat[, "df2"], p_ftest = p_f,
    p_ftest_bonferroni = p.adjust(p_f, method = "bonferroni"),
    p_ftest_holm = p.adjust(p_f, method = "holm"),
    t0_boot = boot$t0[terms], p_boot = boot$pv[match(terms, boot$vars)],
    is_local_term = terms %in% local_terms
  )
}

alpha <- cfg$hgwr$alpha_bonferroni
glsw_res <- build_glsw_table(fit_res, boot_res, "RES", c("centrality_weighted", "pct_flats", "residential_turnover"), res_run_id)
glsw_com <- build_glsw_table(fit_com, boot_com, "COM", c("centrality_weighted", "pct_mixed_nondwelling", "employment_density"), com_run_id)

glsw_all <- bind_rows(glsw_res, glsw_com) |>
  mutate(
    ftest_sig = is_local_term & p_ftest < alpha,
    boot_sig  = is_local_term & p_boot < alpha,
    verdict = case_when(
      !is_local_term ~ "not tested (nuisance term)",
      ftest_sig & boot_sig ~ "CONFIRMED (F-test + bootstrap agree)",
      ftest_sig & !boot_sig ~ "FLAGGED NEAR-MISS (F-test only)",
      !ftest_sig & boot_sig ~ "FLAGGED NEAR-MISS (bootstrap only)",
      TRUE ~ "null (neither test significant)"
    )
  )

write.csv(glsw_all, "outputs/tables/hgwr_glsw_results.csv", row.names = FALSE)
log_line(paste("Bonferroni alpha (m=3):", alpha), log_path)
log_line(paste(capture.output(print(glsw_all |> dplyr::select(model, term, p_ftest, p_boot, verdict), n = 20)), collapse = "\n"), log_path)

log_line("06_hgwr_fits.R complete. Stage-1 GLSW F-test + bootstrap screen only (plan sec12's fast path) -- no Stage-2 local-coefficient refit run here.", log_path)
cat("\n=== 06_hgwr_fits.R OK ===\n")
