# Step 07 -- yearly fits: ROBUSTNESS, not primary (plan sec9).
# Cross-sectional HGWR per year, same local terms, no random SLOPE. hgwrr's
# formula grammar still requires an SLR term to identify the group variable
# even with 1 obs/group -- a bare `(1 | ward)` placeholder intercept is the
# correct degenerate form (confirmed empirically against hgwrr's own example
# data before touching real data; see DECISIONS.md D18).
#
# Purpose is coefficient-surface STABILITY, not a claim about time-varying
# covariate effects -- the pooled (1 + year_c | ward) fit cannot test that
# either (plan sec9 explicit limitation), and this script doesn't either.

suppressMessages({
  library(sf)
  library(dplyr)
  library(hgwrr)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")
set.seed(cfg$seed)
log_path <- "logs/07_yearly_fits.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("outputs/models/yearly", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)

panel <- readRDS("data/processed/panel.rds") |> arrange(ward_code, year) |> mutate(ward = factor(ward_code))
wards <- readRDS("data/interim/wards.rds")
coords <- wards |>
  st_centroid() |> st_coordinates() |> as.data.frame() |>
  mutate(ward_code = wards$ward_code) |>
  slice(match(levels(panel$ward), ward_code)) |>
  dplyr::select(X, Y) |> as.matrix()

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

res_terms_z <- c("centrality_weighted", "pct_flats", "residential_turnover",
                  "pct_social_rented", "deprivation", "resident_density")
com_terms_z <- c("centrality_weighted", "pct_mixed_nondwelling", "employment_density",
                   "pct_mixed_dwelling", "premises_density", "deprivation")

full_res_data <- build_hgwr_data(panel, res_terms_z)
full_com_data <- build_hgwr_data(panel, com_terms_z)

fit_one_year <- function(data_all, yr, model_label) {
  d <- data_all |> filter(year == yr) |> mutate(ward = droplevels(ward))
  stopifnot(nrow(d) == nlevels(d$ward))  # exactly one row per group -- cross-sectional
  coords_yr <- coords[match(levels(d$ward), levels(panel$ward)), , drop = FALSE]
  stopifnot(nrow(coords_yr) == nlevels(d$ward))

  run_id <- paste0(model_label, "_yearly", yr, "_", format(Sys.time(), "%Y%m%d%H%M%S"))
  rds_path <- paste0("outputs/models/yearly/hgwr_", tolower(model_label), "_", yr, ".rds")

  t0 <- Sys.time()
  if (model_label == "RES") {
    fit <- hgwr(
      formula = log_eb_res_rate ~ L(centrality_weighted + pct_flats + residential_turnover) +
        pct_social_rented + deprivation + resident_density + (1 | ward),
      data = d, coords = coords_yr, bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
      max_iters = cfg$hgwr$max_iters, f_test = TRUE
    )
  } else {
    fit <- hgwr(
      formula = log_eb_com_rate ~ L(centrality_weighted + pct_mixed_nondwelling + employment_density) +
        pct_mixed_dwelling + premises_density + deprivation + (1 | ward),
      data = d, coords = coords_yr, bw = cfg$hgwr$bw_selection, kernel = cfg$hgwr$kernel,
      max_iters = cfg$hgwr$max_iters, f_test = TRUE
    )
  }
  runtime <- as.numeric(Sys.time() - t0)
  saveRDS(fit, rds_path)
  append_registry(run_id, model_label, "yearly", fit$bw, cfg$hgwr$bw_selection, nrow(d), nlevels(d$ward), runtime, rds_path)
  log_line(paste0(run_id, ": bw=", round(fit$bw, 4), " | runtime=", round(runtime, 1), "s"), log_path)
  fit
}

years <- cfg$years$include
res_yearly <- setNames(lapply(years, fit_one_year, data_all = full_res_data, model_label = "RES"), paste0("y", years))
com_yearly <- setNames(lapply(years, fit_one_year, data_all = full_com_data, model_label = "COM"), paste0("y", years))

## ---- coefficient-surface stability (plan sec9's actual purpose) --------------
gamma_stability <- function(fits_by_year, ward_levels) {
  terms <- fits_by_year[[1]]$effects$glsw
  out <- list()
  for (term in terms) {
    mat <- sapply(fits_by_year, function(f) {
      idx <- match(term, f$effects$glsw)
      g <- f$gamma[, idx]
      names(g) <- as.character(f$groups)
      g[ward_levels]  # realign to a common ward order across years
    })
    out[[term]] <- mat
  }
  out
}

stability_summary <- function(gamma_list, model_label) {
  purrr::map_dfr(names(gamma_list), function(term) {
    mat <- gamma_list[[term]]
    cor_mat <- cor(mat, use = "pairwise.complete.obs")
    tibble(
      model = model_label, term = term,
      mean_pairwise_cor = mean(cor_mat[upper.tri(cor_mat)]),
      mean_sd_across_years = mean(apply(mat, 1, sd, na.rm = TRUE)),
      mean_level = mean(mat, na.rm = TRUE)
    )
  })
}

res_gamma <- gamma_stability(res_yearly, levels(panel$ward))
com_gamma <- gamma_stability(com_yearly, levels(panel$ward))

stab_res <- stability_summary(res_gamma, "RES")
stab_com <- stability_summary(com_gamma, "COM")
stab_all <- bind_rows(stab_res, stab_com)
write.csv(stab_all, "outputs/tables/yearly_coefficient_stability.csv", row.names = FALSE)
log_line(paste(capture.output(print(stab_all)), collapse = "\n"), log_path)

## ---- yearly coefficient-stability plot (deliverable, plan sec14) -------------
png("outputs/figures/yearly_coefficient_stability.png", width = 1200, height = 800)
par(mfrow = c(2, 3))
for (term in names(res_gamma)) {
  matplot(res_gamma[[term]], type = "l", main = paste("RES:", term), xlab = "ward (ordered)", ylab = "local gamma")
}
for (term in names(com_gamma)) {
  matplot(com_gamma[[term]], type = "l", main = paste("COM:", term), xlab = "ward (ordered)", ylab = "local gamma")
}
dev.off()
log_line("Yearly coefficient-stability plot written to outputs/figures/yearly_coefficient_stability.png", log_path)

## ---- interpretation guardrail (plan sec9's explicit limitation) --------------
log_line("REMINDER for methods section: the pooled (1 + year_c | ward) fit's random slope captures ward-specific TREND IN THE OUTCOME only -- it does not and cannot test whether covariate effects changed over time, since no covariate is time-varying (plan sec9). This yearly-fits comparison is the only evidence this study has on temporal coefficient stability.", log_path)

log_line("07_yearly_fits.R complete.", log_path)
cat("\n=== 07_yearly_fits.R OK ===\n")
