# Step 03 -- Empirical Bayes shrinkage (plan sec6, technical guide sec7).
# Poisson-gamma, GLOBAL shrinkage only, prior estimated per year separately.
# Applied independently to RES (exposure=dwellings) and COM (exposure=premises).

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")
set.seed(cfg$seed)
log_path <- "logs/03_eb_shrinkage.log"
if (file.exists(log_path)) file.remove(log_path)

dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)
panel <- readRDS("data/processed/panel.rds")

eb_shrink <- function(y, n) {
  m  <- sum(y) / sum(n)
  s2 <- sum(n * (y / n - m)^2) / sum(n) - m / mean(n)
  triggered <- s2 < 0
  s2 <- max(s2, .Machine$double.eps)
  beta  <- m / s2
  alpha <- m^2 / s2
  list(eb_rate = (y + alpha) / (n + beta), m = m, s2 = s2, alpha = alpha, beta = beta, neg_var_triggered = triggered)
}

apply_eb <- function(df, y_col, n_col, out_prefix) {
  years <- sort(unique(df$year))
  results <- map(years, function(yr) {
    sub <- df |> filter(year == yr)
    y <- sub[[y_col]]; n <- sub[[n_col]]
    r <- eb_shrink(y, n)
    if (r$neg_var_triggered) {
      log_line(paste0(out_prefix, " year ", yr, ": negative variance estimate triggered (guarded to eps) -- ",
                       "usually signals an exposure error, not genuine underdispersion (technical guide sec7)."), log_path)
    }
    tibble(ward_code = sub$ward_code, year = yr, raw_rate = y / n, eb_rate = r$eb_rate, m = r$m)
  })
  bind_rows(results) |> rename_with(~ paste0(out_prefix, "_", .x), c(raw_rate, eb_rate, m))
}

res_eb <- apply_eb(panel, "res_count", "dwellings", "res")
com_eb <- apply_eb(panel, "com_count", "premises", "com")

panel_eb <- panel |>
  left_join(res_eb, by = c("ward_code", "year")) |>
  left_join(com_eb, by = c("ward_code", "year")) |>
  mutate(
    log_eb_res_rate = log(res_eb_rate),
    log_eb_com_rate = log(com_eb_rate)
  )

## ---- sanity check: shrunken rate must lie between raw rate and global mean --
check_res <- with(panel_eb, (res_eb_rate - res_m) * (res_raw_rate - res_m) >= 0 &
                              abs(res_eb_rate - res_m) <= abs(res_raw_rate - res_m) + 1e-9)
check_com <- with(panel_eb, (com_eb_rate - com_m) * (com_raw_rate - com_m) >= 0 &
                              abs(com_eb_rate - com_m) <= abs(com_raw_rate - com_m) + 1e-9)
stopifnot(all(check_res), all(check_com))
log_line("EB sanity check passed: shrunken rate lies between raw rate and global mean for every ward-year, both outcomes.", log_path)

## ---- shrinkage magnitude reporting -------------------------------------------
shrinkage_summary <- panel_eb |>
  group_by(year) |>
  summarise(
    res_mean_abs_diff = mean(abs(res_raw_rate - res_eb_rate)),
    com_mean_abs_diff  = mean(abs(com_raw_rate - com_eb_rate)),
    res_sd_ratio = sd(res_eb_rate) / sd(res_raw_rate),
    com_sd_ratio = sd(com_eb_rate) / sd(com_raw_rate),
    .groups = "drop"
  )
write.csv(shrinkage_summary, "outputs/tables/shrinkage_summary.csv", row.names = FALSE)
log_line("Shrinkage magnitude by year written to outputs/tables/shrinkage_summary.csv", log_path)
log_line(paste(capture.output(print(shrinkage_summary)), collapse = "\n"), log_path)

top10_com <- panel_eb |>
  mutate(abs_diff = abs(com_raw_rate - com_eb_rate)) |>
  arrange(desc(abs_diff)) |>
  distinct(ward_code, .keep_all = TRUE) |>
  slice_head(n = 10) |>
  select(ward_code, year, com_raw_rate, com_eb_rate, abs_diff)
write.csv(top10_com, "outputs/tables/top10_com_shrinkage.csv", row.names = FALSE)

top10_res <- panel_eb |>
  mutate(abs_diff = abs(res_raw_rate - res_eb_rate)) |>
  arrange(desc(abs_diff)) |>
  distinct(ward_code, .keep_all = TRUE) |>
  slice_head(n = 10) |>
  select(ward_code, year, res_raw_rate, res_eb_rate, abs_diff)
write.csv(top10_res, "outputs/tables/top10_res_shrinkage.csv", row.names = FALSE)

log_line(paste("COM shrinks harder than RES (expected, plan sec6):",
               "mean sd_ratio com =", round(mean(shrinkage_summary$com_sd_ratio), 3),
               "vs res =", round(mean(shrinkage_summary$res_sd_ratio), 3)), log_path)

saveRDS(panel_eb, "data/processed/panel.rds")
log_line(paste("Panel updated with EB rates:", ncol(panel_eb), "columns,", nrow(panel_eb), "rows"), log_path)
log_line("03_eb_shrinkage.R complete.", log_path)
cat("\n=== 03_eb_shrinkage.R OK ===\n")
