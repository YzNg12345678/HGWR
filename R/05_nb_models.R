# Step 05 -- Negative binomial models: THE PAPER'S SUBSTANTIVE EFFECTS
# (plan sec7). Natural-unit covariates (technical guide sec8). HGWR (06+) is a
# stationarity test layered on top of these results, never their source --
# pipeline pauses after this step per the working agreement in CLAUDE.md.

suppressMessages({
  library(dplyr)
  library(MASS)
  library(broom)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")
log_path <- "logs/05_nb_models.log"
if (file.exists(log_path)) file.remove(log_path)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/models", showWarnings = FALSE, recursive = TRUE)

panel <- readRDS("data/processed/panel.rds")
panel$year <- factor(panel$year)

## ---- primary models (plan sec7, verbatim RHS) --------------------------------
fit_res <- glm.nb(
  res_count ~ centrality_weighted + pct_flats + pct_social_rented +
    residential_turnover + deprivation + resident_density +
    year + offset(log(dwellings)),
  data = panel
)

fit_com <- glm.nb(
  com_count ~ centrality_weighted + pct_mixed_dwelling + pct_mixed_nondwelling +
    premises_density + employment_density + deprivation +
    year + offset(log(premises)),
  data = panel
)

log_line(paste("RES NB converged:", fit_res$converged, "| theta =", round(fit_res$theta, 3),
               "(SE", round(fit_res$SE.theta, 3), ") | AIC =", round(AIC(fit_res), 1)), log_path)
log_line(paste("COM NB converged:", fit_com$converged, "| theta =", round(fit_com$theta, 3),
               "(SE", round(fit_com$SE.theta, 3), ") | AIC =", round(AIC(fit_com), 1)), log_path)

saveRDS(fit_res, "outputs/models/nb_res.rds")
saveRDS(fit_com, "outputs/models/nb_com.rds")

## ---- IRR tables with 95% CIs --------------------------------------------------
irr_table <- function(fit, label) {
  co <- coef(fit)
  ci <- confint.default(fit)  # Wald CI -- profile CI (confint()) is slow at n=2720; documented choice
  tibble(
    model = label,
    term = names(co),
    IRR = exp(co),
    ci_low = exp(ci[, 1]),
    ci_high = exp(ci[, 2]),
    p_value = summary(fit)$coefficients[, "Pr(>|z|)"]
  )
}

irr_res <- irr_table(fit_res, "RES")
irr_com <- irr_table(fit_com, "COM")
irr_all <- bind_rows(irr_res, irr_com) |> filter(!grepl("^year", term))

write.csv(irr_all, "outputs/tables/nb_irr_table.csv", row.names = FALSE)
log_line(paste(capture.output(print(irr_all, n = 30)), collapse = "\n"), log_path)

## ---- quadratic centrality check (plan sec5: test non-monotonicity) -----------
fit_res_q <- update(fit_res, . ~ . + I(centrality_weighted^2))
fit_com_q <- update(fit_com, . ~ . + I(centrality_weighted^2))

lrt_res <- anova(fit_res, fit_res_q)
lrt_com <- anova(fit_com, fit_com_q)

log_line("Quadratic centrality LRT -- RES:", log_path)
log_line(paste(capture.output(print(lrt_res)), collapse = "\n"), log_path)
log_line("Quadratic centrality LRT -- COM:", log_path)
log_line(paste(capture.output(print(lrt_com)), collapse = "\n"), log_path)

quad_p_res <- tail(lrt_res$`Pr(Chi)`, 1)
quad_p_com <- tail(lrt_com$`Pr(Chi)`, 1)
log_line(paste0("Quadratic term significant at alpha=0.05 -- RES: ", !is.na(quad_p_res) && quad_p_res < 0.05,
               " (p=", round(quad_p_res, 4), ") | COM: ", !is.na(quad_p_com) && quad_p_com < 0.05,
               " (p=", round(quad_p_com, 4), ")"), log_path)
log_line("If significant, functional form carries into HGWR per plan sec5 -- flagged for the next (HGWR) stage, not acted on here.", log_path)

saveRDS(fit_res_q, "outputs/models/nb_res_quadratic.rds")
saveRDS(fit_com_q, "outputs/models/nb_com_quadratic.rds")

log_line("05_nb_models.R complete. PIPELINE PAUSES HERE per working agreement -- awaiting review before 06_hgwr_fits.R.", log_path)
cat("\n=== 05_nb_models.R OK -- PAUSING FOR REVIEW BEFORE HGWR ===\n")
