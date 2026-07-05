# =============================================================================
# 07_stage2_panel.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase F (part 2) - Stage-2 regional panel regression.
#
# Tests the macro association: does a region's LAGGED defensive allocation
# predict its labour productivity?
#
# LAG (Checkpoint E direction): SHIW is biennial, so "lagged defensive
# allocation" = the previous wave's regional mean predicting current
# productivity, i.e. defensive_share at wave w is paired with productivity at
# year w+2 (a genuine 2-year lag -> the reverse-causality mitigation).
#   wave 2016 -> productivity 2018   (valid)
#   wave 2020 -> productivity 2022   (valid)
#   wave 2022 -> productivity 2024   (DROPPED: employment data ends 2023)
# The ideal biennial design would also give productivity 2020 <- wave 2018, but
# the 2018 SHIW wave is ABSENT from the archive, so that year is lost. Net:
# 2 productivity years x 20 regions = 40 region-year observations.
#
# ESTIMATION (Checkpoint E + CLAUDE.md): start with plain OLS using region and
# year DUMMIES as "fixed effects". Count p (incl. dummies) vs n~40; if p>20,
# switch to LASSO with penalty.factor=0 on the two structural regressors
# (defensive_share_lagged, log_loan_intensity) so they are always retained -
# this is the "Estimation of Saturated Models" approach from the lecture slide.
#
# n is PRINTED at every stage; with n~40 every dropped observation is accounted.
# =============================================================================

source("R/00_setup.R")
set.seed(42)

fig_dir <- file.path("output", "figures")
tab_dir <- file.path("output", "tables")

region_wave <- readRDS(file.path("data", "clean", "region_wave_aggregates.rds"))
panel_prod  <- readRDS(file.path("data", "clean", "panel_productivity.rds"))

cat("STAGE-2 OBSERVATION ACCOUNTING\n", strrep("-", 40), "\n")
cat("region_wave aggregates (n):", nrow(region_wave), "  [20 regions x 3 waves]\n")
cat("panel_productivity rows (n):", nrow(panel_prod), "  [20 regions x 2015-2023]\n")

## ---- build the 2-year lag ----------------------------------------------------
lagged <- region_wave %>%
  mutate(prod_year = wave + 2L) %>%
  transmute(nuts2, region_name_std, wave, prod_year,
            defensive_share_lagged    = defensive_share_mean,
            equity_participation_lagged = equity_participation_rate,
            n_hh_lagged = n_hh)

cat("\nAfter assigning prod_year = wave + 2:\n")
print(as.data.frame(lagged %>% count(wave, prod_year, name = "region_rows")), row.names = FALSE)

## ---- merge with productivity at prod_year -----------------------------------
panel <- lagged %>%
  inner_join(panel_prod %>% dplyr::select(nuts2, year, log_labour_productivity,
                                          labour_productivity, log_loan_intensity,
                                          loan_intensity),
             by = c("nuts2" = "nuts2", "prod_year" = "year"))

cat("\nAfter inner_join with productivity (drops wave 2022 -> needs 2024):\n")
cat("  n =", nrow(panel), " | regions =", n_distinct(panel$nuts2),
    " | productivity years =", paste(sort(unique(panel$prod_year)), collapse = ", "), "\n")
cat("  Dropped: wave 2022 (",  sum(lagged$wave == 2022), "region-rows) - prod year 2024 unavailable.\n")
cat("  Also structurally absent: prod year 2020 (would need 2018 wave, missing).\n")

## ---- drop any rows with missing key fields, accounting for each --------------
n_before <- nrow(panel)
panel <- panel %>%
  filter(!is.na(log_labour_productivity), !is.na(defensive_share_lagged),
         !is.na(log_loan_intensity))
cat("\nMissing-data drops:", n_before - nrow(panel), " | FINAL n =", nrow(panel), "\n")

panel <- panel %>% mutate(region = factor(nuts2), year_f = factor(prod_year))
saveRDS(panel, file.path("data", "clean", "stage2_panel.rds"))
readr::write_csv(panel, file.path("data", "clean", "stage2_panel.csv"))

# =============================================================================
# 1. Plain OLS with region + year dummies ("fixed effects")
# =============================================================================
m_fe <- lm(log_labour_productivity ~ defensive_share_lagged + log_loan_intensity +
             region + year_f, data = panel)
p_fe <- length(coef(m_fe)) - 1L           # predictors excluding intercept
cat("\n=== OLS (region + year dummies) ===\n")
cat("Predictors p (excl. intercept):", p_fe, " vs n =", nrow(panel),
    " (rule of thumb n/3 =", round(nrow(panel)/3, 1), ")\n")
cat("=> p exceeds 20:", p_fe > 20, " -> switch to saturated-model LASSO.\n")
co_fe <- summary(m_fe)$coefficients
cat(sprintf("OLS coef on defensive_share_lagged: %.4f (SE %.4f), adj R2 = %.4f\n",
            co_fe["defensive_share_lagged","Estimate"],
            co_fe["defensive_share_lagged","Std. Error"],
            summary(m_fe)$adj.r.squared))

# A pooled (no region FE) OLS for the raw cross-region association as well
m_pool <- lm(log_labour_productivity ~ defensive_share_lagged + log_loan_intensity +
               year_f, data = panel)
cat(sprintf("Pooled OLS (no region FE) coef on defensive_share_lagged: %.4f (SE %.4f), adj R2 = %.4f\n",
            summary(m_pool)$coefficients["defensive_share_lagged","Estimate"],
            summary(m_pool)$coefficients["defensive_share_lagged","Std. Error"],
            summary(m_pool)$adj.r.squared))

# =============================================================================
# 2. Saturated-model LASSO: dummies penalised, structural regressors forced in
#    (penalty.factor = 0 keeps defensive_share_lagged & log_loan_intensity)
# =============================================================================
X <- model.matrix(~ defensive_share_lagged + log_loan_intensity + region + year_f,
                  data = panel)[, -1, drop = FALSE]
y <- panel$log_labour_productivity
pf <- ifelse(colnames(X) %in% c("defensive_share_lagged", "log_loan_intensity"), 0, 1)

set.seed(42)
cv_sat <- glmnet::cv.glmnet(X, y, alpha = 1, penalty.factor = pf,
                            nfolds = 10, standardize = TRUE)
coef_min <- coef(cv_sat, s = "lambda.min")
coef_1se <- coef(cv_sat, s = "lambda.1se")
get_co <- function(cf, nm) as.numeric(cf[nm, ])
cat("\n=== Saturated-model LASSO (Estimation of Saturated Models) ===\n")
cat("lambda.min =", signif(cv_sat$lambda.min, 4),
    " | lambda.1se =", signif(cv_sat$lambda.1se, 4), "\n")
cat(sprintf("LASSO coef on defensive_share_lagged: %.4f (lambda.min) | %.4f (lambda.1se)\n",
            get_co(coef_min, "defensive_share_lagged"), get_co(coef_1se, "defensive_share_lagged")))
cat(sprintf("LASSO coef on log_loan_intensity:    %.4f (lambda.min) | %.4f (lambda.1se)\n",
            get_co(coef_min, "log_loan_intensity"), get_co(coef_1se, "log_loan_intensity")))
n_dummies_kept <- sum(get_co(coef_min, rownames(coef_min)) != 0 &
                        grepl("^region|^year_f", rownames(coef_min)))
cat("Region/year dummies retained at lambda.min:", n_dummies_kept, "\n")

# REQUIRED tuning plot: MSE vs log-lambda for the saturated LASSO
png(file.path(fig_dir, "tune_stage2_lasso_mse.png"), 760, 520, res = 110)
plot(cv_sat); title("Stage-2 saturated LASSO: MSE vs log-lambda", line = 2.6)
dev.off()

## ---- coefficient summary table ----------------------------------------------
coef_tbl <- tibble(
  term  = c("defensive_share_lagged", "log_loan_intensity"),
  OLS_FE_coef    = c(co_fe["defensive_share_lagged","Estimate"],
                     co_fe["log_loan_intensity","Estimate"]),
  OLS_FE_se      = c(co_fe["defensive_share_lagged","Std. Error"],
                     co_fe["log_loan_intensity","Std. Error"]),
  Pooled_coef    = c(summary(m_pool)$coefficients["defensive_share_lagged","Estimate"],
                     summary(m_pool)$coefficients["log_loan_intensity","Estimate"]),
  LASSO_min_coef = c(get_co(coef_min, "defensive_share_lagged"),
                     get_co(coef_min, "log_loan_intensity")),
  LASSO_1se_coef = c(get_co(coef_1se, "defensive_share_lagged"),
                     get_co(coef_1se, "log_loan_intensity"))
) %>% mutate(across(where(is.numeric), ~round(., 4)))
readr::write_csv(coef_tbl, file.path(tab_dir, "stage2_coefficients.csv"))

## ---- fitted vs actual plot (from the saturated LASSO, lambda.min) -----------
panel$fitted_lasso <- as.numeric(predict(cv_sat, X, s = "lambda.min"))
panel$fitted_ols   <- as.numeric(predict(m_fe))
r2_lasso <- 1 - sum((y - panel$fitted_lasso)^2) / sum((y - mean(y))^2)
p_fit <- ggplot(panel, aes(fitted_lasso, log_labour_productivity)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey50") +
  geom_point(aes(colour = year_f), size = 2) +
  labs(title = "Stage-2: fitted vs actual log labour productivity",
       subtitle = sprintf("Saturated LASSO (lambda.min); in-sample R2 = %.3f; n = %d", r2_lasso, nrow(panel)),
       x = "Fitted (LASSO)", y = "Actual", colour = "Prod. year")
ggsave(file.path(fig_dir, "stage2_fitted_vs_actual.png"), p_fit, width = 7, height = 4.8, dpi = 150)

## ---- scatter: lagged defensive share vs productivity (raw association) -------
p_sc <- ggplot(panel, aes(defensive_share_lagged, log_labour_productivity)) +
  geom_point(aes(colour = year_f), size = 2) +
  geom_smooth(method = "lm", se = TRUE, colour = "black", linewidth = 0.6) +
  labs(title = "Regional productivity vs lagged defensive allocation",
       subtitle = sprintf("n = %d region-years (2-year lag); pattern, not proof of causation", nrow(panel)),
       x = "Defensive share (regional mean, 2-year lag)",
       y = "log labour productivity", colour = "Prod. year")
ggsave(file.path(fig_dir, "stage2_scatter_defensive_vs_prod.png"), p_sc, width = 7, height = 4.8, dpi = 150)

# =============================================================================
# Console report for Checkpoint F
# =============================================================================
cat("\n================ STAGE-2 SUMMARY ================\n")
cat("FINAL n =", nrow(panel), "region-years (", n_distinct(panel$nuts2), "regions x",
    n_distinct(panel$prod_year), "productivity years:",
    paste(sort(unique(panel$prod_year)), collapse = "/"), ")\n")
cat("\nCoefficient comparison (key regressors):\n")
print(as.data.frame(coef_tbl), row.names = FALSE)
cat("\nInterpretation note: with n=40 and region fixed effects, the defensive_share\n")
cat("coefficient is identified from WITHIN-region change between the two periods.\n")
cat("Emphasise sign and magnitude, NOT significance stars (n is small).\n")
cat("\nFigures: stage2_fitted_vs_actual.png, stage2_scatter_defensive_vs_prod.png,\n")
cat("         tune_stage2_lasso_mse.png\n")
cat("Tables:  stage2_coefficients.csv ; data/clean/stage2_panel.(rds|csv)\n")
