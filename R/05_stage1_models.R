# =============================================================================
# 05_stage1_models.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase E - Stage-1 household prediction models (CLAUDE.md section 7).
#
# PRIMARY task    : holds_risky (binary classification).
# SECONDARY task  : defensive_share (continuous regression).
# CONDITIONAL task: productive_share = 1 - defensive_share among holds_risky==1.
#
# Human directions (Checkpoint D):
#  (1) Class imbalance: positive rate = 17.1%, so a trivial "never risky" model
#      scores 82.9% accuracy. AUC is the PRIMARY ranking criterion; all four
#      metrics are reported. Stratified 60/40 split kept as-is.
#  (2) Regression: lead with variable importance + coefficient direction; R2/MSE
#      reported but flagged as partly mechanical (mass point at defensive_share=1).
#  (3) Tuning plots required for every hyperparameter model:
#      deviance vs log-lambda (LASSO logit); MSE vs log-lambda (LASSO/Ridge reg);
#      error vs #trees (RF, both); binomial deviance vs iterations (GBM, CV line).
#
# Validation: stratified 60/40 split (primary) + 5-fold CV (reported alongside).
# Models are fit UNWEIGHTED (standard ISL-style prediction); peso weights are
# used only for representative description (Phase D) and Stage-2 aggregation.
# All randomness seeded with set.seed(42).
# =============================================================================

source("R/00_setup.R")
set.seed(42)

fig_dir <- file.path("output", "figures")
tab_dir <- file.path("output", "tables")
mod_dir <- file.path("output", "models")

dat <- readRDS(file.path("data", "clean", "shiw_clean.rds")) %>%
  mutate(
    educ_num     = as.numeric(as.character(educ_head)),   # ordinal 1..6
    holds_risky_f = factor(holds_risky, levels = c(0, 1), labels = c("no", "yes"))
  )

PRED <- c("log_net_wealth","log_income","age_head","age_sq","educ_num",
          "employed_head","female_head","n_members","region","wave")
form_str <- paste("~", paste(PRED, collapse = " + "))
mm <- function(df) model.matrix(as.formula(form_str), df)[, -1, drop = FALSE]

## ---- metric helpers ----------------------------------------------------------
clf_metrics <- function(truth, prob, thr = 0.5) {
  pred <- as.integer(prob >= thr)
  c(Accuracy    = mean(pred == truth),
    Sensitivity = sum(pred == 1 & truth == 1) / sum(truth == 1),
    Specificity = sum(pred == 0 & truth == 0) / sum(truth == 0),
    AUC         = as.numeric(pROC::auc(truth, prob, quiet = TRUE)))
}
reg_metrics <- function(truth, pred) {
  mse <- mean((truth - pred)^2)
  c(MSE = mse, RMSE = sqrt(mse),
    R2 = 1 - sum((truth - pred)^2) / sum((truth - mean(truth))^2))
}

## ---- stratified 60/40 split (on holds_risky) --------------------------------
set.seed(42)
idx_tr <- caret::createDataPartition(dat$holds_risky, p = 0.60, list = FALSE)[, 1]
train <- dat[idx_tr, ]; test <- dat[-idx_tr, ]
cat(sprintf("Split: train=%d (%.1f%% pos), test=%d (%.1f%% pos)\n",
            nrow(train), 100*mean(train$holds_risky),
            nrow(test),  100*mean(test$holds_risky)))

xtr <- mm(train); xte <- mm(test)
ytr_c <- train$holds_risky; yte_c <- test$holds_risky

## ---- generic 5-fold CV (refit configuration on each fold) -------------------
cv_score <- function(data, fit_predict, type = c("auc","rmse"), k = 5) {
  type <- match.arg(type)
  set.seed(42)
  folds <- caret::createFolds(if (type=="auc") data$holds_risky else data$defensive_share, k = k)
  vals <- sapply(folds, function(ix) {
    tr <- data[-ix, ]; te <- data[ix, ]
    p  <- fit_predict(tr, te)
    if (type == "auc") as.numeric(pROC::auc(te$holds_risky, p, quiet = TRUE))
    else sqrt(mean((te$defensive_share - p)^2))
  })
  mean(vals)
}

# =============================================================================
# PART A — CLASSIFICATION: holds_risky
# =============================================================================
clf_rows <- list(); clf_cv <- list()

## A1. Logistic regression (baseline) -----------------------------------------
m_logit <- glm(holds_risky ~ ., data = train[, c("holds_risky", PRED)],
               family = binomial())
p_logit <- predict(m_logit, test, type = "response")
clf_rows[["Logistic"]] <- clf_metrics(yte_c, p_logit)
clf_cv[["Logistic"]] <- cv_score(dat, function(tr, te)
  predict(glm(holds_risky ~ ., data = tr[, c("holds_risky", PRED)], family = binomial()),
          te, type = "response"), "auc")
# coefficients + odds ratios
or_tbl <- tibble(term = names(coef(m_logit)), coef = coef(m_logit),
                 odds_ratio = exp(coef(m_logit)))
readr::write_csv(or_tbl, file.path(tab_dir, "clf_logistic_oddsratios.csv"))

## A2. Probit ------------------------------------------------------------------
m_probit <- glm(holds_risky ~ ., data = train[, c("holds_risky", PRED)],
                family = binomial(link = "probit"))
p_probit <- predict(m_probit, test, type = "response")
clf_rows[["Probit"]] <- clf_metrics(yte_c, p_probit)
clf_cv[["Probit"]] <- cv_score(dat, function(tr, te)
  predict(glm(holds_risky ~ ., data = tr[, c("holds_risky", PRED)],
              family = binomial(link="probit")), te, type = "response"), "auc")

## A3. LDA ---------------------------------------------------------------------
m_lda <- MASS::lda(holds_risky_f ~ ., data = train[, c("holds_risky_f", PRED)])
p_lda <- predict(m_lda, test)$posterior[, "yes"]
clf_rows[["LDA"]] <- clf_metrics(yte_c, p_lda)
clf_cv[["LDA"]] <- cv_score(dat, function(tr, te) {
  tr$holds_risky_f <- factor(tr$holds_risky, 0:1, c("no","yes"))
  predict(MASS::lda(holds_risky_f ~ ., data = tr[, c("holds_risky_f", PRED)]), te)$posterior[, "yes"]
}, "auc")

## A4. LASSO logistic ----------------------------------------------------------
set.seed(42)
cv_lasso_c <- glmnet::cv.glmnet(xtr, ytr_c, family = "binomial",
                                type.measure = "deviance", nfolds = 5)
p_lasso_c <- as.numeric(predict(cv_lasso_c, xte, s = "lambda.min", type = "response"))
clf_rows[["LASSO-logit"]] <- clf_metrics(yte_c, p_lasso_c)
clf_cv[["LASSO-logit"]] <- cv_score(dat, function(tr, te) {
  set.seed(42); cv <- glmnet::cv.glmnet(mm(tr), tr$holds_risky, family="binomial", nfolds=5)
  as.numeric(predict(cv, mm(te), s="lambda.min", type="response"))
}, "auc")
# REQUIRED tuning plot: binomial deviance vs log-lambda
png(file.path(fig_dir, "tune_lasso_logit_deviance.png"), 760, 520, res = 110)
plot(cv_lasso_c); title("LASSO logistic: binomial deviance vs log-lambda", line = 2.6)
dev.off()
cat("LASSO-logit lambda.min =", signif(cv_lasso_c$lambda.min, 4),
    " | n nonzero =", cv_lasso_c$nzero[which(cv_lasso_c$lambda == cv_lasso_c$lambda.min)], "\n")

## A5. Random Forest -----------------------------------------------------------
set.seed(42)
rf_c <- randomForest::randomForest(holds_risky_f ~ ., data = train[, c("holds_risky_f", PRED)],
                                   ntree = 500, importance = TRUE)
p_rf_c <- predict(rf_c, test, type = "prob")[, "yes"]
clf_rows[["RandomForest"]] <- clf_metrics(yte_c, p_rf_c)
clf_cv[["RandomForest"]] <- cv_score(dat, function(tr, te) {
  tr$holds_risky_f <- factor(tr$holds_risky, 0:1, c("no","yes"))
  set.seed(42); rf <- randomForest::randomForest(holds_risky_f ~ ., data = tr[, c("holds_risky_f", PRED)], ntree = 300)
  predict(rf, te, type = "prob")[, "yes"]
}, "auc")
# REQUIRED tuning plot: OOB error vs number of trees
png(file.path(fig_dir, "tune_rf_clf_error_vs_trees.png"), 760, 520, res = 110)
plot(rf_c, main = "Random Forest (classification): OOB error vs #trees")
legend("topright", colnames(rf_c$err.rate), col = 1:3, lty = 1:3, cex = 0.8)
dev.off()

## A6. Gradient Boosting (tune depth & shrinkage via CV) -----------------------
gbm_grid <- expand.grid(depth = c(2, 4), shrink = c(0.05, 0.10))
gbm_cvdev <- numeric(nrow(gbm_grid))
gbm_best  <- NULL
for (i in seq_len(nrow(gbm_grid))) {
  set.seed(42)
  g <- gbm::gbm(holds_risky ~ ., data = train[, c("holds_risky", PRED)],
                distribution = "bernoulli", n.trees = 1500,
                interaction.depth = gbm_grid$depth[i], shrinkage = gbm_grid$shrink[i],
                cv.folds = 5, n.cores = 1, verbose = FALSE)
  bi <- gbm::gbm.perf(g, method = "cv", plot.it = FALSE)
  gbm_cvdev[i] <- min(g$cv.error)
  if (is.null(gbm_best) || gbm_cvdev[i] == min(gbm_cvdev[seq_len(i)])) {
    gbm_best <- g; gbm_best_iter <- bi; gbm_best_row <- gbm_grid[i, ]
  }
}
readr::write_csv(cbind(gbm_grid, cv_deviance = round(gbm_cvdev, 4)),
                 file.path(tab_dir, "clf_gbm_tuning_grid.csv"))
p_gbm_c <- predict(gbm_best, test, n.trees = gbm_best_iter, type = "response")
clf_rows[["GradBoost"]] <- clf_metrics(yte_c, p_gbm_c)
clf_cv[["GradBoost"]] <- cv_score(dat, function(tr, te) {
  set.seed(42); g <- gbm::gbm(holds_risky ~ ., data = tr[, c("holds_risky", PRED)],
        distribution="bernoulli", n.trees=gbm_best_iter,
        interaction.depth=gbm_best_row$depth, shrinkage=gbm_best_row$shrink,
        n.cores=1, verbose=FALSE)
  predict(g, te, n.trees=gbm_best_iter, type="response")
}, "auc")
# REQUIRED tuning plot: binomial deviance vs iterations with CV-optimal line
png(file.path(fig_dir, "tune_gbm_clf_deviance.png"), 760, 520, res = 110)
gbm::gbm.perf(gbm_best, method = "cv")
title(sprintf("GBM (classification): deviance vs iterations (depth=%d, lr=%.2f, opt=%d)",
              gbm_best_row$depth, gbm_best_row$shrink, gbm_best_iter), line = 2.6)
dev.off()

## ---- master CLASSIFICATION summary table (ranked by AUC) --------------------
clf_tbl <- bind_rows(lapply(names(clf_rows), function(nm)
  tibble(Model = nm, CV_AUC_5fold = clf_cv[[nm]],
         Accuracy = clf_rows[[nm]]["Accuracy"], Sensitivity = clf_rows[[nm]]["Sensitivity"],
         Specificity = clf_rows[[nm]]["Specificity"], Test_AUC = clf_rows[[nm]]["AUC"]))) %>%
  arrange(desc(Test_AUC)) %>%
  mutate(across(where(is.numeric), ~round(., 4)))
attr(clf_tbl, "baseline_accuracy") <- round(1 - mean(dat$holds_risky), 4)
readr::write_csv(clf_tbl, file.path(tab_dir, "master_classification_summary.csv"))

## ---- interpretation: var importance (best tree) + PDP + Shapley -------------
png(file.path(fig_dir, "imp_rf_clf_varimp.png"), 820, 600, res = 110)
randomForest::varImpPlot(rf_c, main = "Random Forest (classification) variable importance")
dev.off()
# PDP for top-3 predictors by MeanDecreaseGini (numeric ones)
imp_ord <- rownames(rf_c$importance)[order(-rf_c$importance[, "MeanDecreaseGini"])]
num_preds <- c("log_net_wealth","log_income","age_head","age_sq","educ_num","n_members")
top3 <- head(imp_ord[imp_ord %in% num_preds], 3)
# NB: partialPlot() captures x.var via substitute(), so a loop string must be
# injected as a symbol via eval(call(...)) or it looks for a column literally
# named "v". Wrapped in try() so an interpretation hiccup never kills the pipeline.
try({
  png(file.path(fig_dir, "pdp_rf_clf_top3.png"), 1100, 380, res = 110)
  par(mfrow = c(1, 3))
  train_df <- as.data.frame(train)
  for (v in top3) {
    eval(call("partialPlot", x = quote(rf_c), pred.data = quote(train_df),
              x.var = as.name(v), which.class = "yes",
              main = paste("PDP:", v), xlab = v))
  }
  dev.off()
}, silent = TRUE)
# Shapley for one test household (iml; optional, guarded)
try({
  set.seed(42)
  predf <- function(model, newdata) predict(model, newdata, type = "prob")[, "yes"]
  pr <- iml::Predictor$new(rf_c, data = as.data.frame(test[, PRED]),
                           y = test$holds_risky_f, predict.function = predf)
  sh <- iml::Shapley$new(pr, x.interest = as.data.frame(test[1, PRED]))
  ggsave(file.path(fig_dir, "shap_rf_clf_obs1.png"), plot(sh), width = 7, height = 4.5, dpi = 150)
}, silent = TRUE)

saveRDS(list(logit=m_logit, probit=m_probit, lda=m_lda, lasso=cv_lasso_c,
             rf=rf_c, gbm=gbm_best, gbm_iter=gbm_best_iter),
        file.path(mod_dir, "stage1_classification.rds"))

# =============================================================================
# PART B — REGRESSION: defensive_share  (lead with importance; fit metrics flagged)
# =============================================================================
reg_rows <- list(); reg_cv <- list()
ytr_r <- train$defensive_share; yte_r <- test$defensive_share

## B1. OLS baseline ------------------------------------------------------------
m_ols <- lm(defensive_share ~ ., data = train[, c("defensive_share", PRED)])
p_ols <- predict(m_ols, test)
reg_rows[["OLS"]] <- reg_metrics(yte_r, p_ols)
ols_adj_r2 <- summary(m_ols)$adj.r.squared
reg_cv[["OLS"]] <- cv_score(dat, function(tr, te)
  predict(lm(defensive_share ~ ., data = tr[, c("defensive_share", PRED)]), te), "rmse")

## B2. LASSO regression --------------------------------------------------------
set.seed(42)
cv_lasso_r <- glmnet::cv.glmnet(xtr, ytr_r, alpha = 1, type.measure = "mse", nfolds = 5)
p_lasso_r <- as.numeric(predict(cv_lasso_r, xte, s = "lambda.min"))
reg_rows[["LASSO"]] <- reg_metrics(yte_r, p_lasso_r)
reg_cv[["LASSO"]] <- cv_score(dat, function(tr, te) {
  set.seed(42); cv <- glmnet::cv.glmnet(mm(tr), tr$defensive_share, alpha=1, nfolds=5)
  as.numeric(predict(cv, mm(te), s="lambda.min"))
}, "rmse")
png(file.path(fig_dir, "tune_lasso_reg_mse.png"), 760, 520, res = 110)
plot(cv_lasso_r); title("LASSO regression: MSE vs log-lambda", line = 2.6)
dev.off()
lasso_sel <- rownames(coef(cv_lasso_r, s = "lambda.min"))[which(as.numeric(coef(cv_lasso_r, s="lambda.min")) != 0)]
writeLines(lasso_sel, file.path(tab_dir, "reg_lasso_selected_vars.txt"))

## B3. Ridge regression --------------------------------------------------------
set.seed(42)
cv_ridge_r <- glmnet::cv.glmnet(xtr, ytr_r, alpha = 0, type.measure = "mse", nfolds = 5)
p_ridge_r <- as.numeric(predict(cv_ridge_r, xte, s = "lambda.min"))
reg_rows[["Ridge"]] <- reg_metrics(yte_r, p_ridge_r)
reg_cv[["Ridge"]] <- cv_score(dat, function(tr, te) {
  set.seed(42); cv <- glmnet::cv.glmnet(mm(tr), tr$defensive_share, alpha=0, nfolds=5)
  as.numeric(predict(cv, mm(te), s="lambda.min"))
}, "rmse")
png(file.path(fig_dir, "tune_ridge_reg_mse.png"), 760, 520, res = 110)
plot(cv_ridge_r); title("Ridge regression: MSE vs log-lambda", line = 2.6)
dev.off()

## B4. Random Forest regression ------------------------------------------------
set.seed(42)
rf_r <- randomForest::randomForest(defensive_share ~ ., data = train[, c("defensive_share", PRED)],
                                   ntree = 500, importance = TRUE)
p_rf_r <- predict(rf_r, test)
reg_rows[["RandomForest"]] <- reg_metrics(yte_r, p_rf_r)
reg_cv[["RandomForest"]] <- cv_score(dat, function(tr, te) {
  set.seed(42); rf <- randomForest::randomForest(defensive_share ~ ., data = tr[, c("defensive_share", PRED)], ntree = 300)
  predict(rf, te)
}, "rmse")
png(file.path(fig_dir, "tune_rf_reg_error_vs_trees.png"), 760, 520, res = 110)
plot(rf_r, main = "Random Forest (regression): OOB MSE vs #trees")
dev.off()
png(file.path(fig_dir, "imp_rf_reg_varimp.png"), 820, 600, res = 110)
randomForest::varImpPlot(rf_r, main = "Random Forest (regression) variable importance")
dev.off()

## B5. Gradient Boosting regression --------------------------------------------
set.seed(42)
gbm_r <- gbm::gbm(defensive_share ~ ., data = train[, c("defensive_share", PRED)],
                  distribution = "gaussian", n.trees = 1500, interaction.depth = 4,
                  shrinkage = 0.05, cv.folds = 5, n.cores = 1, verbose = FALSE)
gbm_r_iter <- gbm::gbm.perf(gbm_r, method = "cv", plot.it = FALSE)
p_gbm_r <- predict(gbm_r, test, n.trees = gbm_r_iter)
reg_rows[["GradBoost"]] <- reg_metrics(yte_r, p_gbm_r)
reg_cv[["GradBoost"]] <- cv_score(dat, function(tr, te) {
  set.seed(42); g <- gbm::gbm(defensive_share ~ ., data = tr[, c("defensive_share", PRED)],
        distribution="gaussian", n.trees=gbm_r_iter, interaction.depth=4, shrinkage=0.05,
        n.cores=1, verbose=FALSE)
  predict(g, te, n.trees=gbm_r_iter)
}, "rmse")
png(file.path(fig_dir, "tune_gbm_reg_deviance.png"), 760, 520, res = 110)
gbm::gbm.perf(gbm_r, method = "cv")
title(sprintf("GBM (regression): deviance vs iterations (opt=%d)", gbm_r_iter), line = 2.6)
dev.off()

## ---- master REGRESSION summary table ----------------------------------------
reg_tbl <- bind_rows(lapply(names(reg_rows), function(nm)
  tibble(Model = nm, CV_RMSE_5fold = reg_cv[[nm]],
         Test_MSE = reg_rows[[nm]]["MSE"], Test_RMSE = reg_rows[[nm]]["RMSE"],
         Test_R2 = reg_rows[[nm]]["R2"]))) %>%
  arrange(Test_RMSE) %>% mutate(across(where(is.numeric), ~round(., 5)))
readr::write_csv(reg_tbl, file.path(tab_dir, "master_regression_summary.csv"))

saveRDS(list(ols=m_ols, lasso=cv_lasso_r, ridge=cv_ridge_r, rf=rf_r,
             gbm=gbm_r, gbm_iter=gbm_r_iter, ols_adj_r2=ols_adj_r2),
        file.path(mod_dir, "stage1_regression.rds"))

# =============================================================================
# PART C — CONDITIONAL subsample: productive_share among holds_risky == 1
# =============================================================================
sub <- dat %>% filter(holds_risky == 1) %>% mutate(productive_share = 1 - defensive_share)
set.seed(42)
si <- caret::createDataPartition(sub$productive_share, p = 0.60, list = FALSE)[, 1]
s_tr <- sub[si, ]; s_te <- sub[-si, ]
SPRED <- setdiff(PRED, NULL)
s_form <- as.formula(paste("productive_share ~", paste(SPRED, collapse = " + ")))

m_sub_ols <- lm(s_form, data = s_tr)
p_sub_ols <- predict(m_sub_ols, s_te)
sx_tr <- model.matrix(as.formula(form_str), s_tr)[, -1]
sx_te <- model.matrix(as.formula(form_str), s_te)[, -1]
set.seed(42)
m_sub_lasso <- glmnet::cv.glmnet(sx_tr, s_tr$productive_share, alpha = 1, nfolds = 5)
p_sub_lasso <- as.numeric(predict(m_sub_lasso, sx_te, s = "lambda.min"))

sub_tbl <- tibble(
  Model = c("OLS", "LASSO"),
  n_train = nrow(s_tr), n_test = nrow(s_te),
  Test_RMSE = c(reg_metrics(s_te$productive_share, p_sub_ols)["RMSE"],
                reg_metrics(s_te$productive_share, p_sub_lasso)["RMSE"]),
  Test_R2 = c(reg_metrics(s_te$productive_share, p_sub_ols)["R2"],
              reg_metrics(s_te$productive_share, p_sub_lasso)["R2"])) %>%
  mutate(across(where(is.numeric), ~round(., 5)))
readr::write_csv(sub_tbl, file.path(tab_dir, "conditional_productive_share_summary.csv"))

# one importance plot: standardized OLS coefficients (numeric predictors)
sc <- summary(m_sub_ols)$coefficients
sd_x <- sapply(s_tr[, c("log_net_wealth","log_income","age_head","age_sq","educ_num",
                        "employed_head","female_head","n_members")], sd)
std_co <- tibble(term = names(sd_x),
                 std_coef = coef(m_sub_ols)[names(sd_x)] * sd_x / sd(s_tr$productive_share)) %>%
  arrange(desc(abs(std_coef)))
readr::write_csv(std_co, file.path(tab_dir, "conditional_ols_std_coefs.csv"))
p_sub_imp <- ggplot(std_co, aes(reorder(term, std_coef), std_coef)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "Productive share (holds_risky==1): standardized OLS coefficients",
       x = NULL, y = "Std. coefficient")
ggsave(file.path(fig_dir, "imp_conditional_productive_share.png"), p_sub_imp, width = 7, height = 4.5, dpi = 150)
saveRDS(list(ols = m_sub_ols, lasso = m_sub_lasso), file.path(mod_dir, "stage1_conditional.rds"))

# =============================================================================
# Console report for Checkpoint E
# =============================================================================
cat("\n================ MASTER CLASSIFICATION (ranked by AUC) ================\n")
cat("Baseline 'never risky' accuracy =", attr(clf_tbl, "baseline_accuracy"), "\n")
print(as.data.frame(clf_tbl), row.names = FALSE)
cat("\n================ MASTER REGRESSION (defensive_share) ================\n")
cat("(R2/MSE partly mechanical due to mass point at 1.0; interpret via importance)\n")
cat("OLS adjusted R2 (train):", round(ols_adj_r2, 4), "\n")
print(as.data.frame(reg_tbl), row.names = FALSE)
cat("\nLASSO-selected variables (defensive_share):\n"); print(lasso_sel)
cat("\n================ CONDITIONAL (productive_share | holds_risky==1) ================\n")
print(as.data.frame(sub_tbl), row.names = FALSE)
cat("\nTop standardized OLS coefficients (conditional):\n"); print(as.data.frame(head(std_co, 6)), row.names = FALSE)
cat("\nGBM classification best config: depth=", gbm_best_row$depth,
    " lr=", gbm_best_row$shrink, " iters=", gbm_best_iter, "\n")
cat("\nFigures:\n"); print(list.files(fig_dir, pattern = "^(tune|imp|pdp|shap)"))
cat("Tables:\n"); print(list.files(tab_dir, pattern = "^(master|clf|reg|conditional)"))
cat("\nStage-1 modelling complete.\n")
