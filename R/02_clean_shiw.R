# =============================================================================
# 02_clean_shiw.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase C (part 1) — Clean the SHIW household data into one analysis table.
#
# Builds the Stage-1 outcomes and predictors on the THREE waves that overlap
# ISTAT/BdI coverage: 2016, 2020, 2022 (2018 is ABSENT from this archive; 2022
# is present — confirmed at Checkpoint B). Output feeds both Stage-1 modelling
# and the Stage-2 regional aggregation.
#
# CONFIRMED asset mapping (Checkpoint B, human-approved):
#   af1 = deposits            -> DEFENSIVE (numerator)
#   af2 = bonds / govt sec.   -> DEFENSIVE (numerator)
#   af3 = shares/funds/managed-> PRODUCTIVE/RISKY
#   af4 = insurance/pensions  -> EXCLUDED from both numerators; denominator only
#   real_estate (= ricf$ar1)  -> DEFENSIVE (numerator)
#
#   holds_risky     = 1 if af3 > 0 else 0
#   defensive_share = (real_estate + af1 + af2) /
#                     (real_estate + af1 + af2 + af3 + af4)
#
# DOCUMENTED DEVIATIONS (flagged at Checkpoint C):
#   * real_estate uses ricf$ar1 (harmonised real-estate aggregate), NOT
#     imma$valabit: imma has property rows for only 5,271 / 23,300 households in
#     these waves and correlates weakly (r=0.39) with the balance sheet, so it is
#     too sparse to be the real-estate source. ar1 is populated for all rows and
#     on the same euro scale as af. (CLAUDE.md Hard Rule #1 closest-equivalent.)
#   * all of af3 is treated as productive even though it also contains corporate
#     bonds; this marginally OVERSTATES productive allocation, which makes the
#     thesis's defensive-allocation finding CONSERVATIVE (documented in the data
#     dictionary + limitations).
#   * business equity (ricf$ar2) and valuables (ricf$ar3) are EXCLUDED from the
#     defensive_share denominator, per the approved formula (total assets here =
#     real estate + total financial assets). Flagged as a sensitivity.
# =============================================================================

source("R/00_setup.R")
suppressPackageStartupMessages(library(haven))

WAVES   <- c(2016, 2020, 2022)
raw_rds <- file.path("data", "clean", "raw_rds")
num     <- function(x) as.numeric(x)   # strip haven labels -> numeric

# winsorise at 1st/99th percentile (documented in §C step 5)
winsorise <- function(x, p = 0.01) {
  q <- quantile(x, c(p, 1 - p), na.rm = TRUE)
  pmin(pmax(x, q[1]), q[2])
}

## ---- 1. Load raw caches, restrict to the three waves -------------------------
ricf <- readRDS(file.path(raw_rds, "ricf.rds")) %>% filter(anno %in% WAVES)
rfam <- readRDS(file.path(raw_rds, "rfam.rds")) %>% filter(anno %in% WAVES)
fami <- readRDS(file.path(raw_rds, "fami.rds")) %>% filter(anno %in% WAVES)
peso <- readRDS(file.path(raw_rds, "peso.rds")) %>% filter(anno %in% WAVES)
comp <- readRDS(file.path(raw_rds, "comp.rds")) %>% filter(anno %in% WAVES)

n_start <- nrow(ricf)
message("Households (ricf rows) in waves 2016/2020/2022: ", n_start)

## ---- 2. Balance-sheet items from ricf ---------------------------------------
bs <- ricf %>% transmute(
  nquest, anno,
  w   = num(w),
  af  = num(af),
  af1 = num(af1), af2 = num(af2), af3 = num(af3), af4 = num(af4),
  ar  = num(ar),  ar1 = num(ar1), ar2 = num(ar2), ar3 = num(ar3),
  pf  = num(pf)
) %>%
  mutate(real_estate = ar1)   # ar1 = real-estate aggregate (see header deviation)

## ---- 3. Income from rfam, weights from peso, size from fami ------------------
inc  <- rfam %>% transmute(nquest, anno, y = num(y))
wts  <- peso %>% transmute(nquest, anno, peso = num(peso), pesopop = num(pesopop))
size <- fami %>% transmute(nquest, anno, n_members = num(ncomp))

## ---- 4. Head-of-household record from comp (par == 1) ------------------------
# Confirmed: exactly one par==1 record per household; ireg is the region (1-20),
# studio = education (1-6), qualp3 in {1,2} = employed, sesso in {1,2}.
head_hh <- comp %>%
  filter(num(par) == 1) %>%
  transmute(
    nquest, anno,
    ireg          = num(ireg),
    age_head      = num(eta),
    educ_head     = num(studio),                       # ordinal 1..6
    employed_head = as.integer(num(qualp3) %in% c(1, 2)),
    female_head   = as.integer(num(sesso) == 2)        # extra std. predictor
  )

## ---- 5. Merge everything on nquest + anno -----------------------------------
hh <- bs %>%
  left_join(inc,     by = c("nquest", "anno")) %>%
  left_join(wts,     by = c("nquest", "anno")) %>%
  left_join(size,    by = c("nquest", "anno")) %>%
  left_join(head_hh, by = c("nquest", "anno"))

## ---- 6. Outcome variables (confirmed mapping) -------------------------------
hh <- hh %>%
  mutate(
    total_assets    = real_estate + af1 + af2 + af3 + af4,   # = real_estate + af
    defensive_num   = real_estate + af1 + af2,
    defensive_share = ifelse(total_assets > 0, defensive_num / total_assets, NA_real_),
    holds_risky     = as.integer(af3 > 0)
  )

## ---- 7. Drop rule (CLAUDE.md §C step 6) -------------------------------------
# Drop households missing ireg, w, or af, and those with non-positive total
# assets (defensive_share undefined). Document each count.
n_miss_ireg <- sum(is.na(hh$ireg))
n_miss_w    <- sum(is.na(hh$w))
n_miss_af   <- sum(is.na(hh$af))
n_bad_tot   <- sum(!(hh$total_assets > 0) | is.na(hh$total_assets))

hh <- hh %>%
  filter(!is.na(ireg), !is.na(w), !is.na(af), total_assets > 0)

message("Dropped — missing ireg: ", n_miss_ireg,
        " | missing w: ", n_miss_w,
        " | missing af: ", n_miss_af,
        " | non-positive total assets: ", n_bad_tot)
message("Households retained: ", nrow(hh), " of ", n_start)

## ---- 8. Winsorise wealth & income, then build logged predictors -------------
hh <- hh %>%
  mutate(
    w_wins = winsorise(w),
    y_wins = winsorise(y),
    # net wealth can be <=0 (3.4%): winsorise then floor at EUR 1 before logging.
    log_net_wealth = log(pmax(w_wins, 1)),
    log_income     = log(pmax(y_wins, 1)),
    age_sq         = age_head^2,
    region         = factor(ireg, levels = 1:20),
    wave           = factor(anno, levels = WAVES),
    educ_head      = factor(educ_head, levels = 1:6, ordered = TRUE)
  )

# TODO(fin-literacy): the SHIW *historical* archive carries no clean
# financial-literacy variable (fami's p*/l* asset fields are ordinal codes, not a
# literacy measure). No proxy is included; noted as a limitation.

## ---- 9. Final analysis columns ----------------------------------------------
shiw_clean <- hh %>%
  transmute(
    nquest, anno, wave, region, ireg,
    peso, pesopop,
    # outcomes
    holds_risky, defensive_share,
    # raw components (for aggregation / audit)
    real_estate, af1, af2, af3, af4, af, ar, ar2, ar3, pf, w, y, total_assets,
    # predictors
    log_net_wealth, log_income, age_head, age_sq,
    educ_head, employed_head, female_head, n_members
  )

## ---- 10. Save ----------------------------------------------------------------
saveRDS(shiw_clean, file.path("data", "clean", "shiw_clean.rds"))
readr::write_csv(shiw_clean, file.path("data", "clean", "shiw_clean.csv"))

## ---- 11. Console summary for Checkpoint C -----------------------------------
cat("\n================ shiw_clean summary ================\n")
cat("rows:", nrow(shiw_clean), " cols:", ncol(shiw_clean), "\n")
cat("rows per wave:\n"); print(table(shiw_clean$wave))
cat("\nholds_risky (share=1):", round(mean(shiw_clean$holds_risky), 4), "\n")
cat("defensive_share summary:\n"); print(round(summary(shiw_clean$defensive_share), 4))
cat("\nweighted mean defensive_share (peso):",
    round(weighted.mean(shiw_clean$defensive_share, shiw_clean$peso, na.rm = TRUE), 4), "\n")
cat("weighted holds_risky rate (peso):",
    round(weighted.mean(shiw_clean$holds_risky, shiw_clean$peso, na.rm = TRUE), 4), "\n")
cat("\npredictor NA counts:\n")
print(sapply(shiw_clean[c("log_net_wealth","log_income","age_head","educ_head",
                          "employed_head","female_head","n_members")],
             function(x) sum(is.na(x))))
cat("\n5-row sample:\n")
print(as.data.frame(head(shiw_clean, 5)))
