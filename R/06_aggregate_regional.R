# =============================================================================
# 06_aggregate_regional.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase F (part 1) - Aggregate the cleaned household data to region x wave.
#
# Human direction (Checkpoint E): use peso-WEIGHTED means for the regional
# defensive_share and equity-participation measures. Unweighted means would
# over-represent small households in sparse regions and distort the regional
# measure. n is printed at every step (n ~ 60 region-waves; every drop matters).
# =============================================================================

source("R/00_setup.R")

dat <- readRDS(file.path("data", "clean", "shiw_clean.rds"))

cat("Households in shiw_clean:", nrow(dat), "\n")
cat("Waves present:", paste(sort(unique(dat$anno)), collapse = ", "), "\n")

## ---- peso-weighted region x wave aggregates ---------------------------------
region_wave <- dat %>%
  group_by(region_name_std, nuts2, anno) %>%
  summarise(
    defensive_share_mean       = weighted.mean(defensive_share, peso),
    equity_participation_rate  = weighted.mean(holds_risky, peso),
    # unweighted versions kept only for an audit/robustness comparison
    defensive_share_mean_unw   = mean(defensive_share),
    equity_participation_unw   = mean(holds_risky),
    n_hh                       = n(),
    sum_peso                   = sum(peso),
    .groups = "drop"
  ) %>%
  rename(wave = anno) %>%
  arrange(nuts2, wave)

## ---- sanity / coverage checks -----------------------------------------------
cat("\nRegion-wave rows:", nrow(region_wave),
    " | regions:", n_distinct(region_wave$nuts2),
    " | waves:", paste(sort(unique(region_wave$wave)), collapse = ", "), "\n")
cat("Expected 20 regions x 3 waves = 60. Got", nrow(region_wave), "\n")
stopifnot(nrow(region_wave) == 60)

cat("\nHouseholds per region-wave (representativeness check):\n")
print(summary(region_wave$n_hh))
cat("Smallest region-wave cells (potential noise):\n")
print(as.data.frame(region_wave %>% arrange(n_hh) %>%
        dplyr::select(region_name_std, wave, n_hh) %>% head(5)), row.names = FALSE)

cat("\nWeighted defensive_share_mean by wave (national, peso-weighted across regions by n):\n")
print(as.data.frame(region_wave %>% group_by(wave) %>%
        summarise(mean_def = round(weighted.mean(defensive_share_mean, n_hh), 4),
                  mean_eq  = round(weighted.mean(equity_participation_rate, n_hh), 4),
                  .groups = "drop")), row.names = FALSE)

## ---- save --------------------------------------------------------------------
saveRDS(region_wave, file.path("data", "clean", "region_wave_aggregates.rds"))
readr::write_csv(region_wave, file.path("data", "clean", "region_wave_aggregates.csv"))

cat("\n5-row sample:\n")
print(as.data.frame(head(region_wave %>%
  dplyr::select(region_name_std, nuts2, wave, defensive_share_mean,
                equity_participation_rate, n_hh), 5)), row.names = FALSE)
cat("\nSaved region_wave_aggregates (.rds/.csv).\n")
