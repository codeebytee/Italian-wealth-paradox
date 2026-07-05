# =============================================================================
# 04_eda.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase D - Exploratory analysis (CLAUDE.md section 7 EDA spec).
# All figures -> output/figures/ ; all tables -> output/tables/ (.csv).
#
# HEADLINE finding (per human direction at Checkpoint C): the distribution of
# defensive_share has a huge mass point at 1.0 - >75% of Italian households hold
# ZERO productive/risk-bearing assets. This single descriptive fact is the
# project's central result and is produced first and most prominently.
#
# peso weights are used for every population-representative statistic.
# =============================================================================

source("R/00_setup.R")
set.seed(42)

fig_dir <- file.path("output", "figures")
tab_dir <- file.path("output", "tables")

dat <- readRDS(file.path("data", "clean", "shiw_clean.rds"))

## ---- helpers ----------------------------------------------------------------
wmean <- function(x, w) sum(w * x, na.rm = TRUE) / sum(w[!is.na(x)], na.rm = TRUE)
wsd   <- function(x, w) {
  m  <- wmean(x, w); ok <- !is.na(x)
  sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok]))
}
# weighted quantiles (for population-representative wealth deciles)
wtd_quantile <- function(x, w, probs) {
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  approx(cw, x, probs, ties = "ordered", rule = 2)$y
}

## ---- derived grouping variables ---------------------------------------------
macro_map <- c(ITC = "Nord-Ovest", ITD = "Nord-Est", ITE = "Centro",
               ITF = "Sud", ITG = "Isole")
educ_lab <- c("1" = "None", "2" = "Elementary", "3" = "Middle",
              "4" = "High sch.", "5" = "Degree", "6" = "Postgrad")

dat <- dat %>%
  mutate(
    macro_area = factor(macro_map[substr(nuts2, 1, 3)],
                        levels = c("Nord-Ovest","Nord-Est","Centro","Sud","Isole")),
    educ_lbl   = factor(educ_lab[as.character(educ_head)], levels = educ_lab),
    fully_defensive = as.integer(defensive_share >= 1 - 1e-9)
  )

# population-representative wealth deciles (weighted breaks on net wealth)
brk <- unique(wtd_quantile(dat$w, dat$peso, seq(0, 1, 0.1)))
dat <- dat %>%
  mutate(wealth_decile = cut(w, breaks = brk, include.lowest = TRUE,
                             labels = seq_len(length(brk) - 1)))

theme_set(theme_minimal(base_size = 12))
ggs <- function(name, p, w = 7, h = 4.5)
  ggsave(file.path(fig_dir, name), p, width = w, height = h, dpi = 150)

# =============================================================================
# 0. HEADLINE: the mass point at defensive_share = 1.0
# =============================================================================
share_full   <- wmean(dat$fully_defensive, dat$peso)
share_full_u <- mean(dat$fully_defensive)
readr::write_csv(
  tibble(metric = c("weighted_share_fully_defensive",
                    "unweighted_share_fully_defensive",
                    "weighted_mean_defensive_share",
                    "weighted_holds_risky_rate"),
         value  = c(share_full, share_full_u,
                    wmean(dat$defensive_share, dat$peso),
                    wmean(dat$holds_risky, dat$peso))),
  file.path(tab_dir, "eda_headline_masspoint.csv"))

p_head <- ggplot(dat, aes(defensive_share, weight = peso)) +
  geom_histogram(aes(y = after_stat(width * density)), binwidth = 0.05,
                 boundary = 0, fill = "grey75", colour = "white") +
  annotate("label", x = 0.62, y = share_full * 0.9,
           label = sprintf("%.0f%% of households are\nFULLY defensive (share = 1.0)\nno productive assets at all",
                           100 * share_full),
           hjust = 1, size = 3.6, fill = "white") +
  scale_y_continuous(labels = scales::percent) +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Italian households are overwhelmingly defensive",
       subtitle = "Weighted distribution of defensive_share (waves 2016/2020/2022)",
       x = "Defensive share of (real estate + financial) assets",
       y = "Share of households (peso-weighted)")
ggs("fig_headline_defensive_masspoint.png", p_head)

# =============================================================================
# 1. Summary statistics table (peso-weighted): N, Mean, SD, Min, Max
# =============================================================================
sum_vars <- c("defensive_share","holds_risky","log_net_wealth","log_income",
              "age_head","n_members","employed_head","female_head","w","y")
educ_num <- as.numeric(as.character(dat$educ_head))
summary_tbl <- bind_rows(lapply(sum_vars, function(v) {
  x <- dat[[v]]
  tibble(variable = v, N = sum(!is.na(x)),
         Wtd_Mean = wmean(x, dat$peso), Wtd_SD = wsd(x, dat$peso),
         Min = min(x, na.rm = TRUE), Max = max(x, na.rm = TRUE))
})) %>%
  bind_rows(tibble(variable = "educ_head(1-6)", N = sum(!is.na(educ_num)),
                   Wtd_Mean = wmean(educ_num, dat$peso), Wtd_SD = wsd(educ_num, dat$peso),
                   Min = min(educ_num), Max = max(educ_num))) %>%
  mutate(across(c(Wtd_Mean, Wtd_SD, Min, Max), ~round(., 3)))
readr::write_csv(summary_tbl, file.path(tab_dir, "eda_summary_stats.csv"))

# =============================================================================
# 2. Conditional density of defensive_share by holds_risky
# =============================================================================
p_dens <- ggplot(dat, aes(defensive_share, weight = peso,
                          fill = factor(holds_risky, labels = c("No risky (0)","Holds risky (1)")))) +
  geom_density(alpha = 0.5, adjust = 1.2) +
  scale_fill_manual(values = c("grey60","steelblue"), name = NULL) +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Defensive share by whether the household holds any risky asset",
       x = "Defensive share", y = "Density (peso-weighted)") +
  theme(legend.position = "top")
ggs("fig_density_defshare_by_risky.png", p_dens)

# =============================================================================
# 3. Correlogram of numeric predictors (+ outcomes)
# =============================================================================
num_df <- dat %>% transmute(
  defensive_share, holds_risky,
  log_net_wealth, log_income, age_head, n_members,
  educ = educ_num, employed_head, female_head)
cmat <- cor(num_df, use = "pairwise.complete.obs")
cdf <- as.data.frame(as.table(cmat))
names(cdf) <- c("V1", "V2", "r")
p_corr <- ggplot(cdf, aes(V1, V2, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.8) +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Correlogram of numeric predictors and outcomes", x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggs("fig_correlogram.png", p_corr, w = 7, h = 6)

# =============================================================================
# 4. Boxplots of defensive_share by education / macro-area / wealth decile
# =============================================================================
box_base <- function(xvar, xlab) {
  ggplot(dat, aes(.data[[xvar]], defensive_share)) +
    geom_boxplot(outlier.size = 0.4, fill = "grey85") +
    scale_y_continuous(labels = scales::percent) +
    labs(x = xlab, y = "Defensive share")
}
ggs("fig_box_defshare_by_educ.png",
    box_base("educ_lbl", "Education of head") +
      ggtitle("Defensive share by education"))
ggs("fig_box_defshare_by_macroarea.png",
    box_base("macro_area", "Macro-area") +
      ggtitle("Defensive share by macro-area"))
ggs("fig_box_defshare_by_wealthdecile.png",
    box_base("wealth_decile", "Net-wealth decile (weighted)") +
      ggtitle("Defensive share by net-wealth decile"))

# =============================================================================
# 5. Bar charts: share holding equity (holds_risky) by wealth decile & by wave
# =============================================================================
eq_dec <- dat %>% group_by(wealth_decile) %>%
  summarise(equity_rate = wmean(holds_risky, peso), n = n(), .groups = "drop")
readr::write_csv(eq_dec, file.path(tab_dir, "eda_equity_by_wealth_decile.csv"))
p_bar_dec <- ggplot(eq_dec, aes(wealth_decile, equity_rate)) +
  geom_col(fill = "steelblue") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Equity participation rises steeply with wealth",
       subtitle = "Share of households holding any risky asset, by net-wealth decile",
       x = "Net-wealth decile (weighted)", y = "Holds risky asset (peso-weighted)")
ggs("fig_bar_equity_by_wealthdecile.png", p_bar_dec)

eq_wave <- dat %>% group_by(wave) %>%
  summarise(equity_rate = wmean(holds_risky, peso),
            mean_defensive = wmean(defensive_share, peso), n = n(), .groups = "drop")
readr::write_csv(eq_wave, file.path(tab_dir, "eda_equity_by_wave.csv"))
p_bar_wave <- ggplot(eq_wave, aes(wave, equity_rate)) +
  geom_col(fill = "darkorange") +
  geom_text(aes(label = scales::percent(equity_rate, accuracy = 0.1)), vjust = -0.4, size = 3.5) +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .12))) +
  labs(title = "Equity participation by survey wave",
       x = "SHIW wave", y = "Holds risky asset (peso-weighted)")
ggs("fig_bar_equity_by_wave.png", p_bar_wave)

# =============================================================================
# 6. Console report for Checkpoint D
# =============================================================================
cat("\n================ EDA summary ================\n")
cat(sprintf("Fully defensive (defensive_share = 1.0): %.1f%% weighted (%.1f%% unweighted)\n",
            100*share_full, 100*share_full_u))
cat(sprintf("Weighted mean defensive_share: %.3f | weighted holds_risky: %.3f\n",
            wmean(dat$defensive_share, dat$peso), wmean(dat$holds_risky, dat$peso)))
cat("\nSummary stats table:\n"); print(as.data.frame(summary_tbl), row.names = FALSE)
cat("\nEquity participation by wealth decile:\n"); print(as.data.frame(eq_dec), row.names = FALSE)
cat("\nEquity participation by wave:\n"); print(as.data.frame(eq_wave), row.names = FALSE)
cat("\nFigures written to output/figures/:\n"); print(list.files(fig_dir, pattern="\\.png$"))
cat("Tables written to output/tables/:\n"); print(list.files(tab_dir, pattern="\\.csv$"))
