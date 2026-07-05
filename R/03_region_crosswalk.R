# =============================================================================
# 03_region_crosswalk.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase C (part 2) - Build the region crosswalk and the regional productivity
# panel, then attach region identifiers to the clean SHIW data.
#
# Three naming schemes reconciled (CLAUDE.md section 6.5):
#   SHIW  ireg 1..20  ->  NUTS-2 code  ->  region_name_std  ->  BdI Italian name
#
# The SHIW ireg ordering is the official ISTAT region code (1=Piemonte ...
# 20=Sardegna). The NUTS-2 codes are taken to MATCH the exact REF_AREA values
# present in gva_regional.csv (an ISTAT export using the ITC/ITD/ITE/ITF/ITG
# scheme, with ITDA = Trentino-Alto Adige region total). Verified below as a
# blocking check: every ireg, every ISTAT REF_AREA, and every BdI region name
# (after dropping macro-areas) must map to exactly one NUTS-2 code.
#
# NB: dplyr::select / dplyr::filter are namespace-qualified because later-loaded
# modelling packages (MASS, caret, ...) mask these generics.
# =============================================================================

source("R/00_setup.R")

raw_rds <- file.path("data", "clean", "raw_rds")
num     <- function(x) as.numeric(x)

# The BdI name for Valle d'Aosta is bilingual ("Valle d'Aosta/Vallee d'Aoste"
# with an accented 'e'). Build it from a code-point so this source file stays
# pure ASCII and cannot be corrupted by editor/shell re-encoding; it is matched
# byte-for-byte against the BdI data in the blocking check below.
vda_bdi <- paste0("Valle d'Aosta/Vall", intToUtf8(0xE9), "e d'Aoste")

## ---- 1. The master crosswalk (20 rows) --------------------------------------
region_crosswalk <- tibble::tribble(
  ~ireg, ~nuts2,  ~region_name_std,        ~bdi_name,
  1L,    "ITC1",  "Piemonte",              "Piemonte",
  2L,    "ITC2",  "Valle d'Aosta",         vda_bdi,
  3L,    "ITC4",  "Lombardia",             "Lombardia",
  4L,    "ITDA",  "Trentino-Alto Adige",   "Trentino-Alto Adige",
  5L,    "ITD3",  "Veneto",                "Veneto",
  6L,    "ITD4",  "Friuli-Venezia Giulia", "Friuli Venezia Giulia",
  7L,    "ITC3",  "Liguria",               "Liguria",
  8L,    "ITD5",  "Emilia-Romagna",        "Emilia Romagna",
  9L,    "ITE1",  "Toscana",               "Toscana",
  10L,   "ITE2",  "Umbria",                "Umbria",
  11L,   "ITE3",  "Marche",                "Marche",
  12L,   "ITE4",  "Lazio",                 "Lazio",
  13L,   "ITF1",  "Abruzzo",               "Abruzzo",
  14L,   "ITF2",  "Molise",                "Molise",
  15L,   "ITF3",  "Campania",              "Campania",
  16L,   "ITF4",  "Puglia",                "Puglia",
  17L,   "ITF5",  "Basilicata",            "Basilicata",
  18L,   "ITF6",  "Calabria",              "Calabria",
  19L,   "ITG1",  "Sicilia",               "Sicilia",
  20L,   "ITG2",  "Sardegna",              "Sardegna"
) %>% mutate(istat_nuts_code = nuts2)

## ---- 2. BLOCKING verification of the crosswalk ------------------------------
macro_areas <- c("Italia", "Italia centrale", "Italia insulare",
                 "Italia meridionale", "Italia nord-occidentale",
                 "Italia nord-orientale")

# (a) SHIW ireg coverage
shiw_ireg <- sort(unique(num(readRDS(file.path(raw_rds, "comp.rds"))$ireg)))
miss_ireg <- setdiff(shiw_ireg, region_crosswalk$ireg)

# (b) ISTAT REF_AREA coverage (GVA file)
gva_raw   <- readRDS(file.path(raw_rds, "gva.rds"))
istat_ref <- sort(unique(gva_raw$REF_AREA))
miss_ref  <- setdiff(istat_ref, region_crosswalk$nuts2)

# (c) BdI names coverage (after dropping macro-areas)
bdi_raw   <- readRDS(file.path(raw_rds, "bdi.rds"))
loc_col   <- grep("Localizzazione", names(bdi_raw), value = TRUE)[1]
bdi_names <- setdiff(sort(unique(bdi_raw[[loc_col]])), macro_areas)
miss_bdi  <- setdiff(bdi_names, region_crosswalk$bdi_name)

cat("=== Crosswalk verification (all must be empty) ===\n")
cat("SHIW ireg unmatched :", if (length(miss_ireg)) paste(miss_ireg, collapse=", ") else "(none)", "\n")
cat("ISTAT REF_AREA unmatched:", if (length(miss_ref)) paste(miss_ref, collapse=", ") else "(none)", "\n")
cat("BdI name unmatched  :", if (length(miss_bdi)) paste(miss_bdi, collapse=", ") else "(none)", "\n")
if (length(miss_ireg) || length(miss_ref) || length(miss_bdi)) {
  stop("Crosswalk verification FAILED - unmatched region keys (see above).")
}
# uniqueness: each key appears once
stopifnot(!any(duplicated(region_crosswalk$nuts2)),
          !any(duplicated(region_crosswalk$ireg)),
          !any(duplicated(region_crosswalk$bdi_name)),
          nrow(region_crosswalk) == 20)
cat("Crosswalk OK: 20 regions, 1:1:1 across all three schemes.\n\n")

readr::write_csv(region_crosswalk, file.path("data", "clean", "region_crosswalk.csv"))

## ---- 3. Attach region identifiers to clean SHIW -----------------------------
shiw_clean <- readRDS(file.path("data", "clean", "shiw_clean.rds")) %>%
  left_join(region_crosswalk %>% dplyr::select(ireg, nuts2, region_name_std),
            by = "ireg")
stopifnot(sum(is.na(shiw_clean$nuts2)) == 0)
saveRDS(shiw_clean, file.path("data", "clean", "shiw_clean.rds"))
readr::write_csv(shiw_clean, file.path("data", "clean", "shiw_clean.csv"))

## ---- 4. ISTAT productivity panel --------------------------------------------
# GVA: total economy, chained 2020 prices (filters per CLAUDE.md section 6.2).
gva <- gva_raw %>%
  dplyr::filter(BRKDW_INDUSTRY_NACE_REV2 == "_T", DATA_TYPE_AGGR == "B1G_B_W2_S1",
                PRICE == "B", VALUATION == "L_2020") %>%
  transmute(nuts2 = REF_AREA, year = as.integer(TIME_PERIOD),
            gva_mln_eur = num(Osservazione))            # millions of EUR

# Employment: full-time-equivalent labour units, total economy (section 6.3).
emp_raw <- readRDS(file.path(raw_rds, "emp.rds"))
emp <- emp_raw %>%
  dplyr::filter(DATA_TYPE_AGGR == "FT") %>%
  transmute(nuts2 = REF_AREA, year = as.integer(TIME_PERIOD),
            emp_k_units = num(Osservazione))            # thousands of labour units

# Productivity = GVA / employment, in EUR per worker:
#   (gva_mln_eur * 1e6) / (emp_k_units * 1e3) = gva_mln_eur / emp_k_units * 1000
prod_panel <- gva %>%
  inner_join(emp, by = c("nuts2", "year")) %>%
  mutate(labour_productivity = (gva_mln_eur * 1e6) / (emp_k_units * 1e3),
         log_labour_productivity = log(labour_productivity))

## ---- 5. Bank of Italy firm loans (annual, year-end, summed over ATECO) -------
val_col  <- grep("Valore", names(bdi_raw), value = TRUE)[1]
date_col <- grep("Data dell", names(bdi_raw), value = TRUE)[1]

bdi <- bdi_raw %>%
  rename(loc = !!loc_col, dt = !!date_col, valore = !!val_col) %>%
  dplyr::filter(!loc %in% macro_areas) %>%                # keep 20 regions only
  mutate(
    valore = num(gsub(",", ".", as.character(valore))),   # robust numeric parse
    date   = as.Date(dt, format = "%d/%m/%Y"),
    year   = as.integer(format(date, "%Y")),
    month  = as.integer(format(date, "%m"))
  )

# Sum the 32 ATECO sectors -> total firm loans per region-date, then annualise:
# prefer the 31/12 year-end value; fall back to the annual mean if 31/12 absent.
loans_date <- bdi %>%
  group_by(loc, date, year, month) %>%
  summarise(loans_tot = sum(valore, na.rm = TRUE), .groups = "drop")

loans_annual <- loans_date %>%
  group_by(loc, year) %>%
  summarise(
    firm_loans   = if (any(month == 12)) loans_tot[month == 12][1] else mean(loans_tot),
    used_yearend = any(month == 12),
    .groups = "drop"
  ) %>%
  left_join(region_crosswalk %>% dplyr::select(bdi_name, nuts2),
            by = c("loc" = "bdi_name"))
stopifnot(sum(is.na(loans_annual$nuts2)) == 0)

## ---- 6. Assemble panel_productivity -----------------------------------------
# loan_intensity = firm loans / GVA (bank-dependence). Units: Valore is in
# thousands of EUR, GVA in millions of EUR -> firm_loans*1e3 / (gva*1e6).
panel_productivity <- prod_panel %>%
  left_join(loans_annual %>% dplyr::select(nuts2, year, firm_loans, used_yearend),
            by = c("nuts2", "year")) %>%
  left_join(region_crosswalk %>% dplyr::select(nuts2, region_name_std),
            by = "nuts2") %>%
  mutate(
    loan_intensity     = (firm_loans * 1e3) / (gva_mln_eur * 1e6),
    log_loan_intensity = ifelse(!is.na(loan_intensity) & loan_intensity > 0,
                                log(loan_intensity), NA_real_)
  ) %>%
  dplyr::select(region_name_std, nuts2, year,
                gva_mln_eur, emp_k_units, labour_productivity, log_labour_productivity,
                firm_loans, loan_intensity, log_loan_intensity, used_yearend) %>%
  arrange(nuts2, year)

saveRDS(panel_productivity, file.path("data", "clean", "panel_productivity.rds"))
readr::write_csv(panel_productivity, file.path("data", "clean", "panel_productivity.csv"))

## ---- 7. Console summary for Checkpoint C -------------------------------------
cat("=== panel_productivity ===\n")
cat("rows:", nrow(panel_productivity), " | regions:", length(unique(panel_productivity$nuts2)),
    " | years:", paste(range(panel_productivity$year), collapse="-"), "\n")
cat("rows with firm_loans present:", sum(!is.na(panel_productivity$firm_loans)),
    " | year-end used:", sum(panel_productivity$used_yearend, na.rm=TRUE), "\n")
cat("log_labour_productivity summary:\n"); print(round(summary(panel_productivity$log_labour_productivity),3))
cat("log_loan_intensity summary:\n"); print(round(summary(panel_productivity$log_loan_intensity),3))
cat("\n5-row sample:\n"); print(as.data.frame(head(panel_productivity, 5)))
cat("\nSHIW clean now carries nuts2/region_name_std; 5-row sample:\n")
print(as.data.frame(head(shiw_clean %>% dplyr::select(nquest, anno, ireg, nuts2, region_name_std,
                                                      holds_risky, defensive_share), 5)))
