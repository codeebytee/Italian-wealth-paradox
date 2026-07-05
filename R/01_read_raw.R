# =============================================================================
# 01_read_raw.R
# Italian Defensive Wealth & Regional Productivity
# -----------------------------------------------------------------------------
# Phase B — Read raw data and INSPECT (do not clean yet).
#
# Goals:
#   * Read each SHIW .dta with haven; print names() + nrow().
#   * Print value/variable labels for ricf$af1..af4 to CONFIRM the asset mapping
#     before any downstream script hardcodes it (CLAUDE.md Hard Rule #5).
#   * Read the three ISTAT / BdI files with the correct delimiters/encoding.
#   * Print unique REF_AREA / Localizzazione values + year/date ranges.
#   * Cache every raw object as .rds in data/clean/raw_rds/ for fast reloads.
#
# Nothing here modifies the originals in data/raw/ (read-only).
# =============================================================================

source("R/00_setup.R")

raw_rds <- file.path("data", "clean", "raw_rds")

## helper: print a labelled header
hdr <- function(txt) cat("\n", strrep("=", 78), "\n== ", txt, "\n", strrep("=", 78), "\n", sep = "")

## helper: pull the variable label haven stores in attr(x, "label")
var_label <- function(x) {
  lbl <- attr(x, "label")
  if (is.null(lbl)) NA_character_ else lbl
}

# -----------------------------------------------------------------------------
# 1. SHIW Stata files
# -----------------------------------------------------------------------------
shiw_files <- c(
  ricf = "ricf.dta",  # household financial/real balance sheet
  fami = "fami.dta",  # household demographics + balance-sheet items
  rfam = "rfam.dta",  # household income
  imma = "imma.dta",  # property-level real estate
  comp = "comp.dta",  # person-level (region code lives here)
  peso = "peso.dta"   # sampling weights
)

shiw_raw <- list()
for (nm in names(shiw_files)) {
  fp <- file.path("data", "raw", "STATA", shiw_files[[nm]])
  hdr(paste0("SHIW: ", shiw_files[[nm]]))
  df <- haven::read_dta(fp)
  shiw_raw[[nm]] <- df
  cat("nrow:", nrow(df), " ncol:", ncol(df), "\n")
  cat("names():\n"); print(names(df))
  if ("anno" %in% names(df)) {
    cat("unique(anno):\n"); print(sort(unique(df$anno)))
  }
  saveRDS(df, file.path(raw_rds, paste0(nm, ".rds")))
}

# -----------------------------------------------------------------------------
# 1b. CONFIRM the af1..af4 asset mapping (the key Phase-B deliverable)
#     Print the haven variable label for af, af1..af4, plus w, ar, pf, and any
#     other af* columns that actually exist in ricf.
# -----------------------------------------------------------------------------
hdr("ricf asset-component LABELS (confirm af1..af4 mapping)")
ricf <- shiw_raw[["ricf"]]
af_like <- grep("^af", names(ricf), value = TRUE)            # af, af1, af2, ...
key_vars <- unique(c("w", "ar", "af", af_like, "pf"))
key_vars <- key_vars[key_vars %in% names(ricf)]
label_tbl <- data.frame(
  variable = key_vars,
  label    = vapply(key_vars, function(v) var_label(ricf[[v]]), character(1)),
  stringsAsFactors = FALSE
)
print(label_tbl, right = FALSE)

# Also dump ALL variable labels in ricf so we don't miss a better-named field.
hdr("ricf — ALL variable labels")
all_ricf <- data.frame(
  variable = names(ricf),
  label    = vapply(names(ricf), function(v) var_label(ricf[[v]]), character(1)),
  stringsAsFactors = FALSE
)
print(all_ricf, right = FALSE)

# Dump fami labels too (financial-literacy proxy / demographics live here).
hdr("fami — ALL variable labels")
fami <- shiw_raw[["fami"]]
all_fami <- data.frame(
  variable = names(fami),
  label    = vapply(names(fami), function(v) var_label(fami[[v]]), character(1)),
  stringsAsFactors = FALSE
)
print(all_fami, right = FALSE)

# imma + comp labels (real estate aggregation + region code).
for (nm in c("imma", "comp", "rfam", "peso")) {
  hdr(paste0(nm, " — ALL variable labels"))
  d <- shiw_raw[[nm]]
  print(data.frame(
    variable = names(d),
    label    = vapply(names(d), function(v) var_label(d[[v]]), character(1)),
    stringsAsFactors = FALSE
  ), right = FALSE)
}

# -----------------------------------------------------------------------------
# 2. ISTAT regional GVA (comma-sep, UTF-8 BOM; readr strips BOM)
# -----------------------------------------------------------------------------
hdr("ISTAT GVA: gva_regional.csv")
# NB: the ISTAT export has a malformed header field (an unescaped double-quote in
# the Italian 'Stato dell"osservazione' column) that breaks readr's quote parser
# and collapses the file into one wide row. We disable quoting (quote = "") so the
# columns parse correctly. The descriptive trailing columns contain commas and so
# split into extra fields, but every column we need (REF_AREA, TIME_PERIOD,
# Osservazione, and the four filter columns) sits BEFORE them and aligns correctly.
gva <- readr::read_delim(file.path("data", "raw", "gva_regional.csv"),
                         delim = ",", quote = "", name_repair = "minimal",
                         show_col_types = FALSE)
cat("nrow:", nrow(gva), " ncol:", ncol(gva), "\n")
cat("names():\n"); print(names(gva))
if ("REF_AREA" %in% names(gva)) { cat("unique(REF_AREA):\n"); print(sort(unique(gva$REF_AREA))) }
if ("TIME_PERIOD" %in% names(gva)) { cat("year range:", paste(range(gva$TIME_PERIOD), collapse = " - "), "\n") }
# show the filter-relevant columns' distinct values if present
for (fc in c("BRKDW_INDUSTRY_NACE_REV2", "DATA_TYPE_AGGR", "PRICE", "VALUATION")) {
  if (fc %in% names(gva)) { cat(fc, "=>"); print(unique(gva[[fc]])) }
}
saveRDS(gva, file.path(raw_rds, "gva.rds"))

# -----------------------------------------------------------------------------
# 3. ISTAT regional employment
# -----------------------------------------------------------------------------
hdr("ISTAT employment: employment_regional.csv")
# Same malformed-quote issue as the GVA file -> read with quote = "".
emp <- readr::read_delim(file.path("data", "raw", "employment_regional.csv"),
                         delim = ",", quote = "", name_repair = "minimal",
                         show_col_types = FALSE)
cat("nrow:", nrow(emp), " ncol:", ncol(emp), "\n")
cat("names():\n"); print(names(emp))
if ("REF_AREA" %in% names(emp)) { cat("unique(REF_AREA):\n"); print(sort(unique(emp$REF_AREA))) }
if ("TIME_PERIOD" %in% names(emp)) { cat("year range:", paste(range(emp$TIME_PERIOD), collapse = " - "), "\n") }
if ("DATA_TYPE_AGGR" %in% names(emp)) { cat("DATA_TYPE_AGGR =>"); print(unique(emp$DATA_TYPE_AGGR)) }
saveRDS(emp, file.path(raw_rds, "emp.rds"))

# -----------------------------------------------------------------------------
# 4. Bank of Italy regional loans (semicolon-sep)
# -----------------------------------------------------------------------------
hdr("BdI loans: bdi_loans_regional.csv")
bdi <- readr::read_delim(file.path("data", "raw", "bdi_loans_regional.csv"),
                         delim = ";", show_col_types = FALSE)
cat("nrow:", nrow(bdi), " ncol:", ncol(bdi), "\n")
cat("names():\n"); print(names(bdi))
loc_col <- grep("Localizzazione", names(bdi), value = TRUE)[1]
date_col <- grep("Data dell", names(bdi), value = TRUE)[1]
cat("Localizzazione column detected as:", loc_col, "\n")
cat("unique(Localizzazione) [", length(unique(bdi[[loc_col]])), "values ]:\n")
print(sort(unique(bdi[[loc_col]])))
if (!is.na(date_col)) {
  cat("Date column:", date_col, "  distinct dates:", length(unique(bdi[[date_col]])), "\n")
  cat("date sample (head):\n"); print(head(sort(unique(bdi[[date_col]])), 4))
  cat("date sample (tail):\n"); print(tail(sort(unique(bdi[[date_col]])), 4))
}
for (fc in c("Settore", "Attivita economica")) {
  hit <- grep(fc, names(bdi), value = TRUE)
  if (length(hit)) { cat(hit[1], "distinct:", length(unique(bdi[[hit[1]]])), "\n") }
}
saveRDS(bdi, file.path(raw_rds, "bdi.rds"))

hdr("Phase B read complete — raw .rds cached to data/clean/raw_rds/")
cat("Files cached:\n"); print(list.files(raw_rds))
