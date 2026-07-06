# ==============================================================================
# 01_ingest.R
# Read the (new) released results spreadsheet and reshape into tidy tibbles for
# the five paper figures.
#
# NB: This is a full rewrite for the 2026-07-02 extract ("new version of truth").
# The new file is structurally different from the old one:
#   - 10 sheets (was 4); many new columns in the core sheets
#   - frailty and polypharmacy moved into their OWN sheets, laid out as four
#     stacked blocks with percentile bounds (not the old {var}_{group} shape)
#
# Rather than ingest all ~200 columns of the core sheets (most unused by the 5
# figures), we pull only what the figures need. This keeps the pipeline lean and
# side-steps the forest of duplicated iqr25/iqr75/90th/mean/sd headers.
#
# Inputs (place the extract in data/ and update `data_file` if the date changes):
#   data/20260702_prevalent_incident_results_hc_and_nh.xlsx
#
# Outputs:
#   data/dat_long.csv    core rates, long:
#                        care_type, case_type, year, year_label, variable, group, value
#   data/dat_bounds.csv  frailty + polypharmacy percentiles, one row per
#                        measure x care x case x period:
#                        measure, care_type, case_type, window_label, index_year,
#                        p05, p25, p50, p75, p95, pop, pct_ge5
#                        (p05/p25/p50/p75/p95 = the 5th/25th/median/75th/95th
#                        percentile of HFRS score or ATC3 drug count.)
#                        index_year = the 1 April index date the 12-month lookback
#                        window characterises. incident -> window START year (sits
#                        under the incident counts); prevalent -> window END year
#                        (the 1 April cohort the lookback describes).
#   data/dat_hours.csv   home-help hours, personal home care only, one row per
#                        case x index_year: median_hours (from core htjtim_all),
#                        intensity bands (low/med/high), and recording status kept
#                        as separate shares: recorded / nodecision (0,888) /
#                        miss999 (999) / unknown. DIAGNOSTIC ONLY - hours are
#                        excluded from the paper (2017/18 recording break).
#
# Figure -> data map:
#   Fig 1 (counts + %)          -> dat_long: variable %in% c("n","p"), group "all"
#   Fig 2 (age composition, %)  -> dat_long: variable "n", group 70-79/80-89/90+
#                                  (shares computed in fig02: n_ageband / n_all)
#   Fig 3 (dementia, %)         -> dat_long: variable "p_dementia"
#   Fig 4 (frailty ribbons)     -> dat_bounds: measure "frailty"
#   Fig 5 (polypharmacy ribbons)-> dat_bounds: measure "polypharmacy"
#   [diagnostic] hours recording -> dat_hours (excluded from paper; 2017/18 break)
# ==============================================================================

library(tidyverse)
library(readxl)

data_file <- "data/20260702_prevalent_incident_results_hc_and_nh.xlsx"


# ==============================================================================
# PART A. Core rates  ->  dat_long
# ==============================================================================

sheet_meta <- tribble(
  ~sheet_name,           ~care_type,  ~case_type,
  "personal_prevalent",  "personal",  "prevalent",
  "personal_incident",   "personal",  "incident",
  "nursing_prevalent",   "nursing",   "prevalent",
  "nursing_incident",    "nursing",   "incident"
)

# The only core variables the five figures need.
# (All resolve to their MAIN-table column as first occurrence after dedup.)
needed_vars <- c(
  "n_all", "n_70", "n_80", "n_90",              # Fig 1 (all) + Fig 2 (age bands)
  "p_all",                                      # Fig 1
  "htjtim_all",                                 # Fig 6 (median home-help hours; personal only)
  "p_dementia_all",                             # Fig 3 (overall)
  "p_dementia_70", "p_dementia_80", "p_dementia_90",  # Fig 3 (by age)
  "dementia_70", "dementia_80", "dementia_90"   # dementia counts (context)
)

read_core <- function(sheet_name, care_type, case_type, path) {

  raw <- read_excel(path, sheet = sheet_name)   # default .name_repair = "unique"

  # --- De-duplicate headers ---------------------------------------------------
  # When readxl meets duplicate column names it suffixes BOTH occurrences with
  # "...N" (N = column position), e.g. n_all...8 and n_all...186. The new file
  # has many legitimate duplicates (iqr25/iqr75/90th/mean/sd repeat per stat
  # block) AND the incident sheets carry an appended prevalent-comparison table
  # on the right. Strip the suffixes, then keep the FIRST occurrence of each
  # base name (= the main table) and drop blank-named columns.
  col_names  <- names(raw)
  base_names <- str_remove(col_names, "\\.\\.\\.\\d+$")
  keep       <- !duplicated(base_names) & nchar(base_names) > 0
  raw        <- raw[, keep]
  names(raw) <- base_names[keep]

  # --- Keep only real data rows ----------------------------------------------
  # Incident sheets have trailing note rows (free text in the year cell) and
  # some blank rows; restrict to rows whose year starts with 4 digits.
  raw <- raw %>%
    filter(str_detect(as.character(year), "^\\d{4}"))

  # --- Clean year -------------------------------------------------------------
  # Prevalent: year is 2013..2022. Incident: year is "2013/2014" etc.
  raw <- raw %>%
    mutate(
      year_label = as.character(year),
      year       = as.integer(str_extract(as.character(year), "^\\d{4}"))
    )

  # --- Select needed measures, coerce numeric, pivot long ---------------------
  present <- intersect(needed_vars, names(raw))

  long <- raw %>%
    select(year, year_label, all_of(present)) %>%
    mutate(across(all_of(present), ~ suppressWarnings(as.numeric(.x)))) %>%
    pivot_longer(all_of(present), names_to = "col_name", values_to = "value") %>%
    mutate(
      group    = str_extract(col_name, "(?<=_)[^_]+$"),   # last _segment
      variable = str_remove(col_name, "_[^_]+$")          # everything before it
    ) %>%
    select(-col_name) %>%
    mutate(
      group = recode(group,
                     "all" = "all", "m" = "male", "f" = "female",
                     "70" = "70-79", "80" = "80-89", "90" = "90+"),
      care_type = care_type,
      case_type = case_type,
      .before = 1
    )

  long
}

dat_long <- pmap_dfr(sheet_meta, read_core, path = data_file)


# ==============================================================================
# PART B. Frailty & polypharmacy percentiles  ->  dat_bounds
# ==============================================================================
# Each sheet holds four stacked blocks. Layout per block:
#   row L    : block label ("Incident home care", ...)
#   row L+2  : header (year, 25_lb, 25_ub, 50_lb, 50_ub, 75_lb, 75_ub,
#                      95_lb, 95_ub, band1..4, <count cols>, pop, [% frail])
#   rows L+3 : L+11  data (9 years, "2013/2014" .. "2021/2022")
#
# Interpretation (confirmed against the band1..4 widths, which are labelled
# "5-25", "25-50", "50-75", "75-95"): the columns are cumulative percentile
# VALUES. 25_ub = P25, 50_ub = P50 (median), 75_ub = P75, 95_ub = P95, and
# 25_lb = P5 (the lower bound of the 5-25 band). We take those five; the other
# _lb columns just repeat the preceding percentile, and band1..4 are the widths.
#
# We locate blocks by scanning column A for the labels (robust to row shifts).

bounds_blocks <- tribble(
  ~label,                     ~case_type,   ~care_type,
  "Incident home care",       "incident",   "personal",
  "Incident nursing home",    "incident",   "nursing",
  "Prevalent home care",      "prevalent",  "personal",
  "Prevalent nursing home",   "prevalent",  "nursing"
)

read_bounds_sheet <- function(path, sheet, measure) {

  m    <- read_excel(path, sheet = sheet, col_names = FALSE)  # names ...1, ...2
  colA <- as.character(m[[1]])

  pmap_dfr(bounds_blocks, function(label, case_type, care_type) {

    start <- which(colA == label)
    if (length(start) != 1) {
      warning("Block '", label, "' not found (or duplicated) in ", sheet)
      return(tibble())
    }

    hdr  <- as.character(unlist(m[start + 2, ]))
    ci   <- function(name) match(name, hdr)                  # column position
    rows <- (start + 3):(start + 11)

    # % frail column exists in the frailty sheet only ("% frail (>=5)").
    pct_col <- which(str_detect(hdr, "^%\\s"))

    tibble(
      measure    = measure,
      care_type  = care_type,
      case_type  = case_type,
      year_label = as.character(m[[1]][rows]),
      p05 = as.numeric(m[[ci("25_lb")]][rows]),
      p25 = as.numeric(m[[ci("25_ub")]][rows]),
      p50 = as.numeric(m[[ci("50_ub")]][rows]),
      p75 = as.numeric(m[[ci("75_ub")]][rows]),
      p95 = as.numeric(m[[ci("95_ub")]][rows]),
      pop = as.numeric(m[[ci("pop")]][rows]),
      pct_ge5 = if (length(pct_col) == 1) as.numeric(m[[pct_col[1]]][rows]) else NA_real_
    )
  })
}

dat_bounds <- bind_rows(
  read_bounds_sheet(data_file, "frailty",      "frailty"),
  read_bounds_sheet(data_file, "polypharmacy", "polypharmacy")
) %>%
  filter(str_detect(year_label, "^\\d{4}")) %>%
  rename(window_label = year_label) %>%
  mutate(
    # Every block is labelled by its April-March 12-month window ("2013/2014"),
    # for incident AND prevalent. The window characterises a 1 April index date:
    #   incident : the window IS the incidence year -> plot at its START year, to
    #              sit under the incident counts (cf. label_incident_year).
    #   prevalent: the window is the 12 months feeding a 1 April cohort, so it
    #              describes the END year's cross-section (2013/2014 -> 1 Apr 2014).
    # index_year is thus the shared x-coordinate (= 1 April index year) for both.
    start_year = as.integer(str_extract(window_label, "^\\d{4}")),
    end_year   = as.integer(str_extract(window_label, "\\d{4}$")),
    index_year = if_else(case_type == "incident", start_year, end_year)
  ) %>%
  select(measure, care_type, case_type, window_label, index_year,
         p05, p25, p50, p75, p95, pop, pct_ge5)


# ==============================================================================
# PART B2. Home-help hours  ->  dat_hours   (personal home care only)
# ==============================================================================
# Median hours come from the core sheets (htjtim_all, in dat_long). The banded
# distribution + recording completeness come from the 'hours' sheet, which has
# two blocks (incident, then prevalent personal care): label row, header row
# (label+1), data rows (label+2 ...). We collapse to four bands, each expressed
# as a share of ALL recipients. Bands: low = 1-9h + 10-29h, med = 30-99h,
# high = 100+ & full-time (24h). The three NON-valid htjtim codes are kept
# SEPARATE (see the tibble) because they mean different things: 0/888 (no
# home-help decision / zero) is substantive, 999 is genuine missing. Combining
# them hides a 2017/18 recording discontinuity - see the diagnostic figure.
# index_year: prevalent = calendar year; incident = window start year (as fig01)
# so it joins cleanly to the median in dat_long.

read_hours_sheet <- function(path, sheet = "hours") {
  m    <- read_excel(path, sheet = sheet, col_names = FALSE)
  meta <- tribble(
    ~label,                     ~case_type,
    "Incident personal care",   "incident",
    "Prevalent personal care",  "prevalent"
  )
  pmap_dfr(meta, function(label, case_type) {
    # Block labels sit in an inner column of the hours sheet (not column A, as
    # they are on the frailty/poly sheets), so scan every column for the label.
    start <- which(apply(m, 1, function(r) label %in% r))
    if (length(start) != 1) {
      warning("Hours block '", label, "' not found (or duplicated).")
      return(tibble())
    }
    hdr   <- as.character(unlist(m[start + 1, ]))
    ci    <- function(name) match(name, hdr)
    rows  <- (start + 2):min(start + 12, nrow(m))         # bounds each block
    v     <- function(name) suppressWarnings(as.numeric(m[[ci(name)]][rows]))
    tibble(
      care_type  = "personal",
      case_type  = case_type,
      year_label = as.character(m[[1]][rows]),
      pop    = v("pop"),
      n_low  = v("1-9h") + v("10-29h"),
      n_med  = v("30-99h"),
      n_high = v("100+") + v("full time"),
      # Keep the three non-valid htjtim codes SEPARATE - they mean different
      # things and must never be re-combined into one "missing" line:
      n_nodecision = v("none"),      # htjtim 0 or 888: no home-help decision / zero  [substantive]
      n_miss999    = v("missing"),   # htjtim 999: genuine missing                    [data quality]
      n_unknown    = v("unknown")
    ) %>% filter(!is.na(pop))
  })
}

# median hours per recipient (from the core sheets, via dat_long)
med_hours <- dat_long %>%
  filter(variable == "htjtim", group == "all") %>%
  select(care_type, case_type, index_year = year, median_hours = value)

dat_hours <- read_hours_sheet(data_file) %>%
  filter(str_detect(year_label, "^\\d{4}")) %>%
  mutate(
    index_year     = as.integer(str_extract(year_label, "^\\d{4}")),
    n_recorded     = pop - n_nodecision - n_miss999 - n_unknown,  # valid hours value
    pct_recorded   = n_recorded   / pop * 100,
    pct_nodecision = n_nodecision / pop * 100,   # 0/888 (substantive)
    pct_miss999    = n_miss999    / pop * 100,   # 999 (genuine missing)
    pct_unknown    = n_unknown    / pop * 100,
    pct_low  = n_low  / pop * 100,
    pct_med  = n_med  / pop * 100,
    pct_high = n_high / pop * 100
  ) %>%
  left_join(med_hours, by = c("care_type", "case_type", "index_year")) %>%
  select(care_type, case_type, year_label, index_year, pop, median_hours,
         n_low, n_med, n_high, n_recorded, n_nodecision, n_miss999, n_unknown,
         pct_low, pct_med, pct_high,
         pct_recorded, pct_nodecision, pct_miss999, pct_unknown)


# ==============================================================================
# PART C. Validation & known-issue flags
# ==============================================================================

cat("\n--- dat_long ---\n")
cat("Rows:", nrow(dat_long), "\n")
dat_long %>% distinct(care_type, case_type) %>% print()

# (1) Age-composition integrity: n_70 + n_80 + n_90 should equal n_all.
comp_check <- dat_long %>%
  filter(variable == "n") %>%
  pivot_wider(names_from = group, values_from = value) %>%
  mutate(age_sum = `70-79` + `80-89` + `90+`,
         ok = near(age_sum, all))
if (all(comp_check$ok, na.rm = TRUE)) {
  cat("\n[OK] Age bands sum to n_all in every care x case x year (composition safe).\n")
} else {
  cat("\n[CHECK] Age bands do NOT sum to n_all in some rows:\n")
  comp_check %>% filter(!ok) %>% select(care_type, case_type, year, `70-79`, `80-89`, `90+`, all, age_sum) %>% print()
}

# (2) KNOWN ISSUE - incident dementia-by-age block is corrupted in this extract.
#     p_dementia_70/80 read 0 and p_dementia_90 > 1; dementia_70/80 counts are
#     blank. This is a source-sheet problem (age block misaligned), NOT ingest.
#     Overall p_dementia_all IS clean for incident, so Fig 3 incident should use
#     the overall line until Oskar rebuilds that block.
dem_bad <- dat_long %>%
  filter(variable == "p_dementia", group != "all",
         (is.na(value) | value == 0 | value > 1))
if (nrow(dem_bad) > 0) {
  cat("\n[FLAG] Incident dementia-by-age values look wrong (0 or >1) - source-sheet",
      "age block needs fixing before Fig 3 by-age incident panels:\n")
  dem_bad %>% count(care_type, case_type, group) %>% print()
}

cat("\n--- dat_bounds ---\n")
cat("Rows:", nrow(dat_bounds), "\n")

# (3) Percentiles should be monotonic p05 <= p25 <= p50 <= p75 <= p95.
mono_bad <- dat_bounds %>%
  filter(!(p05 <= p25 & p25 <= p50 & p50 <= p75 & p75 <= p95))
if (nrow(mono_bad) == 0) {
  cat("[OK] Percentiles monotonic (p05<=p25<=p50<=p75<=p95) in every block.\n")
} else {
  cat("[CHECK] Non-monotonic percentile rows:\n"); print(mono_bad)
}

# (4) Period coverage. Frailty/poly are 12-month-windowed measures, so there are
#     only 9 complete April-March windows (same reason incidence has 9 years).
#     On the 1 April index axis: incident spans index_year 2013-2021, prevalent
#     spans 2014-2022. Expected, not an error - the prevalent frailty/poly series
#     is one point shorter than the prevalent counts (2013-2022) and sits on
#     2014-2022, while prevalent dementia (a point-in-time flag) runs 2013-2021 in
#     this extract (2022 not yet linked). So the panels won't all share identical
#     x-spans; that's correct. (Revisit if Oskar backfills 2022 or extends 2013.)
cat("\n[INFO] index_year span by measure x case_type:\n")
dat_bounds %>%
  group_by(measure, case_type) %>%
  summarise(from = min(index_year), to = max(index_year),
            n_years = n_distinct(index_year), .groups = "drop") %>%
  print()

# Note: frailty 'pop' (denominator with an NPR link) is marginally larger than
# core n_all in a few years (e.g. personal incident 2013/14: 54329 vs 54033).
# Carried as-is; don't assume pop == n_all for the bounds sheets.


# ==============================================================================
# PART D. Write outputs
# ==============================================================================

dir.create("data", showWarnings = FALSE)
write_csv(dat_long,   "data/dat_long.csv")
write_csv(dat_bounds, "data/dat_bounds.csv")
write_csv(dat_hours,  "data/dat_hours.csv")
cat("\nSaved data/dat_long.csv, data/dat_bounds.csv and data/dat_hours.csv\n")

# Heads-up: home-help hours recording is NOT stable over time - genuine missing
# (999) steps up sharply at 2018 in the prevalent series (incident ~0 throughout),
# and the substantive 0/888 "no decision" share also grows. Excluded from the
# paper; see the diagnostic figure. Do not report an hours trend from this extract.
cat("\n[INFO] htjtim recording status, personal care (% of recipients):\n")
dat_hours %>%
  transmute(case_type, index_year,
            recorded   = round(pct_recorded, 1),
            miss999    = round(pct_miss999, 1),
            nodecision = round(pct_nodecision, 1)) %>%
  arrange(case_type, index_year) %>%
  print(n = Inf)

