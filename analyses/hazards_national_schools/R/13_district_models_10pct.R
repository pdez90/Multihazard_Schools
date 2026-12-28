# ============================================================
# 13_district_models_10pct.R -- every district model on the site's "Test scores and absenteeism" page, with chronic absence
# restricted to school years that use the 10%-of-days definition.
#
# The original scripts (hazards_outcomes R/04, 05, 06, 08) are run as they stand, read only, with three things swapped:
# the absence panel (step 12), the absence years, and the output folder. fit_fe is wrapped to add state-clustered p-values.
#   MODE=reproduce   old panel and old years, written to output/lea10/reproduction and compared with the published files
#   STEPS=04,05,06,08,check runs chosen parts, so they can run side by side (default: all)
#   MODE=new         2016-17, 2017-18, 2018-19, 2021-22, 2022-23, written to output/lea10/models
# 2019-20 is left out because schools closed that spring. 2020-21 is a sensitivity analysis.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(fst); library(fixest) }); options(width = 230); setFixest_nthreads(4)
MODE <- Sys.getenv("MODE", "new"); stopifnot(MODE %in% c("new", "reproduce"))
OUT10 <- file.path(OUT_DIR, "lea10", if (MODE == "new") "models" else "reproduction"); DER10 <- file.path(DERIVED_DIR, "lea10"); LOG10 <- file.path(LOG_DIR, "lea10")
for (d in c(OUT10, LOG10)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
MAIN10 <- c(2017, 2018, 2019, 2022, 2023)
fl <- readRDS(file.path(DER10, "state_flags.rds"))

make_env <- function() {
  E <- new.env(parent = globalenv())
  cfg <- parse(file.path(HO_DIR, "R", "00_config.R")); cfg <- cfg[!vapply(cfg, function(e) is.call(e) && identical(e[[1]], as.name("for")), TRUE)]
  for (e in cfg) eval(e, E)
  for (e in parse(file.path(HO_DIR, "R", "functions.R"))) eval(e, E)
  E$OUT_DIR <- OUT10; E$LOG_DIR <- LOG10
  base_fit <- E$fit_fe
  E$fit_fe <- function(d, y, xs, window = "", cluster = "leaid", weights = NULL, report = xs) {
    r <- base_fit(d, y, xs, window = window, cluster = cluster, weights = weights, report = report)
    if (MODE == "new" && nrow(r) && cluster == "leaid" && !isTRUE(E$NO_STATE)) {
      s <- base_fit(d, y, xs, window = window, cluster = "state_fips", weights = weights, report = report)
      r[, `:=`(p_state = s$p, ci_low_state = s$ci_low, ci_high_state = s$ci_high)] }
    if (MODE == "new" && nrow(r) && cluster != "leaid") r[, `:=`(p_state = p, ci_low_state = ci_low, ci_high_state = ci_high)]
    if (nrow(r) && y == "chronic_abs_pct") { cols <- c(paste0("days_", xs, window), E$CONTROLS); r[, years := paste(sort(unique(d$sy[complete.cases(d[, ..cols])])), collapse = " ")] }
    r }
  if (MODE == "new") {
    E$ABS_MAIN_YEARS <- MAIN10
    old_load <- E$load_panels
    E$load_panels <- function() { sc <- old_load()$scores
      ab <- read_fst(file.path(DER10, "panel_10pct.fst"), as.data.table = TRUE); ab[, state_sy := paste(state_fips, sy, sep = "_")]
      E$ab_file18 <- ab[(version == "file18") | (sy != 2018)]
      list(scores = sc, absence = ab[version == "main"]) } }
  E }

swap <- function(txt, from, to) { hit <- grep(from, txt, fixed = TRUE); stopifnot(length(hit) == 1); txt[hit] <- sub(from, to, txt[hit], fixed = TRUE); txt }
run_original <- function(file, patch = identity) {
  t0 <- Sys.time(); E <- make_env()
  ex <- parse(text = patch(readLines(file.path(HO_DIR, "R", file), encoding = "UTF-8")), encoding = "UTF-8")
  for (e in ex) if (!grepl("^(source\\(|suppressPackage)", paste(deparse(e), collapse = " "))) eval(e, E)
  cat(sprintf("\n---- %s finished in %.1f minutes ----\n", file, as.numeric(difftime(Sys.time(), t0, units = "mins")))); invisible(E) }

p04 <- p08 <- identity
if (MODE == "new") {
  p04 <- function(t) {
    t <- swap(t, 'run_set("CRDC years only (2013-14, 2015-16, 2017-18)", ab[sy %in% c(2014, 2016, 2018)], OUTCOMES_ABSENCE)',
      paste('run_set("before the pandemic only (2016-17 to 2018-19)", ab[sy %in% 2017:2019], OUTCOMES_ABSENCE)',
            'run_set("without 2016-17", abm[sy != 2017], OUTCOMES_ABSENCE)',
            'run_set("without flagged states", abm[!state_fips %in% fl$FLAGGED], OUTCOMES_ABSENCE)',
            'run_set("without flagged and other doubtful states", abm[!state_fips %in% c(fl$FLAGGED, fl$SUSPECT)], OUTCOMES_ABSENCE)',
            'run_set("2017-18 from the EDFacts district file", ab_file18[sy %in% ABS_MAIN_YEARS], OUTCOMES_ABSENCE)', sep = "; "))
    t }
  # leave-one-state-out and the poverty split cover every hazard and the main combinations for chronic absence, not only the strongest
  p08 <- function(t) swap(t, 'list(y = "chronic_abs_pct",  m = "smoke_ozone_adjusted", x = "smoke_ozone"))',
    paste0('list(y = "chronic_abs_pct",  m = "smoke_ozone_adjusted", x = "smoke_ozone"), ',
           'list(y = "chronic_abs_pct",  m = "heat", x = "heat"), list(y = "chronic_abs_pct",  m = "smoke", x = "smoke"), list(y = "chronic_abs_pct",  m = "burn", x = "burn"), ',
           'list(y = "chronic_abs_pct",  m = "counts", x = "exactly_1"), list(y = "chronic_abs_pct",  m = "counts", x = "atleast_3"), ',
           'list(y = "chronic_abs_pct",  m = "heat_smoke_adjusted", x = "heat_smoke"))'))
}
STEPS <- strsplit(Sys.getenv("STEPS", "04,05,06,08,check"), ",")[[1]]
if ("04" %in% STEPS) run_original("04_single_hazards.R", p04)
if ("05" %in% STEPS) run_original("05_combinations_counts.R")
if ("06" %in% STEPS) run_original("06_mixture_qgcomp.R")
if ("08" %in% STEPS) run_original("08_placebo_robustness.R", p08)
if (!"check" %in% STEPS) quit(save = "no", status = 0)

# ---- compare with the published files ----
FILES <- c("assoc_single_hazards", "assoc_combinations", "assoc_day_types", "assoc_hazard_counts", "mixture_qgcomp", "mixture_qgcomp_weights", "placebo_lead", "leave_one_state_out_summary", "poverty_split")
KEYS <- c("outcome", "spec", "model", "exposure", "timing", "hazard")
VALS <- c("estimate", "se", "p", "ci_low", "ci_high", "psi", "coefficient", "weight", "n_obs", "full_estimate", "min_estimate", "max_estimate", "same_sign", "p_below_05", "low_estimate", "high_estimate", "difference_p", "share_districtyears_exposed", "q_bh")
cmp <- rbindlist(lapply(FILES, function(f) {
  a <- fread(file.path(HO_DIR, "output", paste0(f, ".csv"))); b <- fread(file.path(OUT10, paste0(f, ".csv")))
  k <- intersect(intersect(KEYS, names(a)), names(b)); v <- intersect(intersect(VALS, names(a)), names(b))
  if (MODE == "new") { a <- a[!grepl("Chronic", outcome)]; b <- b[!grepl("Chronic", outcome)] }
  stopifnot(!anyDuplicated(a[, ..k])); m <- merge(a[, c(k, v), with = FALSE], b[, c(k, v), with = FALSE], by = k, suffixes = c(".a", ".b"))
  rbindlist(lapply(v, function(x) { p <- as.numeric(m[[paste0(x, ".a")]]); q <- as.numeric(m[[paste0(x, ".b")]])
    data.table(file = f, column = x, rows_published = nrow(a), rows_matched = nrow(m), na_mismatch = sum(is.na(p) != is.na(q)), max_abs_diff = if (all(is.na(p - q))) NA_real_ else max(abs(p - q), na.rm = TRUE)) })) }))
fwrite(cmp, file.path(OUT10, "check_against_published.csv"))
cat("\n== ", if (MODE == "new") "test score rows against the published files (q-values may move: absence shares their families)" else "all rows against the published files", " ==\n", sep = "")
print(cmp[, .(rows_published = rows_published[1], rows_matched = rows_matched[1], na_mismatch = sum(na_mismatch), max_diff_not_q = max(max_abs_diff[column != "q_bh"], na.rm = TRUE), max_diff_q = if (any(column == "q_bh")) max_abs_diff[column == "q_bh"] else NA_real_), by = file])
stopifnot(all(cmp$rows_published == cmp$rows_matched), all(cmp[column != "q_bh", max_abs_diff] < 1e-6, na.rm = TRUE), all(cmp$na_mismatch == 0))
if (MODE == "reproduce") stopifnot(all(cmp$max_abs_diff < 1e-6, na.rm = TRUE))
cat("check passed\n")
