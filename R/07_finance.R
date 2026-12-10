# ============================================================
# 07_finance.R
# Urban Institute Education Data API: district finance (revenue) panel 2010-2020
#
# Lifted from SchoolDistricts.Rmd ("#Revenue" lines 3321-4056).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (18 lines, each marked "# CHANGED").
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #Revenue  (Rmd lines 3321-4056)
# ---------------------------------------------------------------

# ============================================================
# STAND-ALONE CHUNK
# CCD DISTRICT-YEAR FINANCE PANEL (RAW DISTRICT-YEAR VALUES)
# 2010-2020 ONLY
#
# Pulls directly from district-year CCD finance endpoint.
# DOES NOT use get_education_data_summary().
#
# IMPORTANT CLEANING
#   - Converts negative CCD sentinel values (-1, -2, -3, etc.) to NA
#   - Computes per-pupil variables only after cleaning
#   - Computes shares only after cleaning
#   - Creates an analytic panel restricted to enrollment-aligned rows
#
# Keeps raw variables:
#   - enrollment_fall_responsible -> renamed to enrollment
#   - rev_total
#   - rev_fed_total
#   - rev_state_total
#   - rev_local_total
#   - rev_local_prop_tax
#   - outlay_capital_total
#   - outlay_capital_construction
#   - debt_interest
#   - debt_longterm_issued_FY -> renamed to debt_longterm_issued
#
# Creates:
#   - rev_total_pp
#   - rev_fed_pp
#   - rev_state_pp
#   - rev_local_pp
#   - rev_local_prop_tax_pp
#   - outlay_capital_total_pp
#   - outlay_capital_construction_pp
#   - debt_interest_pp
#   - debt_longterm_issued_pp
#   - federal_share_of_total
#   - state_share_of_total
#   - local_share_of_total
#   - local_prop_tax_share_of_local
#   - local_prop_tax_share_of_total
#   - capital_outlay_share_of_total_revenue
#
# Diagnostics:
#   - year-level completeness
#   - overall completeness
#   - sentinel-value cleaning checks
#   - enrollment comparison to CCD total enrollment
#
# Outputs:
#   FULL RAW PANEL
#   data/derived/educationdata_big_revenue_panel_2010_2020.RData
#   data/derived/educationdata_big_revenue_panel_2010_2020.csv
#   data/derived/educationdata_big_revenue_panel_2010_2020_diagnostics.csv
#   data/derived/educationdata_big_revenue_panel_2010_2020_overall_diagnostics.csv
#   data/derived/educationdata_big_revenue_panel_2010_2020_enrollment_check.csv
#   data/derived/educationdata_big_revenue_panel_2010_2020_enrollment_problem_rows.csv
#
#   ANALYTIC PANEL (ENROLLMENT-ALIGNED ONLY)
#   data/derived/educationdata_big_revenue_panel_2010_2020_analytic.RData
#   data/derived/educationdata_big_revenue_panel_2010_2020_analytic.csv
#   data/derived/educationdata_big_revenue_panel_2010_2020_analytic_diagnostics.csv
# ============================================================

suppressPackageStartupMessages({
  library(educationdata)
  library(data.table)
  library(dplyr)
  library(stringr)
})

options(download.file.method = "libcurl")

years_use <- 2010:2020

out_rdata          <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020.RData")  # CHANGED: path from R/00_config.R
out_csv            <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020.csv")  # CHANGED: path from R/00_config.R
out_diag           <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_diagnostics.csv")  # CHANGED: path from R/00_config.R
out_overall        <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_overall_diagnostics.csv")  # CHANGED: path from R/00_config.R
out_enroll_chk     <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_enrollment_check.csv")  # CHANGED: path from R/00_config.R
out_enroll_bad     <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_enrollment_problem_rows.csv")  # CHANGED: path from R/00_config.R

out_analytic_rdata <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_analytic.RData")  # CHANGED: path from R/00_config.R
out_analytic_csv   <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_analytic.csv")  # CHANGED: path from R/00_config.R
out_analytic_diag  <- file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_analytic_diagnostics.csv")  # CHANGED: path from R/00_config.R

# ---------------------------
# HELPER: standardize district ID
# ---------------------------
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x) & nzchar(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

# ---------------------------
# HELPER: safe numeric coercion
# ---------------------------
safe_numeric <- function(x) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

# ---------------------------
# HELPER: detect first existing column
# ---------------------------
pick_first <- function(nms, candidates) {
  hit <- candidates[candidates %in% nms]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

# ---------------------------
# HELPER: retry wrapper
# ---------------------------
retry_eval <- function(expr_fun, tries = 5, sleep_seconds = 8, context = "") {
  last_err <- NULL

  for (attempt in seq_len(tries)) {
    out <- tryCatch(
      expr_fun(),
      error = function(e) {
        last_err <<- e
        NULL
      }
    )

    if (!is.null(out)) return(out)

    msg <- if (!is.null(last_err)) conditionMessage(last_err) else "Unknown error"
    message(
      "Attempt ", attempt, "/", tries,
      if (nzchar(context)) paste0(" [", context, "]") else "",
      " failed: ", msg
    )

    if (attempt < tries) Sys.sleep(sleep_seconds)
  }

  stop(
    "All retries failed",
    if (nzchar(context)) paste0(" [", context, "]") else "",
    ": ",
    if (!is.null(last_err)) conditionMessage(last_err) else "Unknown error"
  )
}

# ---------------------------
# PULL ONE YEAR OF RAW DISTRICT FINANCE
# ---------------------------
pull_finance_year <- function(yy) {

  cat("Pulling finance year:", yy, "\n")

  df <- retry_eval(
    expr_fun = function() {
      get_education_data(
        level   = "school-districts",
        source  = "ccd",
        topic   = "finance",
        filters = list(year = yy),
        csv     = TRUE
      )
    },
    tries = 5,
    sleep_seconds = 8,
    context = paste0("finance year ", yy)
  )

  dt <- as.data.table(df)

  required_cols <- c(
    "leaid",
    "year",
    "rev_total",
    "rev_fed_total",
    "rev_state_total",
    "rev_local_total",
    "rev_local_prop_tax",
    "outlay_capital_total",
    "outlay_capital_construction",
    "debt_interest",
    "debt_longterm_issued_FY",
    "enrollment_fall_responsible"
  )

  missing_cols <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0) {
    stop(
      "Finance year ", yy, " is missing required columns: ",
      paste(missing_cols, collapse = ", "),
      "\nAvailable columns include: ",
      paste(head(names(dt), 100), collapse = ", ")
    )
  }

  dt <- dt[, ..required_cols]

  dt[, join_id := std_join_id(leaid)]
  dt[, year := as.integer(year)]

  num_cols <- setdiff(required_cols, c("leaid", "year"))

  # numeric conversion
  for (cc in num_cols) {
    dt[, (cc) := safe_numeric(get(cc))]
  }

  # CCD sentinel-value cleaning:
  # negative codes like -1, -2, -3 are NOT real values
  for (cc in num_cols) {
    dt[get(cc) < 0, (cc) := NA_real_]
  }

  setnames(dt, "debt_longterm_issued_FY", "debt_longterm_issued")
  setnames(dt, "enrollment_fall_responsible", "enrollment")

  dt <- unique(dt, by = c("join_id", "year"))

  dt <- dt[
    !is.na(join_id) & nzchar(join_id),
    .(
      join_id,
      year,
      enrollment,
      rev_total,
      rev_fed_total,
      rev_state_total,
      rev_local_total,
      rev_local_prop_tax,
      outlay_capital_total,
      outlay_capital_construction,
      debt_interest,
      debt_longterm_issued
    )
  ]

  dt
}

# ---------------------------
# PULL GOLD-STANDARD ENROLLMENT
# Uses CCD enrollment endpoint total-grade/sex/race row
# ---------------------------
pull_gold_enrollment <- function(years_use) {

  cat("\nPulling CCD gold-standard enrollment for cross-check...\n")

  df <- retry_eval(
    expr_fun = function() {
      get_education_data(
        level = "school-districts",
        source = "ccd",
        topic = "enrollment",
        filters = list(year = years_use),
        add_labels = TRUE,
        csv = TRUE
      )
    },
    tries = 5,
    sleep_seconds = 8,
    context = "gold-standard CCD enrollment"
  )

  dt <- as.data.table(df)

  id_var    <- pick_first(names(dt), c("leaid", "nceslea", "agency_id"))
  year_var  <- pick_first(names(dt), c("year", "school_year"))
  val_var   <- pick_first(names(dt), c("enrollment", "students", "student_count", "count"))
  grade_var <- pick_first(names(dt), c("grade", "grade_label"))
  sex_var   <- pick_first(names(dt), c("sex", "sex_label"))
  race_var  <- pick_first(names(dt), c("race", "race_ethnicity", "raceethnicity"))

  if (is.na(id_var)) stop("Could not find district ID variable in gold-standard enrollment pull.")
  if (is.na(year_var)) stop("Could not find year variable in gold-standard enrollment pull.")
  if (is.na(val_var)) stop("Could not find enrollment variable in gold-standard enrollment pull.")
  if (is.na(grade_var)) stop("Could not find grade variable in gold-standard enrollment pull.")
  if (is.na(sex_var)) stop("Could not find sex variable in gold-standard enrollment pull.")
  if (is.na(race_var)) stop("Could not find race variable in gold-standard enrollment pull.")

  dt[, join_id := std_join_id(get(id_var))]
  dt[, year := as.integer(get(year_var))]
  dt[, enrollment_gold_raw := safe_numeric(get(val_var))]
  dt[, grade_raw := str_to_lower(trimws(as.character(get(grade_var))))]
  dt[, sex_raw   := str_to_lower(trimws(as.character(get(sex_var))))]
  dt[, race_raw  := str_to_lower(trimws(as.character(get(race_var))))]

  dt <- dt[
    grade_raw == "total" &
      sex_raw == "total" &
      race_raw == "total"
  ]

  if (nrow(dt) == 0) {
    stop("Gold-standard enrollment filter returned 0 rows.")
  }

  dt <- dt[
    !is.na(join_id) & !is.na(year) & !is.na(enrollment_gold_raw),
    .(enrollment_gold = sum(enrollment_gold_raw, na.rm = TRUE)),
    by = .(join_id, year)
  ]

  dt
}

# ============================================================
# 1) PULL ALL YEARS OF FINANCE
# ============================================================
finance_list <- vector("list", length(years_use))

for (i in seq_along(years_use)) {
  yy <- years_use[i]

  finance_list[[i]] <- tryCatch(
    pull_finance_year(yy),
    error = function(e) {
      message("FAILED finance year ", yy, ": ", conditionMessage(e))
      NULL
    }
  )

  Sys.sleep(1)
}

finance_panel <- rbindlist(finance_list, fill = TRUE)

if (nrow(finance_panel) == 0) {
  stop("No finance data were successfully pulled.")
}

finance_panel <- finance_panel[year %in% years_use]
finance_panel <- finance_panel[!is.na(join_id) & nzchar(join_id)]
setorder(finance_panel, join_id, year)

dup_check <- finance_panel[, .N, by = .(join_id, year)][N > 1]
if (nrow(dup_check) > 0) {
  stop("Finance panel still has duplicate district-year rows.")
}

# ------------------------------------------------------------
# CHECK: no negative raw values should remain
# ------------------------------------------------------------
raw_finance_vars <- c(
  "enrollment",
  "rev_total",
  "rev_fed_total",
  "rev_state_total",
  "rev_local_total",
  "rev_local_prop_tax",
  "outlay_capital_total",
  "outlay_capital_construction",
  "debt_interest",
  "debt_longterm_issued"
)

neg_check <- rbindlist(lapply(raw_finance_vars, function(v) {
  data.table(
    variable = v,
    n_negative = finance_panel[get(v) < 0, .N]
  )
}))

cat("\nNegative-value check after sentinel cleaning:\n")
print(neg_check)

# ============================================================
# 2) PER-PUPIL VARIABLES
# ============================================================
finance_panel[, rev_total_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(rev_total),
          rev_total / enrollment, NA_real_)]

finance_panel[, rev_fed_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(rev_fed_total),
          rev_fed_total / enrollment, NA_real_)]

finance_panel[, rev_state_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(rev_state_total),
          rev_state_total / enrollment, NA_real_)]

finance_panel[, rev_local_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(rev_local_total),
          rev_local_total / enrollment, NA_real_)]

finance_panel[, rev_local_prop_tax_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(rev_local_prop_tax),
          rev_local_prop_tax / enrollment, NA_real_)]

finance_panel[, outlay_capital_total_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(outlay_capital_total),
          outlay_capital_total / enrollment, NA_real_)]

finance_panel[, outlay_capital_construction_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(outlay_capital_construction),
          outlay_capital_construction / enrollment, NA_real_)]

finance_panel[, debt_interest_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(debt_interest),
          debt_interest / enrollment, NA_real_)]

finance_panel[, debt_longterm_issued_pp :=
  fifelse(!is.na(enrollment) & enrollment > 0 & !is.na(debt_longterm_issued),
          debt_longterm_issued / enrollment, NA_real_)]

pp_vars <- c(
  "rev_total_pp",
  "rev_fed_pp",
  "rev_state_pp",
  "rev_local_pp",
  "rev_local_prop_tax_pp",
  "outlay_capital_total_pp",
  "outlay_capital_construction_pp",
  "debt_interest_pp",
  "debt_longterm_issued_pp"
)

for (v in pp_vars) {
  finance_panel[!is.finite(get(v)) | get(v) < 0, (v) := NA_real_]
}

# ============================================================
# 3) SHARES OF TOTAL REVENUE
# ============================================================
finance_panel[, federal_share_of_total :=
  fifelse(!is.na(rev_total) & rev_total > 0 & !is.na(rev_fed_total),
          rev_fed_total / rev_total, NA_real_)]

finance_panel[, state_share_of_total :=
  fifelse(!is.na(rev_total) & rev_total > 0 & !is.na(rev_state_total),
          rev_state_total / rev_total, NA_real_)]

finance_panel[, local_share_of_total :=
  fifelse(!is.na(rev_total) & rev_total > 0 & !is.na(rev_local_total),
          rev_local_total / rev_total, NA_real_)]

finance_panel[, local_prop_tax_share_of_local :=
  fifelse(!is.na(rev_local_total) & rev_local_total > 0 & !is.na(rev_local_prop_tax),
          rev_local_prop_tax / rev_local_total, NA_real_)]

finance_panel[, local_prop_tax_share_of_total :=
  fifelse(!is.na(rev_total) & rev_total > 0 & !is.na(rev_local_prop_tax),
          rev_local_prop_tax / rev_total, NA_real_)]

finance_panel[, capital_outlay_share_of_total_revenue :=
  fifelse(!is.na(rev_total) & rev_total > 0 & !is.na(outlay_capital_total),
          outlay_capital_total / rev_total, NA_real_)]

share_vars <- c(
  "federal_share_of_total",
  "state_share_of_total",
  "local_share_of_total",
  "local_prop_tax_share_of_local",
  "local_prop_tax_share_of_total",
  "capital_outlay_share_of_total_revenue"
)

for (v in share_vars) {
  finance_panel[!is.finite(get(v)) | get(v) < 0, (v) := NA_real_]
}

# ------------------------------------------------------------
# CHECK: no negative per-pupil/share values should remain
# ------------------------------------------------------------
derived_check <- rbindlist(lapply(c(pp_vars, share_vars), function(v) {
  data.table(
    variable = v,
    n_negative = finance_panel[get(v) < 0, .N]
  )
}))

cat("\nNegative-value check for derived variables:\n")
print(derived_check)

# ============================================================
# 4) ENROLLMENT CROSS-CHECK
# ============================================================
enrollment_gold <- pull_gold_enrollment(years_use)

finance_panel <- merge(
  finance_panel,
  enrollment_gold,
  by = c("join_id", "year"),
  all.x = TRUE
)

finance_panel[, enrollment_diff := enrollment - enrollment_gold]

finance_panel[, enrollment_ratio := fifelse(
  !is.na(enrollment) & enrollment > 0 &
    !is.na(enrollment_gold) & enrollment_gold > 0,
  enrollment / enrollment_gold,
  NA_real_
)]

finance_panel[, enrollment_match_flag := fifelse(
  !is.na(enrollment) & !is.na(enrollment_gold) &
    abs(enrollment - enrollment_gold) <= 1,
  "exact_or_near_exact",
  fifelse(
    !is.na(enrollment_ratio) &
      enrollment_ratio >= 0.95 &
      enrollment_ratio <= 1.05,
    "close_match",
    fifelse(
      !is.na(enrollment) & !is.na(enrollment_gold),
      "mismatch",
      "missing_gold"
    )
  )
)]

enrollment_check <- finance_panel[
  ,
  .(
    n = .N,
    n_missing_gold = sum(is.na(enrollment_gold)),
    pct_gold_present = mean(!is.na(enrollment_gold)),
    mean_ratio = mean(enrollment_ratio, na.rm = TRUE),
    median_ratio = median(enrollment_ratio, na.rm = TRUE),
    mean_diff = mean(enrollment_diff, na.rm = TRUE),
    median_diff = median(enrollment_diff, na.rm = TRUE),
    max_abs_diff = if (all(is.na(enrollment_diff))) NA_real_ else max(abs(enrollment_diff), na.rm = TRUE),
    pct_exact_or_near_exact = mean(enrollment_match_flag == "exact_or_near_exact", na.rm = TRUE),
    pct_close_match = mean(enrollment_match_flag == "close_match", na.rm = TRUE)
  )
]

enrollment_problem_rows <- finance_panel[
  is.na(enrollment_gold) |
    is.na(enrollment) |
    enrollment <= 0 |
    !is.na(enrollment_ratio) & (enrollment_ratio < 0.95 | enrollment_ratio > 1.05)
]

# ============================================================
# 5) DIAGNOSTICS FOR FULL PANEL
# ============================================================
cat("\nRows in finance panel:", nrow(finance_panel), "\n")
cat("Unique districts:", uniqueN(finance_panel$join_id), "\n")
cat("Years:", paste(sort(unique(finance_panel$year)), collapse = ", "), "\n")

diag_year <- finance_panel[
  ,
  .(
    n_districts = uniqueN(join_id),

    n_enrollment = sum(!is.na(enrollment)),
    n_enrollment_gold = sum(!is.na(enrollment_gold)),
    n_rev_total = sum(!is.na(rev_total)),
    n_rev_fed = sum(!is.na(rev_fed_total)),
    n_rev_state = sum(!is.na(rev_state_total)),
    n_rev_local = sum(!is.na(rev_local_total)),
    n_rev_local_prop_tax = sum(!is.na(rev_local_prop_tax)),
    n_outlay_capital_total = sum(!is.na(outlay_capital_total)),
    n_outlay_capital_construction = sum(!is.na(outlay_capital_construction)),
    n_debt_interest = sum(!is.na(debt_interest)),
    n_debt_longterm_issued = sum(!is.na(debt_longterm_issued)),

    mean_enrollment = if (all(is.na(enrollment))) NA_real_ else mean(enrollment, na.rm = TRUE),
    median_enrollment = if (all(is.na(enrollment))) NA_real_ else median(enrollment, na.rm = TRUE),

    mean_rev_total_pp = if (all(is.na(rev_total_pp))) NA_real_ else mean(rev_total_pp, na.rm = TRUE),
    median_rev_total_pp = if (all(is.na(rev_total_pp))) NA_real_ else median(rev_total_pp, na.rm = TRUE),

    mean_rev_fed_pp = if (all(is.na(rev_fed_pp))) NA_real_ else mean(rev_fed_pp, na.rm = TRUE),
    median_rev_fed_pp = if (all(is.na(rev_fed_pp))) NA_real_ else median(rev_fed_pp, na.rm = TRUE),

    mean_rev_state_pp = if (all(is.na(rev_state_pp))) NA_real_ else mean(rev_state_pp, na.rm = TRUE),
    mean_rev_local_pp = if (all(is.na(rev_local_pp))) NA_real_ else mean(rev_local_pp, na.rm = TRUE),
    mean_rev_local_prop_tax_pp = if (all(is.na(rev_local_prop_tax_pp))) NA_real_ else mean(rev_local_prop_tax_pp, na.rm = TRUE),

    mean_outlay_capital_total_pp = if (all(is.na(outlay_capital_total_pp))) NA_real_ else mean(outlay_capital_total_pp, na.rm = TRUE),
    mean_outlay_capital_construction_pp = if (all(is.na(outlay_capital_construction_pp))) NA_real_ else mean(outlay_capital_construction_pp, na.rm = TRUE),
    mean_debt_interest_pp = if (all(is.na(debt_interest_pp))) NA_real_ else mean(debt_interest_pp, na.rm = TRUE),
    mean_debt_longterm_issued_pp = if (all(is.na(debt_longterm_issued_pp))) NA_real_ else mean(debt_longterm_issued_pp, na.rm = TRUE),

    mean_federal_share_of_total = if (all(is.na(federal_share_of_total))) NA_real_ else mean(federal_share_of_total, na.rm = TRUE),
    mean_state_share_of_total = if (all(is.na(state_share_of_total))) NA_real_ else mean(state_share_of_total, na.rm = TRUE),
    mean_local_share_of_total = if (all(is.na(local_share_of_total))) NA_real_ else mean(local_share_of_total, na.rm = TRUE),
    mean_local_prop_tax_share_of_local = if (all(is.na(local_prop_tax_share_of_local))) NA_real_ else mean(local_prop_tax_share_of_local, na.rm = TRUE),
    mean_local_prop_tax_share_of_total = if (all(is.na(local_prop_tax_share_of_total))) NA_real_ else mean(local_prop_tax_share_of_total, na.rm = TRUE),
    mean_capital_outlay_share_of_total_revenue = if (all(is.na(capital_outlay_share_of_total_revenue))) NA_real_ else mean(capital_outlay_share_of_total_revenue, na.rm = TRUE),

    mean_enrollment_ratio = if (all(is.na(enrollment_ratio))) NA_real_ else mean(enrollment_ratio, na.rm = TRUE),
    median_enrollment_ratio = if (all(is.na(enrollment_ratio))) NA_real_ else median(enrollment_ratio, na.rm = TRUE),
    pct_enrollment_close_match = mean(enrollment_match_flag %in% c("exact_or_near_exact", "close_match"), na.rm = TRUE)
  ),
  by = year
][order(year)]

print(diag_year)

diag_overall <- finance_panel[
  ,
  .(
    n_rows = .N,
    n_unique_districts = uniqueN(join_id),
    n_years = uniqueN(year),

    pct_nonmissing_enrollment = mean(!is.na(enrollment)),
    pct_nonmissing_enrollment_gold = mean(!is.na(enrollment_gold)),
    pct_nonmissing_rev_total = mean(!is.na(rev_total)),
    pct_nonmissing_rev_fed = mean(!is.na(rev_fed_total)),
    pct_nonmissing_rev_state = mean(!is.na(rev_state_total)),
    pct_nonmissing_rev_local = mean(!is.na(rev_local_total)),
    pct_nonmissing_rev_local_prop_tax = mean(!is.na(rev_local_prop_tax)),
    pct_nonmissing_outlay_capital_total = mean(!is.na(outlay_capital_total)),
    pct_nonmissing_outlay_capital_construction = mean(!is.na(outlay_capital_construction)),
    pct_nonmissing_debt_interest = mean(!is.na(debt_interest)),
    pct_nonmissing_debt_longterm_issued = mean(!is.na(debt_longterm_issued)),

    mean_enrollment_ratio = if (all(is.na(enrollment_ratio))) NA_real_ else mean(enrollment_ratio, na.rm = TRUE),
    median_enrollment_ratio = if (all(is.na(enrollment_ratio))) NA_real_ else median(enrollment_ratio, na.rm = TRUE),
    pct_enrollment_exact_or_near_exact = mean(enrollment_match_flag == "exact_or_near_exact", na.rm = TRUE),
    pct_enrollment_close_match = mean(enrollment_match_flag == "close_match", na.rm = TRUE),
    n_enrollment_problem_rows = nrow(enrollment_problem_rows),
    pct_enrollment_problem_rows = nrow(enrollment_problem_rows) / .N
  )
]

cat("\nOverall diagnostics:\n")
print(diag_overall)

cat("\nEnrollment cross-check:\n")
print(enrollment_check)

cat("\nTop 20 largest district-year totals:\n")
print(
  finance_panel[order(-rev_total)][
    1:20,
    .(
      join_id, year, enrollment, enrollment_gold, enrollment_ratio,
      rev_total, rev_fed_total, rev_state_total, rev_local_total
    )
  ]
)

cat("\nSummary of rev_fed_pp:\n")
print(summary(finance_panel$rev_fed_pp))

cat("\nEnrollment problem rows summary:\n")
print(enrollment_problem_rows[, .N])

# ============================================================
# 6) ANALYTIC SAMPLE: ENROLLMENT-ALIGNED DISTRICT-YEARS
# ============================================================
finance_panel_analytic <- finance_panel[
  !is.na(enrollment) &
    enrollment > 0 &
    !is.na(enrollment_gold) &
    enrollment_gold > 0 &
    !is.na(enrollment_ratio) &
    enrollment_ratio >= 0.95 &
    enrollment_ratio <= 1.05
]

analytic_diag <- finance_panel_analytic[
  ,
  .(
    n_rows = .N,
    n_districts = uniqueN(join_id),
    n_years = uniqueN(year),

    mean_enrollment_ratio = mean(enrollment_ratio, na.rm = TRUE),
    median_enrollment_ratio = median(enrollment_ratio, na.rm = TRUE),
    min_enrollment_ratio = min(enrollment_ratio, na.rm = TRUE),
    max_enrollment_ratio = max(enrollment_ratio, na.rm = TRUE),

    mean_rev_total_pp = mean(rev_total_pp, na.rm = TRUE),
    median_rev_total_pp = median(rev_total_pp, na.rm = TRUE),
    mean_rev_fed_pp = mean(rev_fed_pp, na.rm = TRUE),
    median_rev_fed_pp = median(rev_fed_pp, na.rm = TRUE),
    mean_rev_state_pp = mean(rev_state_pp, na.rm = TRUE),
    mean_rev_local_pp = mean(rev_local_pp, na.rm = TRUE),
    mean_rev_local_prop_tax_pp = mean(rev_local_prop_tax_pp, na.rm = TRUE),

    mean_federal_share_of_total = mean(federal_share_of_total, na.rm = TRUE),
    mean_state_share_of_total = mean(state_share_of_total, na.rm = TRUE),
    mean_local_share_of_total = mean(local_share_of_total, na.rm = TRUE),
    mean_local_prop_tax_share_of_total = mean(local_prop_tax_share_of_total, na.rm = TRUE)
  )
]

cat("\n==================================================\n")
cat("ANALYTIC SAMPLE SUMMARY\n")
cat("==================================================\n")
cat("Rows kept:", nrow(finance_panel_analytic), "\n")
cat("Percent kept:", round(100 * nrow(finance_panel_analytic) / nrow(finance_panel), 2), "%\n")
cat("Unique districts kept:", uniqueN(finance_panel_analytic$join_id), "\n")
print(analytic_diag)

# ============================================================
# 7) SAVE
# ============================================================
save(
  finance_panel,
  finance_panel_analytic,
  diag_year,
  diag_overall,
  enrollment_check,
  enrollment_problem_rows,
  analytic_diag,
  neg_check,
  derived_check,
  file = out_rdata
)

fwrite(finance_panel, out_csv)
fwrite(diag_year, out_diag)
fwrite(diag_overall, out_overall)
fwrite(enrollment_check, out_enroll_chk)
fwrite(enrollment_problem_rows, out_enroll_bad)
fwrite(finance_panel_analytic, out_analytic_csv)
fwrite(analytic_diag, out_analytic_diag)

save(
  finance_panel_analytic,
  analytic_diag,
  file = out_analytic_rdata
)

cat("\nDONE: big district-year finance panel saved.\n")
cat("Main file:", out_csv, "\n")
cat("Diagnostics:", out_diag, "\n")
cat("Overall diagnostics:", out_overall, "\n")
cat("Enrollment check:", out_enroll_chk, "\n")
cat("Enrollment problem rows:", out_enroll_bad, "\n")
cat("Analytic file:", out_analytic_csv, "\n")
cat("Analytic diagnostics:", out_analytic_diag, "\n")
