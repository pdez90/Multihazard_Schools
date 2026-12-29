# ============================================================
# 10_merge_analytic_panel.R
# Merge hazards with race, finance, CCD directory and District Cost Database
#
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #joining with race/revenue
# ---------------------------------------------------------------

# ============================================================
# MERGE FINAL HAZARD + NCES URBANICITY/DENSITY MASTER
# WITH RACE + FINANCE ANALYTIC PANELS
#
# Notes:
# - Master input is the newly created:
#     district_year_hazard_combo_counts_2010_2023_urban_density.*
#   which now includes:
#     NCES urban-centric locale
#     Census urban-area overlap fallback
#     SAIPE population density
# - Prevents silent row expansion with duplicate-key checks before joins.
# - Preserves all hazard/master rows with left joins.
# - Finance is expected only through 2020; 2021-2023 finance missingness is expected.
# - Race panel is converted to wide district-year race counts/shares if loaded in long race_grp/enrollment format.
# - Adds race-share QA/QC, harmonized enrollment_total, and coverage diagnostics.
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
})

gc()

# ------------------------------------------------------------
# 0) PATHS
# ------------------------------------------------------------
base_dir <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")
dir.create(final_dir, recursive = TRUE, showWarnings = FALSE)

# ---------------- MASTER PANEL ----------------
# This is the output from the NCES urbanicity + SAIPE density step.
in_master_rdata <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023_urban_density.RData"
)

in_master_fst <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023_urban_density.fst"
)

in_master_csv <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023_urban_density.csv"
)

# ---------------- RACE PANEL ----------------
in_race_rdata <- file.path(
  base_dir,
  "educationdata_enrollment_race_2010_2023.RData"
)

in_race_csv <- file.path(
  base_dir,
  "educationdata_enrollment_race_2010_2023.csv"
)

# ---------------- FINANCE PANEL ----------------
in_finance_rdata <- file.path(
  base_dir,
  "district_finance_panel_analytic_2010_2020.RData"
)

in_finance_csv <- file.path(
  base_dir,
  "district_finance_panel_analytic_2010_2020.csv"
)

# Fallback names from earlier finance steps.
in_finance_rdata_alt <- file.path(
  base_dir,
  "educationdata_big_revenue_panel_2010_2020_analytic.RData"
)

in_finance_csv_alt <- file.path(
  base_dir,
  "educationdata_big_revenue_panel_2010_2020_analytic.csv"
)

# ---------------- OUTPUTS ----------------
out_rdata <- file.path(final_dir, "district_year_final_analytic_panel.RData")
out_csv <- file.path(final_dir, "district_year_final_analytic_panel.csv")
out_fst <- file.path(final_dir, "district_year_final_analytic_panel.fst")

out_diag_csv <- file.path(final_dir, "district_year_final_analytic_panel_diagnostics.csv")
out_diag_year_csv <- file.path(final_dir, "district_year_final_analytic_panel_diagnostics_by_year.csv")
out_unmatched_csv <- file.path(final_dir, "district_year_final_analytic_panel_unmatched_examples.csv")
out_key_diag_csv <- file.path(final_dir, "district_year_final_analytic_panel_key_diagnostics.csv")
out_race_qa_csv <- file.path(final_dir, "district_year_final_analytic_panel_race_share_qaqc.csv")
out_race_problem_csv <- file.path(final_dir, "district_year_final_analytic_panel_race_share_problem_examples.csv")
out_coverage_csv <- file.path(final_dir, "district_year_final_analytic_panel_coverage_summary.csv")

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_

  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)

  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

drop_i_cols <- function(dt) {
  bad_cols <- grep("^i\\.", names(dt), value = TRUE)

  if (length(bad_cols) > 0) {
    cat("Dropping duplicate i.* columns:", length(bad_cols), "\n")
    dt[, (bad_cols) := NULL]
  }

  dt
}

check_unique_keys <- function(dt, keys, label, out_dir = final_dir) {
  setDT(dt)

  dup <- dt[
    ,
    .N,
    by = keys
  ][N > 1]

  if (nrow(dup) > 0) {
    fname <- file.path(
      out_dir,
      paste0("CHECK_duplicate_keys_", gsub("[^A-Za-z0-9]+", "_", tolower(label)), ".csv")
    )

    fwrite(dup, fname)

    stop(
      label,
      " has duplicate key rows on ",
      paste(keys, collapse = " + "),
      ". Wrote duplicate keys to: ",
      fname
    )
  }

  invisible(TRUE)
}

collapse_duplicate_panel_keys <- function(dt,
                                          keys = c("join_id", "year"),
                                          label = "panel",
                                          out_dir = final_dir) {
  setDT(dt)

  dup_keys <- dt[
    ,
    .N,
    by = keys
  ][N > 1]

  if (nrow(dup_keys) == 0) {
    check_unique_keys(dt, keys = keys, label = label, out_dir = out_dir)
    return(dt)
  }

  key_stub <- gsub("[^A-Za-z0-9]+", "_", tolower(label))

  dup_key_file <- file.path(
    out_dir,
    paste0("CHECK_duplicate_keys_", key_stub, "_before_collapse.csv")
  )

  dup_rows_file <- file.path(
    out_dir,
    paste0("CHECK_duplicate_rows_", key_stub, "_before_collapse.csv")
  )

  fwrite(dup_keys, dup_key_file)

  dup_rows <- merge(
    dt,
    dup_keys[, ..keys],
    by = keys,
    all = FALSE,
    sort = FALSE
  )

  fwrite(
    dup_rows[1:min(.N, 5000)],
    dup_rows_file
  )

  message(
    label,
    " has duplicate join_id-year rows. Collapsing to one row per key. ",
    "Diagnostics written to: ",
    dup_key_file
  )

  non_key_cols <- setdiff(names(dt), keys)

  # Collapse rules:
  # - numeric/integer/logical: use mean if duplicates disagree; preserves exact values when identical
  # - character/factor/date-like: first non-missing/non-empty value
  out <- dt[
    ,
    lapply(.SD, function(x) {
      if (inherits(x, "Date")) {
        x <- x[!is.na(x)]
        if (length(x) == 0) as.Date(NA) else x[1]
      } else if (is.numeric(x) || is.integer(x) || is.logical(x)) {
        xx <- suppressWarnings(as.numeric(x))
        if (all(is.na(xx))) {
          NA_real_
        } else {
          mean(xx, na.rm = TRUE)
        }
      } else {
        xx <- as.character(x)
        xx <- xx[!is.na(xx) & xx != ""]
        if (length(xx) == 0) NA_character_ else xx[1]
      }
    }),
    by = keys,
    .SDcols = non_key_cols
  ]

  # Convert non-finite numeric means back to NA.
  for (v in names(out)) {
    if (is.numeric(out[[v]])) {
      out[!is.finite(get(v)), (v) := NA_real_]
    }
  }

  check_unique_keys(out, keys = keys, label = label, out_dir = out_dir)

  collapse_diag <- data.table(
    panel = label,
    original_rows = nrow(dt),
    collapsed_rows = nrow(out),
    duplicate_keys = nrow(dup_keys),
    duplicate_rows = nrow(dup_rows),
    key_file = dup_key_file,
    row_file = dup_rows_file
  )

  fwrite(
    collapse_diag,
    file.path(out_dir, paste0("CHECK_duplicate_collapse_summary_", key_stub, ".csv"))
  )

  out
}


left_join_checked <- function(x, y, by, label_y) {
  n_before <- nrow(x)

  check_unique_keys(y, keys = by, label = label_y)

  out <- merge(
    x,
    y,
    by = by,
    all.x = TRUE,
    sort = FALSE
  )

  if (nrow(out) != n_before) {
    stop(
      "Join with ",
      label_y,
      " changed row count from ",
      n_before,
      " to ",
      nrow(out),
      ". Check duplicate join keys."
    )
  }

  out
}

pick_panel_object <- function(env, preferred = character()) {
  objs <- ls(env)

  # Prefer explicitly named objects.
  for (obj in preferred) {
    if (obj %in% objs) {
      candidate <- tryCatch(as.data.table(copy(env[[obj]])), error = function(e) NULL)

      if (!is.null(candidate) &&
          all(c("join_id", "year") %in% names(candidate))) {
        return(list(name = obj, dt = candidate))
      }
    }
  }

  # Otherwise find first object with join_id + year and largest row count.
  candidate_objs <- objs[vapply(objs, function(obj) {
    candidate <- tryCatch(as.data.table(copy(env[[obj]])), error = function(e) NULL)
    !is.null(candidate) && all(c("join_id", "year") %in% names(candidate))
  }, logical(1))]

  if (length(candidate_objs) == 0) {
    stop(
      "No usable panel object found. Need object with join_id and year. Objects available: ",
      paste(objs, collapse = ", ")
    )
  }

  candidate_info <- data.table(
    object = candidate_objs,
    nrow = vapply(candidate_objs, function(obj) nrow(as.data.table(env[[obj]])), integer(1))
  )

  obj_use <- candidate_info[which.max(nrow), object]
  list(name = obj_use, dt = as.data.table(copy(env[[obj_use]])))
}

standardize_panel_keys <- function(dt, label, collapse_duplicates = FALSE) {
  setDT(dt)
  dt <- drop_i_cols(dt)

  if (!("join_id" %in% names(dt))) {
    stop(label, " must contain join_id.")
  }

  if (!("year" %in% names(dt))) {
    stop(label, " must contain year.")
  }

  dt[, join_id := std_join_id(join_id)]
  dt[, year := as.integer(year)]

  dt <- dt[!is.na(join_id) & !is.na(year)]

  if (collapse_duplicates) {
    dt <- collapse_duplicate_panel_keys(
      dt,
      keys = c("join_id", "year"),
      label = label,
      out_dir = final_dir
    )
  } else {
    check_unique_keys(dt, keys = c("join_id", "year"), label = label)
  }

  dt
}

read_panel <- function(rdata_path,
                       fst_path = NA_character_,
                       csv_path = NA_character_,
                       preferred_objects = character(),
                       label = "panel",
                       collapse_duplicates = FALSE) {

  dt <- NULL
  loaded_from <- NA_character_

  if (!is.na(rdata_path) && file.exists(rdata_path)) {
    e <- new.env(parent = emptyenv())
    load(rdata_path, envir = e)

    picked <- pick_panel_object(e, preferred = preferred_objects)
    dt <- picked$dt
    loaded_from <- paste0("RData object: ", picked$name)
  }

  if (is.null(dt) && !is.na(fst_path) && file.exists(fst_path)) {
    dt <- as.data.table(read_fst(fst_path))
    loaded_from <- "FST"
  }

  if (is.null(dt) && !is.na(csv_path) && file.exists(csv_path)) {
    dt <- fread(csv_path)
    loaded_from <- "CSV"
  }

  if (is.null(dt)) {
    stop(
      "Could not load ",
      label,
      " from:\n",
      paste(c(rdata_path, fst_path, csv_path), collapse = "\n")
    )
  }

  cat("Loaded ", label, " from ", loaded_from, ".\n", sep = "")

  standardize_panel_keys(
    dt,
    label = label,
    collapse_duplicates = collapse_duplicates
  )
}

read_panel_raw <- function(rdata_path,
                           fst_path = NA_character_,
                           csv_path = NA_character_,
                           preferred_objects = character(),
                           label = "panel") {

  dt <- NULL
  loaded_from <- NA_character_

  if (!is.na(rdata_path) && file.exists(rdata_path)) {
    e <- new.env(parent = emptyenv())
    load(rdata_path, envir = e)

    picked <- pick_panel_object(e, preferred = preferred_objects)
    dt <- picked$dt
    loaded_from <- paste0("RData object: ", picked$name)
  }

  if (is.null(dt) && !is.na(fst_path) && file.exists(fst_path)) {
    dt <- as.data.table(read_fst(fst_path))
    loaded_from <- "FST"
  }

  if (is.null(dt) && !is.na(csv_path) && file.exists(csv_path)) {
    dt <- fread(csv_path)
    loaded_from <- "CSV"
  }

  if (is.null(dt)) {
    stop(
      "Could not load ",
      label,
      " from:\n",
      paste(c(rdata_path, fst_path, csv_path), collapse = "\n")
    )
  }

  cat("Loaded ", label, " from ", loaded_from, ".\n", sep = "")

  setDT(dt)
  dt <- drop_i_cols(dt)

  if (!("join_id" %in% names(dt))) {
    stop(label, " must contain join_id.")
  }

  if (!("year" %in% names(dt))) {
    stop(label, " must contain year.")
  }

  dt[, join_id := std_join_id(join_id)]
  dt[, year := as.integer(year)]
  dt <- dt[!is.na(join_id) & !is.na(year)]

  dt
}

clean_race_group <- function(x) {
  x0 <- tolower(trimws(as.character(x)))
  x0 <- gsub("[^a-z0-9]+", "_", x0)
  x0 <- gsub("^_|_$", "", x0)

  out <- fifelse(
    grepl("hisp|latino", x0), "hispanic",
    fifelse(
      grepl("white", x0), "white",
      fifelse(
        grepl("black|african", x0), "black",
        fifelse(
          grepl("asian", x0) & !grepl("pacific", x0), "asian",
          fifelse(
            grepl("american_indian|alaska|aian|native_american", x0), "aian",
            fifelse(
              grepl("hawaiian|pacific|nhpi", x0), "nhpi",
              fifelse(
                grepl("two|multi|more", x0), "multiracial",
                fifelse(grepl("total", x0), "total", x0)
              )
            )
          )
        )
      )
    )
  )

  out
}

make_race_wide_panel <- function(race_raw, out_dir = final_dir) {
  setDT(race_raw)
  race_raw <- drop_i_cols(race_raw)
  race_raw[, join_id := std_join_id(join_id)]
  race_raw[, year := as.integer(year)]
  race_raw <- race_raw[!is.na(join_id) & !is.na(year)]

  setnames(race_raw, names(race_raw), tolower(names(race_raw)))

  # Case 1: already-wide race panel. Keep one row per district-year.
  already_wide_markers <- c(
    "pct_white", "pct_black", "pct_hispanic", "pct_asian",
    "enroll_white", "enroll_black", "enroll_hispanic", "enroll_asian",
    "race_total_enrollment_race_sum", "total_enrollment_race_sum"
  )

  if (any(already_wide_markers %in% names(race_raw)) &&
      !("race_grp" %in% names(race_raw))) {

    race_wide <- collapse_duplicate_panel_keys(
      race_raw,
      keys = c("join_id", "year"),
      label = "race panel already wide",
      out_dir = out_dir
    )

    return(race_wide)
  }

  # Case 2: long race panel from educationdata: race_grp + enrollment.
  race_col <- if ("race_grp" %in% names(race_raw)) {
    "race_grp"
  } else if ("race" %in% names(race_raw)) {
    "race"
  } else if ("race_ethnicity" %in% names(race_raw)) {
    "race_ethnicity"
  } else {
    NA_character_
  }

  enroll_col <- if ("enrollment" %in% names(race_raw)) {
    "enrollment"
  } else if ("student_count" %in% names(race_raw)) {
    "student_count"
  } else if ("students" %in% names(race_raw)) {
    "students"
  } else {
    NA_character_
  }

  if (is.na(race_col) || is.na(enroll_col)) {
    stop(
      "Race panel is not recognized as wide and does not contain a long-format race/enrollment pair. Columns found:\n",
      paste(names(race_raw), collapse = ", ")
    )
  }

  race_long <- race_raw[
    ,
    .(
      join_id,
      year,
      race_group_raw = as.character(get(race_col)),
      enrollment = suppressWarnings(as.numeric(get(enroll_col)))
    )
  ]

  race_long[, race_group_clean := clean_race_group(race_group_raw)]
  race_long <- race_long[
    !is.na(race_group_clean) &
      race_group_clean != "" &
      !is.na(enrollment)
  ]

  fwrite(
    race_long[
      ,
      .N,
      by = .(race_group_raw, race_group_clean)
    ][order(race_group_clean, race_group_raw)],
    file.path(out_dir, "CHECK_race_group_mapping.csv")
  )

  # Sum within district-year-race group in case the raw file contains multiple records.
  race_long_sum <- race_long[
    race_group_clean != "total",
    .(
      enrollment = sum(enrollment, na.rm = TRUE)
    ),
    by = .(join_id, year, race_group_clean)
  ]

  race_wide <- dcast(
    race_long_sum,
    join_id + year ~ race_group_clean,
    value.var = "enrollment",
    fill = 0
  )

  race_cols <- setdiff(names(race_wide), c("join_id", "year"))
  setnames(race_wide, race_cols, paste0("enroll_", race_cols))
  race_enroll_cols <- grep("^enroll_", names(race_wide), value = TRUE)
  # Urban Institute uses negative codes (-1, -2, -3) for missing or suppressed counts.
  for (v in race_enroll_cols) race_wide[get(v) < 0, (v) := NA_real_]

  race_wide[
    ,
    race_total_enrollment_race_sum := rowSums(.SD, na.rm = TRUE),
    .SDcols = race_enroll_cols
  ]

  # If total rows exist in the raw object, keep them as a diagnostic / alternative denominator.
  race_total_raw <- race_long[
    race_group_clean == "total",
    .(
      race_total_enrollment_reported = sum(enrollment, na.rm = TRUE)
    ),
    by = .(join_id, year)
  ]

  if (nrow(race_total_raw) > 0) {
    race_wide <- merge(
      race_wide,
      race_total_raw,
      by = c("join_id", "year"),
      all.x = TRUE,
      sort = FALSE
    )
  } else {
    race_wide[, race_total_enrollment_reported := NA_real_]
  }

  # Shares by race.
  for (v in race_enroll_cols) {
    suffix <- sub("^enroll_", "", v)
    pct_v <- paste0("pct_", suffix)

    race_wide[
      ,
      (pct_v) := fifelse(
        race_total_enrollment_race_sum > 0,
        get(v) / race_total_enrollment_race_sum,
        NA_real_
      )
    ]
  }

  race_wide[, race_panel_format := "long_to_wide_from_race_grp_enrollment"]

  check_unique_keys(
    race_wide,
    keys = c("join_id", "year"),
    label = "race panel wide after pivot",
    out_dir = out_dir
  )

  fwrite(
    race_wide,
    file.path(out_dir, "CHECK_race_panel_wide_after_pivot.csv")
  )

  race_wide
}


# ------------------------------------------------------------
# 2) LOAD MASTER HAZARD + URBANICITY/DENSITY PANEL
# ------------------------------------------------------------
master_dt <- read_panel(
  rdata_path = in_master_rdata,
  fst_path = in_master_fst,
  csv_path = in_master_csv,
  preferred_objects = c(
    "district_year_hazard_combo_counts_urban_density",
    "hazard_plus_dt",
    "district_year"
  ),
  label = "master hazard urban/density panel"
)

cat("\nMaster panel summary:\n")
cat("Rows:", nrow(master_dt), "\n")
cat("Districts:", uniqueN(master_dt$join_id), "\n")
cat("Years:", paste(range(master_dt$year, na.rm = TRUE), collapse = " - "), "\n")

# Confirm that expected urbanicity/density columns are present.
expected_master_cols <- c(
  "urban_rural_status",
  "urban_rural_source",
  "nces_locale_group4",
  "nces_urban_rural_status",
  "census_urban_rural_status",
  "urban_overlap_share",
  "pop_density_per_km2",
  "log_pop_density"
)

missing_master_cols <- setdiff(expected_master_cols, names(master_dt))

if (length(missing_master_cols) > 0) {
  warning(
    "Master panel is missing some expected urbanicity/density columns: ",
    paste(missing_master_cols, collapse = ", ")
  )
}

gc()

# ------------------------------------------------------------
# 3) LOAD RACE PANEL
# ------------------------------------------------------------
race_raw <- read_panel_raw(
  rdata_path = in_race_rdata,
  csv_path = in_race_csv,
  preferred_objects = c(
    "enroll_wide",
    "enroll_race",
    "race_dt",
    "race_panel",
    "educationdata_enrollment_race"
  ),
  label = "race panel raw"
)

race_dt <- make_race_wide_panel(
  race_raw,
  out_dir = final_dir
)

check_unique_keys(
  race_dt,
  keys = c("join_id", "year"),
  label = "race panel wide"
)

# Student counts use the total that districts report. It also counts students whose race was not reported, who are not in the sum of
# the race groups (up to 8% of a state's students in a few years). The race shares are shares of students with a reported race.
reported_total <- local({ e <- new.env(); load(in_race_rdata, envir = e); as.data.table(e$enroll_clean)[, .(join_id = std_join_id(join_id), year = as.integer(year), total = as.numeric(enrollment_total))] })
if (anyDuplicated(reported_total, by = c("join_id", "year"))) stop("Repeated district-years in the reported enrollment totals")
race_dt[reported_total[total > 0], race_total_enrollment_reported := i.total, on = .(join_id, year)]
cat("\nDistrict-years with a reported total:", mean(!is.na(race_dt$race_total_enrollment_reported)), "\n")

cat("\nRace panel summary:\n")
cat("Rows:", nrow(race_dt), "\n")
cat("Districts:", uniqueN(race_dt$join_id), "\n")
cat("Years:", paste(range(race_dt$year, na.rm = TRUE), collapse = " - "), "\n")
cat("Race columns:", paste(grep("^(enroll_|pct_)", names(race_dt), value = TRUE), collapse = ", "), "\n")

gc()

# ------------------------------------------------------------
# 4) LOAD FINANCE PANEL
# ------------------------------------------------------------
if (!file.exists(in_finance_rdata) && file.exists(in_finance_rdata_alt)) {
  in_finance_rdata <- in_finance_rdata_alt
}

if (!file.exists(in_finance_csv) && file.exists(in_finance_csv_alt)) {
  in_finance_csv <- in_finance_csv_alt
}

finance_dt <- read_panel(
  rdata_path = in_finance_rdata,
  csv_path = in_finance_csv,
  preferred_objects = c(
    "finance_panel_analytic",
    "finance_dt",
    "district_finance_panel_analytic",
    "educationdata_big_revenue_panel_analytic"
  ),
  label = "finance panel",
  collapse_duplicates = TRUE
)

cat("\nFinance panel summary:\n")
cat("Rows:", nrow(finance_dt), "\n")
cat("Districts:", uniqueN(finance_dt$join_id), "\n")
cat("Years:", paste(range(finance_dt$year, na.rm = TRUE), collapse = " - "), "\n")

gc()

# ------------------------------------------------------------
# 5) MERGE PANELS WITHOUT ROW EXPANSION
# ------------------------------------------------------------
n_master <- nrow(master_dt)

merged_dt <- left_join_checked(
  master_dt,
  race_dt,
  by = c("join_id", "year"),
  label_y = "race panel"
)

merged_dt <- left_join_checked(
  merged_dt,
  finance_dt,
  by = c("join_id", "year"),
  label_y = "finance panel"
)

merged_dt <- drop_i_cols(merged_dt)
setorder(merged_dt, join_id, year)

if (nrow(merged_dt) != n_master) {
  stop("Final merge changed master row count.")
}

check_unique_keys(
  merged_dt,
  keys = c("join_id", "year"),
  label = "merged final analytic panel"
)

# ------------------------------------------------------------
# 5B) POST-MERGE QA/QC: RACE SHARES + HARMONIZED ENROLLMENT
# ------------------------------------------------------------

# Harmonized enrollment variable for downstream analyses.
# Prefer reported total enrollment if present; otherwise use sum of race groups.
if (all(c("race_total_enrollment_reported", "race_total_enrollment_race_sum") %in% names(merged_dt))) {
  merged_dt[
    ,
    enrollment_total := fifelse(
      !is.na(race_total_enrollment_reported) &
        is.finite(race_total_enrollment_reported) &
        race_total_enrollment_reported > 0,
      race_total_enrollment_reported,
      race_total_enrollment_race_sum
    )
  ]
} else if ("race_total_enrollment_reported" %in% names(merged_dt)) {
  merged_dt[, enrollment_total := race_total_enrollment_reported]
} else if ("race_total_enrollment_race_sum" %in% names(merged_dt)) {
  merged_dt[, enrollment_total := race_total_enrollment_race_sum]
} else {
  merged_dt[, enrollment_total := NA_real_]
}

merged_dt[
  !is.finite(enrollment_total) | enrollment_total <= 0,
  enrollment_total := NA_real_
]

# Race share QA.
# Use only the race percentage columns created by make_race_wide_panel().
race_pct_cols <- intersect(
  c(
    "pct_aian",
    "pct_asian",
    "pct_black",
    "pct_hispanic",
    "pct_multiracial",
    "pct_nhpi",
    "pct_white"
  ),
  names(merged_dt)
)

if (length(race_pct_cols) > 0) {
  merged_dt[
    ,
    race_pct_nonmissing_n := rowSums(!is.na(.SD)),
    .SDcols = race_pct_cols
  ]

  merged_dt[
    ,
    race_pct_sum := fifelse(
      race_pct_nonmissing_n == 0,
      NA_real_,
      rowSums(.SD, na.rm = TRUE)
    ),
    .SDcols = race_pct_cols
  ]

  merged_dt[
    ,
    race_pct_sum_flag := fifelse(
      is.na(race_pct_sum),
      "missing_all_race_pct",
      fifelse(
        race_pct_sum < 0.99 | race_pct_sum > 1.01,
        "outside_0.99_1.01",
        "ok"
      )
    )
  ]

} else {
  merged_dt[, race_pct_nonmissing_n := NA_integer_]
  merged_dt[, race_pct_sum := NA_real_]
  merged_dt[, race_pct_sum_flag := "no_race_pct_columns"]
}

race_share_qaqc <- merged_dt[
  ,
  .(
    n_rows = .N,
    n_missing_all_race_pct = sum(race_pct_sum_flag == "missing_all_race_pct", na.rm = TRUE),
    n_outside_0_99_1_01 = sum(race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE),
    n_ok = sum(race_pct_sum_flag == "ok", na.rm = TRUE),
    pct_missing_all_race_pct = mean(race_pct_sum_flag == "missing_all_race_pct", na.rm = TRUE),
    pct_outside_0_99_1_01 = mean(race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE),
    mean_race_pct_sum = mean(race_pct_sum, na.rm = TRUE),
    min_race_pct_sum = suppressWarnings(min(race_pct_sum, na.rm = TRUE)),
    p01_race_pct_sum = suppressWarnings(as.numeric(quantile(race_pct_sum, 0.01, na.rm = TRUE, names = FALSE))),
    median_race_pct_sum = median(race_pct_sum, na.rm = TRUE),
    p99_race_pct_sum = suppressWarnings(as.numeric(quantile(race_pct_sum, 0.99, na.rm = TRUE, names = FALSE))),
    max_race_pct_sum = suppressWarnings(max(race_pct_sum, na.rm = TRUE))
  )
]

for (v in names(race_share_qaqc)) {
  if (is.numeric(race_share_qaqc[[v]])) {
    race_share_qaqc[!is.finite(get(v)), (v) := NA_real_]
  }
}

race_share_qaqc_by_year <- merged_dt[
  ,
  .(
    n_rows = .N,
    pct_with_any_race_pct = mean(race_pct_nonmissing_n > 0, na.rm = TRUE),
    pct_missing_all_race_pct = mean(race_pct_sum_flag == "missing_all_race_pct", na.rm = TRUE),
    pct_outside_0_99_1_01 = mean(race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE),
    mean_race_pct_sum = mean(race_pct_sum, na.rm = TRUE),
    median_race_pct_sum = median(race_pct_sum, na.rm = TRUE)
  ),
  by = year
][order(year)]

race_share_problem_examples <- merged_dt[
  race_pct_sum_flag %in% c("missing_all_race_pct", "outside_0.99_1.01"),
  .(
    join_id,
    year,
    district_name = if ("district_name" %in% names(merged_dt)) district_name else NA_character_,
    race_pct_sum,
    race_pct_sum_flag,
    race_pct_nonmissing_n,
    enrollment_total,
    race_total_enrollment_race_sum = if ("race_total_enrollment_race_sum" %in% names(merged_dt)) race_total_enrollment_race_sum else NA_real_,
    race_total_enrollment_reported = if ("race_total_enrollment_reported" %in% names(merged_dt)) race_total_enrollment_reported else NA_real_
  )
][1:min(.N, 5000)]

# Coverage summary for the major analytic domains.
coverage_summary <- data.table(
  domain = c(
    "race_any_pct",
    "race_pct_sum_ok",
    "enrollment_total",
    "finance_rev_total_pp",
    "urban_rural_status",
    "nces_locale_group4",
    "pop_density_per_km2",
    "log_pop_density"
  ),
  variable = c(
    paste(race_pct_cols, collapse = ";"),
    "race_pct_sum_flag == ok",
    "enrollment_total",
    "rev_total_pp",
    "urban_rural_status",
    "nces_locale_group4",
    "pop_density_per_km2",
    "log_pop_density"
  ),
  pct_rows_present = c(
    mean(merged_dt$race_pct_nonmissing_n > 0, na.rm = TRUE),
    mean(merged_dt$race_pct_sum_flag == "ok", na.rm = TRUE),
    mean(!is.na(merged_dt$enrollment_total)),
    if ("rev_total_pp" %in% names(merged_dt)) mean(!is.na(merged_dt$rev_total_pp)) else NA_real_,
    if ("urban_rural_status" %in% names(merged_dt)) mean(!is.na(merged_dt$urban_rural_status)) else NA_real_,
    if ("nces_locale_group4" %in% names(merged_dt)) mean(!is.na(merged_dt$nces_locale_group4)) else NA_real_,
    if ("pop_density_per_km2" %in% names(merged_dt)) mean(!is.na(merged_dt$pop_density_per_km2)) else NA_real_,
    if ("log_pop_density" %in% names(merged_dt)) mean(!is.na(merged_dt$log_pop_density)) else NA_real_
  )
)

# Hard checks that should always pass.
if (length(race_pct_cols) == 0) {
  warning("No race pct_* columns were created or merged.")
}

n_bad_race_nonmissing <- merged_dt[
  !is.na(race_pct_sum) &
    (race_pct_sum < 0.99 | race_pct_sum > 1.01),
  .N
]

if (n_bad_race_nonmissing > 0) {
  warning(
    "Some rows have non-missing race shares that do not sum to approximately 1: ",
    n_bad_race_nonmissing,
    ". See ",
    out_race_problem_csv
  )
}

gc()

# ------------------------------------------------------------
# 6) DIAGNOSTICS
# ------------------------------------------------------------
race_key_var <- if ("pct_white" %in% names(merged_dt)) {
  "pct_white"
} else if ("race_total_enrollment_race_sum" %in% names(merged_dt)) {
  "race_total_enrollment_race_sum"
} else if ("total_enrollment_race_sum" %in% names(merged_dt)) {
  "total_enrollment_race_sum"
} else if ("enrollment_total" %in% names(merged_dt)) {
  "enrollment_total"
} else {
  NA_character_
}

finance_key_var <- if ("rev_total_pp" %in% names(merged_dt)) {
  "rev_total_pp"
} else if ("rev_total" %in% names(merged_dt)) {
  "rev_total"
} else if ("revenue_total" %in% names(merged_dt)) {
  "revenue_total"
} else if ("total_revenue" %in% names(merged_dt)) {
  "total_revenue"
} else {
  NA_character_
}

diag_overall <- data.table(
  metric = c(
    "n_rows",
    "n_districts",
    "year_min",
    "year_max",
    "pct_with_race",
    "pct_with_finance",
    "pct_with_both",
    "pct_with_urban_rural_status",
    "pct_with_nces_locale",
    "pct_with_pop_density",
    "pct_finance_expected_missing_2021_2023",
    "pct_with_enrollment_total",
    "pct_race_pct_sum_ok",
    "pct_race_pct_sum_missing_all",
    "pct_race_pct_sum_outside_0_99_1_01",
    "n_race_pct_sum_outside_0_99_1_01",
    "n_duplicate_i_cols"
  ),
  value = c(
    nrow(merged_dt),
    uniqueN(merged_dt$join_id),
    min(merged_dt$year, na.rm = TRUE),
    max(merged_dt$year, na.rm = TRUE),
    if (!is.na(race_key_var)) mean(!is.na(merged_dt[[race_key_var]])) else NA_real_,
    if (!is.na(finance_key_var)) mean(!is.na(merged_dt[[finance_key_var]])) else NA_real_,
    if (!is.na(race_key_var) && !is.na(finance_key_var)) {
      mean(!is.na(merged_dt[[race_key_var]]) & !is.na(merged_dt[[finance_key_var]]))
    } else {
      NA_real_
    },
    if ("urban_rural_status" %in% names(merged_dt)) mean(!is.na(merged_dt$urban_rural_status)) else NA_real_,
    if ("nces_locale_group4" %in% names(merged_dt)) mean(!is.na(merged_dt$nces_locale_group4)) else NA_real_,
    if ("pop_density_per_km2" %in% names(merged_dt)) mean(!is.na(merged_dt$pop_density_per_km2)) else NA_real_,
    if (!is.na(finance_key_var)) mean(merged_dt$year >= 2021 & is.na(merged_dt[[finance_key_var]])) else NA_real_,
    if ("enrollment_total" %in% names(merged_dt)) mean(!is.na(merged_dt$enrollment_total)) else NA_real_,
    if ("race_pct_sum_flag" %in% names(merged_dt)) mean(merged_dt$race_pct_sum_flag == "ok", na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(merged_dt)) mean(merged_dt$race_pct_sum_flag == "missing_all_race_pct", na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(merged_dt)) mean(merged_dt$race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(merged_dt)) sum(merged_dt$race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE) else NA_real_,
    length(grep("^i\\.", names(merged_dt), value = TRUE))
  )
)

diag_year <- merged_dt[
  ,
  .(
    n_rows = .N,
    n_districts = uniqueN(join_id),
    pct_with_race = if (!is.na(race_key_var)) mean(!is.na(get(race_key_var))) else NA_real_,
    pct_with_finance = if (!is.na(finance_key_var)) mean(!is.na(get(finance_key_var))) else NA_real_,
    pct_with_both = if (!is.na(race_key_var) && !is.na(finance_key_var)) {
      mean(!is.na(get(race_key_var)) & !is.na(get(finance_key_var)))
    } else {
      NA_real_
    },
    pct_with_urban_rural_status = if ("urban_rural_status" %in% names(merged_dt)) {
      mean(!is.na(urban_rural_status))
    } else {
      NA_real_
    },
    pct_with_nces_locale = if ("nces_locale_group4" %in% names(merged_dt)) {
      mean(!is.na(nces_locale_group4))
    } else {
      NA_real_
    },
    pct_with_pop_density = if ("pop_density_per_km2" %in% names(merged_dt)) {
      mean(!is.na(pop_density_per_km2))
    } else {
      NA_real_
    },
    pct_with_enrollment_total = if ("enrollment_total" %in% names(merged_dt)) {
      mean(!is.na(enrollment_total))
    } else {
      NA_real_
    },
    pct_race_pct_sum_ok = if ("race_pct_sum_flag" %in% names(merged_dt)) {
      mean(race_pct_sum_flag == "ok", na.rm = TRUE)
    } else {
      NA_real_
    },
    pct_race_pct_sum_missing_all = if ("race_pct_sum_flag" %in% names(merged_dt)) {
      mean(race_pct_sum_flag == "missing_all_race_pct", na.rm = TRUE)
    } else {
      NA_real_
    },
    pct_race_pct_sum_outside_0_99_1_01 = if ("race_pct_sum_flag" %in% names(merged_dt)) {
      mean(race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE)
    } else {
      NA_real_
    }
  ),
  by = year
][order(year)]

key_diag <- data.table(
  panel = c("master", "race", "finance", "merged"),
  rows = c(nrow(master_dt), nrow(race_dt), nrow(finance_dt), nrow(merged_dt)),
  districts = c(
    uniqueN(master_dt$join_id),
    uniqueN(race_dt$join_id),
    uniqueN(finance_dt$join_id),
    uniqueN(merged_dt$join_id)
  ),
  year_min = c(
    min(master_dt$year, na.rm = TRUE),
    min(race_dt$year, na.rm = TRUE),
    min(finance_dt$year, na.rm = TRUE),
    min(merged_dt$year, na.rm = TRUE)
  ),
  year_max = c(
    max(master_dt$year, na.rm = TRUE),
    max(race_dt$year, na.rm = TRUE),
    max(finance_dt$year, na.rm = TRUE),
    max(merged_dt$year, na.rm = TRUE)
  )
)

print(diag_overall)
print(diag_year)
print(key_diag)

# ------------------------------------------------------------
# 7) UNMATCHED EXAMPLES
# ------------------------------------------------------------
unmatched_examples <- merged_dt[
  (if (!is.na(race_key_var)) is.na(get(race_key_var)) else FALSE) |
    (if (!is.na(finance_key_var)) is.na(get(finance_key_var)) else FALSE),
  .(
    join_id,
    year,
    district_name = if ("district_name" %in% names(merged_dt)) district_name else NA_character_,
    has_race = if (!is.na(race_key_var)) !is.na(get(race_key_var)) else NA,
    has_finance = if (!is.na(finance_key_var)) !is.na(get(finance_key_var)) else NA,
    has_urban_rural = if ("urban_rural_status" %in% names(merged_dt)) !is.na(urban_rural_status) else NA,
    urban_rural_source = if ("urban_rural_source" %in% names(merged_dt)) urban_rural_source else NA_character_,
    has_density = if ("pop_density_per_km2" %in% names(merged_dt)) !is.na(pop_density_per_km2) else NA,
    has_enrollment_total = if ("enrollment_total" %in% names(merged_dt)) !is.na(enrollment_total) else NA,
    race_pct_sum = if ("race_pct_sum" %in% names(merged_dt)) race_pct_sum else NA_real_,
    race_pct_sum_flag = if ("race_pct_sum_flag" %in% names(merged_dt)) race_pct_sum_flag else NA_character_
  )
][1:min(.N, 1000)]

fwrite(diag_overall, out_diag_csv)
fwrite(diag_year, out_diag_year_csv)
fwrite(key_diag, out_key_diag_csv)
fwrite(unmatched_examples, out_unmatched_csv)
fwrite(race_share_qaqc, out_race_qa_csv)
fwrite(race_share_qaqc_by_year, sub("\\.csv$", "_by_year.csv", out_race_qa_csv))
fwrite(race_share_problem_examples, out_race_problem_csv)
fwrite(coverage_summary, out_coverage_csv)

gc()

# ------------------------------------------------------------
# 8) SAVE
# ------------------------------------------------------------
district_year_final_analytic_panel <- copy(merged_dt)

save(
  district_year_final_analytic_panel,
  diag_overall,
  diag_year,
  key_diag,
  unmatched_examples,
  race_share_qaqc,
  race_share_qaqc_by_year,
  race_share_problem_examples,
  coverage_summary,
  file = out_rdata
)

fwrite(district_year_final_analytic_panel, out_csv)

write_fst(
  as.data.frame(district_year_final_analytic_panel),
  out_fst,
  compress = 50
)

# ------------------------------------------------------------
# 9) FINAL SUMMARY
# ------------------------------------------------------------
cat("\n==================================================\n")
cat("DONE: FINAL ANALYTIC PANEL CREATED\n")
cat("==================================================\n")
cat("Rows:", nrow(merged_dt), "\n")
cat("Districts:", uniqueN(merged_dt$join_id), "\n")
cat("Years:", paste(range(merged_dt$year, na.rm = TRUE), collapse = " - "), "\n")
cat("Race key variable:", race_key_var, "\n")
cat("Finance key variable:", finance_key_var, "\n")
cat("Urban/rural column present:", "urban_rural_status" %in% names(merged_dt), "\n")
cat("NCES locale column present:", "nces_locale_group4" %in% names(merged_dt), "\n")
cat("Population density column present:", "pop_density_per_km2" %in% names(merged_dt), "\n")
cat("Enrollment total column present:", "enrollment_total" %in% names(merged_dt), "\n")
cat("Rows with race shares summing outside 0.99-1.01:", n_bad_race_nonmissing, "\n")
cat("Duplicate i.* columns remaining:", length(grep("^i\\.", names(merged_dt), value = TRUE)), "\n")
cat("Saved RData:", out_rdata, "\n")
cat("Saved CSV:", out_csv, "\n")
cat("Saved FST:", out_fst, "\n")
cat("Saved diagnostics:", out_diag_csv, "\n")
cat("Saved unmatched examples:", out_unmatched_csv, "\n")
cat("Saved race QA/QC:", out_race_qa_csv, "\n")
cat("Saved race share problem examples:", out_race_problem_csv, "\n")
cat("Saved coverage summary:", out_coverage_csv, "\n")

print(district_year_final_analytic_panel[1:min(10, .N)])

# ---------------------------------------------------------------
# #joining with district information
# ---------------------------------------------------------------

# ============================================================
# ADD CCD DISTRICT DIRECTORY VARIABLES
# TO FINAL HAZARD + NCES URBANICITY/DENSITY + RACE + FINANCE
# ANALYTIC PANEL
#
# Notes:
# - Reads from the final analytic panel produced by the previous merge/QC step:
#     SchoolDistricts/coexposure_outputs/final_analytic_panel/
#     district_year_final_analytic_panel.*
# - Preserves master row count with checked left joins.
# - Checks duplicate join_id-year keys before joining.
# - Keeps previously created race/finance/urbanicity/density fields intact.
# - Adds CCD directory variables with ccd_dir_* prefixes.
# - Includes directory-match diagnostics.
# - Includes exact-day accounting diagnostics for primary/supplementary hazard counts.
# - Saves directory-augmented final panel and all diagnostics.
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(educationdata)
})

gc()

# ------------------------------------------------------------
# 0) PATHS
# ------------------------------------------------------------
base_dir <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")
dir.create(final_dir, recursive = TRUE, showWarnings = FALSE)

# Input from previous final merge/QC step
in_rdata <- file.path(final_dir, "district_year_final_analytic_panel.RData")
in_fst   <- file.path(final_dir, "district_year_final_analytic_panel.fst")
in_csv   <- file.path(final_dir, "district_year_final_analytic_panel.csv")

# Directory-augmented outputs
out_rdata <- file.path(final_dir, "district_year_final_analytic_panel_directory.RData")
out_fst   <- file.path(final_dir, "district_year_final_analytic_panel_directory.fst")
out_csv   <- file.path(final_dir, "district_year_final_analytic_panel_directory.csv")

# CCD directory extract
out_dir_csv <- file.path(final_dir, "ccd_district_directory_2010_2023.csv")

# Diagnostics
out_diag_csv <- file.path(final_dir, "district_year_final_analytic_panel_directory_diagnostics.csv")
out_diag_year_csv <- file.path(final_dir, "district_year_final_analytic_panel_directory_diagnostics_by_year.csv")
out_key_diag_csv <- file.path(final_dir, "district_year_final_analytic_panel_directory_key_diagnostics.csv")
out_unmatched_dir_csv <- file.path(final_dir, "district_year_final_analytic_panel_directory_unmatched_examples.csv")
out_exact_day_qa_csv <- file.path(final_dir, "district_year_exact_day_accounting_qaqc.csv")
out_exact_day_problem_csv <- file.path(final_dir, "district_year_exact_day_accounting_problem_examples.csv")
out_supp_exact_day_qa_csv <- file.path(final_dir, "district_year_supp_exact_day_accounting_qaqc.csv")
out_supp_exact_day_problem_csv <- file.path(final_dir, "district_year_supp_exact_day_accounting_problem_examples.csv")

years_use <- 2010:2023

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_

  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))

  out
}

pick_first <- function(candidates, nm) {
  candidates <- tolower(as.character(candidates))
  nm_lower <- tolower(as.character(nm))

  hit <- candidates[candidates %in% nm_lower]
  if (length(hit) == 0) return(NA_character_)

  nm[match(hit[1], nm_lower)]
}

first_nonmissing <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) NA_character_ else x[1]
}

first_numeric_nonmissing <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else x[1]
}

drop_i_cols <- function(dt) {
  bad <- grep("^i\\.", names(dt), value = TRUE)

  if (length(bad) > 0) {
    message("Dropping duplicate i.* columns: ", length(bad))
    dt[, (bad) := NULL]
  }

  dt
}

check_unique_keys <- function(dt, keys, label, out_dir = final_dir, stop_on_duplicate = TRUE) {
  setDT(dt)

  dup <- dt[, .N, by = keys][N > 1]

  if (nrow(dup) > 0) {
    fname <- file.path(
      out_dir,
      paste0("CHECK_duplicate_keys_", gsub("[^A-Za-z0-9]+", "_", tolower(label)), ".csv")
    )

    fwrite(dup, fname)

    msg <- paste0(
      label,
      " has duplicate key rows on ",
      paste(keys, collapse = " + "),
      ". Wrote duplicate keys to: ",
      fname
    )

    if (stop_on_duplicate) stop(msg) else warning(msg)
  }

  invisible(dup)
}

left_join_checked <- function(x, y, by, label_y, out_dir = final_dir) {
  n_before <- nrow(x)

  check_unique_keys(y, keys = by, label = label_y, out_dir = out_dir)

  out <- merge(
    x,
    y,
    by = by,
    all.x = TRUE,
    sort = FALSE
  )

  if (nrow(out) != n_before) {
    stop(
      "Join with ",
      label_y,
      " changed row count from ",
      n_before,
      " to ",
      nrow(out),
      ". Check duplicate join keys."
    )
  }

  out
}

pick_panel_object <- function(env, preferred = character()) {
  objs <- ls(env)

  # Prefer explicitly named objects.
  for (obj in preferred) {
    if (obj %in% objs) {
      candidate <- tryCatch(as.data.table(copy(env[[obj]])), error = function(e) NULL)

      if (!is.null(candidate) && all(c("join_id", "year") %in% names(candidate))) {
        return(list(name = obj, dt = candidate))
      }
    }
  }

  # Otherwise use largest object with join_id + year.
  candidate_objs <- objs[vapply(objs, function(obj) {
    candidate <- tryCatch(as.data.table(copy(env[[obj]])), error = function(e) NULL)
    !is.null(candidate) && all(c("join_id", "year") %in% names(candidate))
  }, logical(1))]

  if (length(candidate_objs) == 0) {
    stop(
      "No usable panel object found. Need join_id and year. Objects available: ",
      paste(objs, collapse = ", ")
    )
  }

  candidate_info <- data.table(
    object = candidate_objs,
    nrow = vapply(candidate_objs, function(obj) nrow(as.data.table(env[[obj]])), integer(1))
  )

  obj_use <- candidate_info[which.max(nrow), object]

  list(name = obj_use, dt = as.data.table(copy(env[[obj_use]])))
}

read_final_panel <- function() {
  panel <- NULL
  loaded_from <- NA_character_

  if (file.exists(in_rdata)) {
    e <- new.env(parent = emptyenv())
    load(in_rdata, envir = e)

    picked <- pick_panel_object(
      e,
      preferred = c(
        "district_year_final_analytic_panel",
        "district_year_hazard_combo_urban_race_revenue",
        "district_year"
      )
    )

    panel <- picked$dt
    loaded_from <- paste0("RData object: ", picked$name)

  } else if (file.exists(in_fst)) {
    panel <- as.data.table(read_fst(in_fst))
    loaded_from <- "FST"

  } else if (file.exists(in_csv)) {
    panel <- fread(in_csv)
    loaded_from <- "CSV"
  }

  if (is.null(panel)) {
    stop(
      "Could not find input final analytic panel. Missing all of:\n",
      in_rdata, "\n",
      in_fst, "\n",
      in_csv
    )
  }

  message("Loaded final analytic panel from ", loaded_from, ".")

  setDT(panel)
  panel <- drop_i_cols(panel)

  if (!("join_id" %in% names(panel))) {
    id_guess <- pick_first(
      c("leaid", "ncesdistrictid", "district_id", "nces_id", "geoid"),
      names(panel)
    )
    if (is.na(id_guess)) stop("Could not identify district ID column.")
    setnames(panel, id_guess, "join_id")
  }

  if (!("year" %in% names(panel))) {
    stop("Input data must contain `year`.")
  }

  panel[, join_id := std_join_id(join_id)]
  panel[, year := as.integer(year)]
  panel <- panel[year %in% years_use & !is.na(join_id) & !is.na(year)]

  check_unique_keys(
    panel,
    keys = c("join_id", "year"),
    label = "input final analytic panel",
    out_dir = final_dir
  )

  panel
}

# ------------------------------------------------------------
# 2) READ FINAL ANALYTIC PANEL FROM PREVIOUS SECTION
# ------------------------------------------------------------
district_year <- read_final_panel()
n_input <- nrow(district_year)

cat("\nInput final analytic panel:\n")
cat("Rows: ", nrow(district_year), "\n", sep = "")
cat("Districts: ", uniqueN(district_year$join_id), "\n", sep = "")
cat("Years: ", paste(range(district_year$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("Duplicate i.* columns: ", length(grep("^i\\.", names(district_year), value = TRUE)), "\n", sep = "")

expected_from_previous <- c(
  "urban_rural_status",
  "nces_locale_group4",
  "pop_density_per_km2",
  "log_pop_density",
  "pct_white",
  "race_pct_sum",
  "race_pct_sum_flag",
  "enrollment_total",
  "rev_total_pp"
)

missing_expected <- setdiff(expected_from_previous, names(district_year))

if (length(missing_expected) > 0) {
  warning(
    "Input final panel is missing expected columns from previous merge/QC chunk: ",
    paste(missing_expected, collapse = ", ")
  )
}

gc()

# ------------------------------------------------------------
# 3) DOWNLOAD CCD DISTRICT DIRECTORY DATA
# ------------------------------------------------------------
dir_list <- lapply(years_use, function(yy) {
  message("Downloading CCD district directory: ", yy)

  x <- tryCatch(
    as.data.table(
      get_education_data(
        level = "school-districts",
        source = "ccd",
        topic = "directory",
        filters = list(year = yy),
        add_labels = TRUE,
        csv = TRUE
      )
    ),
    error = function(e) {
      message("  Failed for ", yy, ": ", conditionMessage(e))
      NULL
    }
  )

  if (is.null(x) || nrow(x) == 0) return(NULL)

  setnames(x, names(x), tolower(names(x)))

  id_col <- pick_first(
    c("leaid", "ncesdistrictid", "nces_id", "district_id", "agency_id"),
    names(x)
  )

  if (is.na(id_col)) {
    message("  No district ID detected for ", yy)
    return(NULL)
  }

  year_col <- pick_first(c("year", "school_year"), names(x))
  if (is.na(year_col)) {
    x[, year := as.integer(yy)]
  } else {
    x[, year := as.integer(get(year_col))]
  }

  x[, join_id := std_join_id(get(id_col))]
  x <- x[!is.na(join_id) & year %in% years_use]

  x
})

ccd_directory_raw <- rbindlist(dir_list, fill = TRUE)

if (nrow(ccd_directory_raw) == 0) {
  stop("No CCD directory data downloaded. Check educationdata package/API connection.")
}

setnames(ccd_directory_raw, names(ccd_directory_raw), tolower(names(ccd_directory_raw)))
ccd_directory_raw[, join_id := std_join_id(join_id)]
ccd_directory_raw[, year := as.integer(year)]
ccd_directory_raw <- ccd_directory_raw[!is.na(join_id) & year %in% years_use]

# ------------------------------------------------------------
# 4) CLEAN / SELECT DIRECTORY VARIABLES
# ------------------------------------------------------------
keep_candidates <- c(
  "join_id", "year",
  "leaid", "ncesdistrictid", "nces_id", "district_id", "agency_id",
  "lea_name", "agency_name", "name",
  "state", "state_name", "state_abbr", "fips",
  "lea_type", "agency_type", "district_type", "type",
  "urban_centric_locale", "urban_centric_locale_code",
  "locale", "locale_code", "ulocale", "ulocale_code",
  "charter", "charter_text",
  "supervisory_union_number",
  "county_name", "county_code",
  "cbsa", "csa",
  "latitude", "longitude",
  "lowest_grade_offered", "highest_grade_offered",
  "operational_status", "status"
)

type_like <- grep(
  "type|locale|status|charter|agency|lea|county|grade|union|cbsa|csa|state|fips",
  names(ccd_directory_raw),
  value = TRUE
)

keep_vars <- unique(c("join_id", "year", keep_candidates, type_like))
keep_vars <- intersect(keep_vars, names(ccd_directory_raw))

ccd_directory_keep <- ccd_directory_raw[, ..keep_vars]

# Collapse to one row per district-year if CCD directory returns duplicates.
dir_nonkey_pre <- setdiff(names(ccd_directory_keep), c("join_id", "year"))

dir_dups <- ccd_directory_keep[, .N, by = .(join_id, year)][N > 1]

if (nrow(dir_dups) > 0) {
  fwrite(
    dir_dups,
    file.path(final_dir, "CHECK_duplicate_keys_ccd_directory_before_collapse.csv")
  )

  ccd_directory_keep <- ccd_directory_keep[
    ,
    lapply(.SD, function(x) {
      if (is.numeric(x) || is.integer(x)) {
        first_numeric_nonmissing(x)
      } else {
        first_nonmissing(x)
      }
    }),
    by = .(join_id, year),
    .SDcols = dir_nonkey_pre
  ]

} else {
  ccd_directory_keep <- unique(ccd_directory_keep, by = c("join_id", "year"))
}

check_unique_keys(
  ccd_directory_keep,
  keys = c("join_id", "year"),
  label = "CCD directory keep",
  out_dir = final_dir
)

# Prefix directory variables to avoid overwriting existing final-panel columns.
dir_cols <- setdiff(names(ccd_directory_keep), c("join_id", "year"))

setnames(
  ccd_directory_keep,
  dir_cols,
  paste0("ccd_dir_", dir_cols)
)

fwrite(ccd_directory_keep, out_dir_csv)

cat("\nCCD directory extract:\n")
cat("Rows: ", nrow(ccd_directory_keep), "\n", sep = "")
cat("Districts: ", uniqueN(ccd_directory_keep$join_id), "\n", sep = "")
cat("Years: ", paste(range(ccd_directory_keep$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")

gc()

# ------------------------------------------------------------
# 5) JOIN DIRECTORY TO FINAL ANALYTIC PANEL
# ------------------------------------------------------------
district_year_with_directory <- left_join_checked(
  district_year,
  ccd_directory_keep,
  by = c("join_id", "year"),
  label_y = "CCD directory keep",
  out_dir = final_dir
)

district_year_with_directory <- drop_i_cols(district_year_with_directory)
setorder(district_year_with_directory, join_id, year)

if (nrow(district_year_with_directory) != n_input) {
  stop("Directory join changed input row count.")
}

check_unique_keys(
  district_year_with_directory,
  keys = c("join_id", "year"),
  label = "directory-augmented final analytic panel",
  out_dir = final_dir
)

# ------------------------------------------------------------
# 6) DIRECTORY MATCH DIAGNOSTICS
# ------------------------------------------------------------
dir_nonkey_cols <- setdiff(names(ccd_directory_keep), c("join_id", "year"))

preferred_match_cols <- intersect(
  c(
    "ccd_dir_agency_name",
    "ccd_dir_lea_name",
    "ccd_dir_name",
    "ccd_dir_leaid",
    "ccd_dir_ncesdistrictid"
  ),
  names(district_year_with_directory)
)

first_dir_col <- if (length(preferred_match_cols) > 0) {
  preferred_match_cols[1]
} else if (length(dir_nonkey_cols) > 0) {
  dir_nonkey_cols[1]
} else {
  NA_character_
}

district_year_with_directory[
  ,
  ccd_directory_matched := if (!is.na(first_dir_col)) {
    !is.na(get(first_dir_col))
  } else {
    FALSE
  }
]

diag_year <- district_year_with_directory[
  ,
  .(
    n_rows = as.integer(.N),
    n_districts = as.integer(uniqueN(join_id)),
    pct_matched_directory = mean(ccd_directory_matched, na.rm = TRUE),
    pct_with_urban_rural_status = if ("urban_rural_status" %in% names(.SD)) mean(!is.na(urban_rural_status)) else NA_real_,
    pct_with_nces_locale_existing = if ("nces_locale_group4" %in% names(.SD)) mean(!is.na(nces_locale_group4)) else NA_real_,
    pct_with_pop_density = if ("pop_density_per_km2" %in% names(.SD)) mean(!is.na(pop_density_per_km2)) else NA_real_,
    pct_with_race = if ("pct_white" %in% names(.SD)) mean(!is.na(pct_white)) else NA_real_,
    pct_with_enrollment_total = if ("enrollment_total" %in% names(.SD)) mean(!is.na(enrollment_total)) else NA_real_,
    pct_with_finance = if ("rev_total_pp" %in% names(.SD)) mean(!is.na(rev_total_pp)) else NA_real_
  ),
  by = year
][order(year)]

diag_overall <- data.table(
  metric = c(
    "input_rows",
    "output_rows",
    "input_districts",
    "output_districts",
    "ccd_directory_rows",
    "ccd_directory_districts",
    "year_min",
    "year_max",
    "pct_rows_matched_directory",
    "pct_with_urban_rural_status",
    "pct_with_nces_locale_existing",
    "pct_with_pop_density",
    "pct_with_race_pct_white",
    "pct_with_enrollment_total",
    "pct_with_finance_rev_total_pp",
    "pct_race_pct_sum_ok",
    "pct_race_pct_sum_missing_all",
    "pct_race_pct_sum_outside_0_99_1_01",
    "n_race_pct_sum_outside_0_99_1_01",
    "n_duplicate_i_cols"
  ),
  value = as.numeric(c(
    nrow(district_year),
    nrow(district_year_with_directory),
    uniqueN(district_year$join_id),
    uniqueN(district_year_with_directory$join_id),
    nrow(ccd_directory_keep),
    uniqueN(ccd_directory_keep$join_id),
    min(district_year_with_directory$year, na.rm = TRUE),
    max(district_year_with_directory$year, na.rm = TRUE),
    mean(district_year_with_directory$ccd_directory_matched, na.rm = TRUE),
    if ("urban_rural_status" %in% names(district_year_with_directory)) mean(!is.na(district_year_with_directory$urban_rural_status)) else NA_real_,
    if ("nces_locale_group4" %in% names(district_year_with_directory)) mean(!is.na(district_year_with_directory$nces_locale_group4)) else NA_real_,
    if ("pop_density_per_km2" %in% names(district_year_with_directory)) mean(!is.na(district_year_with_directory$pop_density_per_km2)) else NA_real_,
    if ("pct_white" %in% names(district_year_with_directory)) mean(!is.na(district_year_with_directory$pct_white)) else NA_real_,
    if ("enrollment_total" %in% names(district_year_with_directory)) mean(!is.na(district_year_with_directory$enrollment_total)) else NA_real_,
    if ("rev_total_pp" %in% names(district_year_with_directory)) mean(!is.na(district_year_with_directory$rev_total_pp)) else NA_real_,
    if ("race_pct_sum_flag" %in% names(district_year_with_directory)) mean(district_year_with_directory$race_pct_sum_flag == "ok", na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(district_year_with_directory)) mean(district_year_with_directory$race_pct_sum_flag == "missing_all_race_pct", na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(district_year_with_directory)) mean(district_year_with_directory$race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(district_year_with_directory)) sum(district_year_with_directory$race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE) else NA_real_,
    length(grep("^i\\.", names(district_year_with_directory), value = TRUE))
  ))
)

key_diag <- data.table(
  panel = c("input_final", "ccd_directory", "output_directory_augmented"),
  rows = c(
    nrow(district_year),
    nrow(ccd_directory_keep),
    nrow(district_year_with_directory)
  ),
  districts = c(
    uniqueN(district_year$join_id),
    uniqueN(ccd_directory_keep$join_id),
    uniqueN(district_year_with_directory$join_id)
  ),
  year_min = c(
    min(district_year$year, na.rm = TRUE),
    min(ccd_directory_keep$year, na.rm = TRUE),
    min(district_year_with_directory$year, na.rm = TRUE)
  ),
  year_max = c(
    max(district_year$year, na.rm = TRUE),
    max(ccd_directory_keep$year, na.rm = TRUE),
    max(district_year_with_directory$year, na.rm = TRUE)
  )
)

unmatched_directory_examples <- district_year_with_directory[
  ccd_directory_matched == FALSE,
  .(
    join_id,
    year,
    district_name = if ("district_name" %in% names(district_year_with_directory)) district_name else NA_character_,
    state_fips = if ("state_fips" %in% names(district_year_with_directory)) state_fips else NA_character_,
    urban_rural_status = if ("urban_rural_status" %in% names(district_year_with_directory)) urban_rural_status else NA_character_,
    has_race = if ("pct_white" %in% names(district_year_with_directory)) !is.na(pct_white) else NA,
    has_finance = if ("rev_total_pp" %in% names(district_year_with_directory)) !is.na(rev_total_pp) else NA,
    has_density = if ("pop_density_per_km2" %in% names(district_year_with_directory)) !is.na(pop_density_per_km2) else NA
  )
][1:min(.N, 5000)]

# ------------------------------------------------------------
# 7) EXACT-DAY ACCOUNTING QA
# ------------------------------------------------------------
exact_day_qaqc <- data.table()
exact_day_problem_examples <- data.table()

primary_exact_cols <- grep(
  "^primary_days_exactly_[0-9]+_hazards$",
  names(district_year_with_directory),
  value = TRUE
)

if (length(primary_exact_cols) > 0 && "n_days_observed" %in% names(district_year_with_directory)) {
  district_year_with_directory[
    ,
    primary_total_exact_days := rowSums(.SD, na.rm = TRUE),
    .SDcols = primary_exact_cols
  ]

  district_year_with_directory[
    ,
    primary_exact_day_diff := primary_total_exact_days - n_days_observed
  ]

  exact_day_qaqc <- district_year_with_directory[
    ,
    .(
      n_rows = .N,
      n_exact_day_mismatch = sum(primary_exact_day_diff != 0, na.rm = TRUE),
      pct_exact_day_mismatch = mean(primary_exact_day_diff != 0, na.rm = TRUE),
      min_diff = min(primary_exact_day_diff, na.rm = TRUE),
      max_diff = max(primary_exact_day_diff, na.rm = TRUE)
    )
  ]

  exact_day_problem_examples <- district_year_with_directory[
    primary_exact_day_diff != 0,
    .(
      join_id,
      year,
      district_name = if ("district_name" %in% names(district_year_with_directory)) district_name else NA_character_,
      n_days_observed,
      primary_total_exact_days,
      primary_exact_day_diff
    )
  ][1:min(.N, 5000)]

  if (nrow(exact_day_problem_examples) > 0) {
    warning(
      "Primary exact-day accounting mismatch detected. See: ",
      out_exact_day_problem_csv
    )
  }
}

supp_exact_day_qaqc <- data.table()
supp_exact_day_problem_examples <- data.table()

supp_exact_cols <- grep(
  "^supp_days_exactly_[0-9]+_hazards$",
  names(district_year_with_directory),
  value = TRUE
)

if (length(supp_exact_cols) > 0 && "n_days_observed" %in% names(district_year_with_directory)) {
  district_year_with_directory[
    ,
    supp_total_exact_days := rowSums(.SD, na.rm = TRUE),
    .SDcols = supp_exact_cols
  ]

  district_year_with_directory[
    ,
    supp_exact_day_diff := supp_total_exact_days - n_days_observed
  ]

  supp_exact_day_qaqc <- district_year_with_directory[
    ,
    .(
      n_rows = .N,
      n_exact_day_mismatch = sum(supp_exact_day_diff != 0, na.rm = TRUE),
      pct_exact_day_mismatch = mean(supp_exact_day_diff != 0, na.rm = TRUE),
      min_diff = min(supp_exact_day_diff, na.rm = TRUE),
      max_diff = max(supp_exact_day_diff, na.rm = TRUE)
    )
  ]

  supp_exact_day_problem_examples <- district_year_with_directory[
    supp_exact_day_diff != 0,
    .(
      join_id,
      year,
      district_name = if ("district_name" %in% names(district_year_with_directory)) district_name else NA_character_,
      n_days_observed,
      supp_total_exact_days,
      supp_exact_day_diff
    )
  ][1:min(.N, 5000)]

  if (nrow(supp_exact_day_problem_examples) > 0) {
    warning(
      "Supplementary exact-day accounting mismatch detected. See: ",
      out_supp_exact_day_problem_csv
    )
  }
}

# ------------------------------------------------------------
# 8) WRITE DIAGNOSTICS
# ------------------------------------------------------------
print(diag_overall)
print(diag_year)
print(key_diag)

if (nrow(exact_day_qaqc) > 0) print(exact_day_qaqc)
if (nrow(supp_exact_day_qaqc) > 0) print(supp_exact_day_qaqc)

fwrite(diag_overall, out_diag_csv)
fwrite(diag_year, out_diag_year_csv)
fwrite(key_diag, out_key_diag_csv)
fwrite(unmatched_directory_examples, out_unmatched_dir_csv)
fwrite(exact_day_qaqc, out_exact_day_qa_csv)
fwrite(exact_day_problem_examples, out_exact_day_problem_csv)
fwrite(supp_exact_day_qaqc, out_supp_exact_day_qa_csv)
fwrite(supp_exact_day_problem_examples, out_supp_exact_day_problem_csv)

gc()

# ------------------------------------------------------------
# 9) SAVE DIRECTORY-AUGMENTED PANEL
# ------------------------------------------------------------
district_year_final_analytic_panel_directory <- copy(district_year_with_directory)

save(
  district_year_final_analytic_panel_directory,
  ccd_directory_keep,
  diag_overall,
  diag_year,
  key_diag,
  unmatched_directory_examples,
  exact_day_qaqc,
  exact_day_problem_examples,
  supp_exact_day_qaqc,
  supp_exact_day_problem_examples,
  file = out_rdata
)

write_fst(
  as.data.frame(district_year_final_analytic_panel_directory),
  out_fst,
  compress = 50
)

fwrite(district_year_final_analytic_panel_directory, out_csv)

# ------------------------------------------------------------
# 10) FINAL SUMMARY
# ------------------------------------------------------------
cat("\n==================================================\n")
cat("DONE: DIRECTORY-AUGMENTED FINAL ANALYTIC PANEL CREATED\n")
cat("==================================================\n")
cat("Input rows:  ", nrow(district_year), "\n", sep = "")
cat("Output rows: ", nrow(district_year_final_analytic_panel_directory), "\n", sep = "")
cat("Districts:   ", uniqueN(district_year_final_analytic_panel_directory$join_id), "\n", sep = "")
cat("Years:       ", paste(range(district_year_final_analytic_panel_directory$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("Directory match rate: ", round(100 * diag_overall[metric == "pct_rows_matched_directory", value], 2), "%\n", sep = "")
cat("Urban/rural present:  ", "urban_rural_status" %in% names(district_year_final_analytic_panel_directory), "\n", sep = "")
cat("Race present:         ", "pct_white" %in% names(district_year_final_analytic_panel_directory), "\n", sep = "")
cat("Enrollment present:   ", "enrollment_total" %in% names(district_year_final_analytic_panel_directory), "\n", sep = "")
cat("Finance present:      ", "rev_total_pp" %in% names(district_year_final_analytic_panel_directory), "\n", sep = "")
cat("Duplicate i.* cols:   ", length(grep("^i\\.", names(district_year_final_analytic_panel_directory), value = TRUE)), "\n", sep = "")

if (nrow(exact_day_qaqc) > 0) {
  cat(
    "Primary exact-day mismatches: ",
    exact_day_qaqc$n_exact_day_mismatch,
    "\n",
    sep = ""
  )
}

if (nrow(supp_exact_day_qaqc) > 0) {
  cat(
    "Supplementary exact-day mismatches: ",
    supp_exact_day_qaqc$n_exact_day_mismatch,
    "\n",
    sep = ""
  )
}

cat("Saved joined RData:       ", out_rdata, "\n", sep = "")
cat("Saved joined FST:         ", out_fst, "\n", sep = "")
cat("Saved joined CSV:         ", out_csv, "\n", sep = "")
cat("Saved CCD directory:      ", out_dir_csv, "\n", sep = "")
cat("Saved diagnostics:        ", out_diag_csv, "\n", sep = "")
cat("Saved exact-day QA:       ", out_exact_day_qa_csv, "\n", sep = "")

print(district_year_final_analytic_panel_directory[1:min(10, .N)])


# ---------------------------------------------------------------
# #Join with finance gap data
# ---------------------------------------------------------------

# ============================================================
# JOIN DIRECTORY-AUGMENTED FINAL ANALYTIC PANEL
# WITH DISTRICT COST DATABASE 2025
#
# Notes:
# - Input comes from:
#     SchoolDistricts/coexposure_outputs/final_analytic_panel/
#     district_year_final_analytic_panel_directory.*
# - Outputs go to:
#     SchoolDistricts/coexposure_outputs/final_analytic_panel/
# - Preserves ALL rows in the directory-augmented final panel.
# - Checks duplicate join_id-year keys before joining.
# - Cleans and prefixes all DCD variables with dcd_*.
# - Protects ratio variables from divide-by-zero / non-finite values.
# - Adds overall, by-year, key, coverage, and unmatched diagnostics.
# - Carries through previous race/finance/urbanicity/density/CCD fields.
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
  library(fst)
})

gc()

# ------------------------------------------------------------
# 0) PATHS
# ------------------------------------------------------------
base_dir <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")
dir.create(final_dir, recursive = TRUE, showWarnings = FALSE)

# Input from CCD-directory-augmented final panel step
in_rdata <- file.path(final_dir, "district_year_final_analytic_panel_directory.RData")
in_fst   <- file.path(final_dir, "district_year_final_analytic_panel_directory.fst")
in_csv   <- file.path(final_dir, "district_year_final_analytic_panel_directory.csv")

# District Cost Database 2025 input
dcd_xlsx <- DCD_XLSX

# Outputs
out_rdata <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.RData")
out_fst   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.fst")
out_csv   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.csv")

out_dcd_clean_csv <- file.path(final_dir, "district_cost_database_2025_clean_2010_2023.csv")

# Diagnostics
out_diag_overall_csv <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd_diagnostics.csv")
out_diag_year_csv    <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd_diagnostics_by_year.csv")
out_key_diag_csv     <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd_key_diagnostics.csv")
out_coverage_csv     <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd_coverage_summary.csv")
out_unmatched_csv    <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd_unmatched_examples.csv")
out_dcd_duplicates_csv <- file.path(final_dir, "CHECK_duplicate_keys_dcd_before_collapse.csv")
out_dcd_duplicate_rows_csv <- file.path(final_dir, "CHECK_duplicate_rows_dcd_before_collapse.csv")
out_dcd_ratio_diag_csv <- file.path(final_dir, "district_cost_database_2025_ratio_diagnostics.csv")

years_use <- 2010:2023

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_

  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))

  out
}

clean_names <- function(nm) {
  nm <- tolower(as.character(nm))
  nm <- gsub("[^a-z0-9]+", "_", nm)
  nm <- gsub("^_|_$", "", nm)
  make.unique(nm, sep = "_")
}

pick_first <- function(candidates, nm) {
  candidates <- tolower(as.character(candidates))
  nm_lower <- tolower(as.character(nm))
  hit <- candidates[candidates %in% nm_lower]
  if (length(hit) == 0) return(NA_character_)
  nm[match(hit[1], nm_lower)]
}

safe_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- as.character(x)
  x <- gsub(",", "", x)
  x <- gsub("\\$", "", x)
  x <- gsub("%", "", x)
  x <- gsub("[^0-9.\\-]", "", x)
  x[x == ""] <- NA_character_
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

safe_ratio <- function(num, den) {
  num <- safe_num(num)
  den <- safe_num(den)
  out <- rep(NA_real_, length(num))
  ok <- is.finite(num) & is.finite(den) & den != 0
  out[ok] <- num[ok] / den[ok]
  out[!is.finite(out)] <- NA_real_
  out
}

first_nonmissing <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) NA_character_ else x[1]
}

mean_numeric_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else mean(x)
}

drop_i_cols <- function(dt) {
  bad <- grep("^i\\.", names(dt), value = TRUE)
  if (length(bad) > 0) {
    message("Dropping duplicate i.* columns: ", length(bad))
    dt[, (bad) := NULL]
  }
  dt
}

check_unique_keys <- function(dt, keys, label, out_dir = final_dir, stop_on_duplicate = TRUE) {
  setDT(dt)
  dup <- dt[, .N, by = keys][N > 1]

  if (nrow(dup) > 0) {
    fname <- file.path(
      out_dir,
      paste0("CHECK_duplicate_keys_", gsub("[^A-Za-z0-9]+", "_", tolower(label)), ".csv")
    )
    fwrite(dup, fname)

    msg <- paste0(
      label,
      " has duplicate key rows on ",
      paste(keys, collapse = " + "),
      ". Wrote duplicate keys to: ",
      fname
    )

    if (stop_on_duplicate) stop(msg) else warning(msg)
  }

  invisible(dup)
}

left_join_checked <- function(x, y, by, label_y, out_dir = final_dir) {
  n_before <- nrow(x)
  check_unique_keys(y, keys = by, label = label_y, out_dir = out_dir)

  out <- merge(
    x,
    y,
    by = by,
    all.x = TRUE,
    sort = FALSE
  )

  if (nrow(out) != n_before) {
    stop(
      "Join with ", label_y,
      " changed row count from ", n_before,
      " to ", nrow(out),
      ". Check duplicate join keys."
    )
  }

  out
}

pick_panel_object <- function(env, preferred = character()) {
  objs <- ls(env)

  for (obj in preferred) {
    if (obj %in% objs) {
      candidate <- tryCatch(as.data.table(copy(env[[obj]])), error = function(e) NULL)
      if (!is.null(candidate) && all(c("join_id", "year") %in% names(candidate))) {
        return(list(name = obj, dt = candidate))
      }
    }
  }

  candidate_objs <- objs[vapply(objs, function(obj) {
    candidate <- tryCatch(as.data.table(copy(env[[obj]])), error = function(e) NULL)
    !is.null(candidate) && all(c("join_id", "year") %in% names(candidate))
  }, logical(1))]

  if (length(candidate_objs) == 0) {
    stop(
      "No usable panel object found. Need join_id and year. Objects available: ",
      paste(objs, collapse = ", ")
    )
  }

  candidate_info <- data.table(
    object = candidate_objs,
    nrow = vapply(candidate_objs, function(obj) nrow(as.data.table(env[[obj]])), integer(1))
  )

  obj_use <- candidate_info[which.max(nrow), object]
  list(name = obj_use, dt = as.data.table(copy(env[[obj_use]])))
}

read_directory_panel <- function() {
  panel <- NULL
  loaded_from <- NA_character_

  if (file.exists(in_rdata)) {
    e <- new.env(parent = emptyenv())
    load(in_rdata, envir = e)

    picked <- pick_panel_object(
      e,
      preferred = c(
        "district_year_final_analytic_panel_directory",
        "district_year_with_directory",
        "district_year_final_analytic_panel",
        "district_year"
      )
    )

    panel <- picked$dt
    loaded_from <- paste0("RData object: ", picked$name)

  } else if (file.exists(in_fst)) {
    panel <- as.data.table(read_fst(in_fst))
    loaded_from <- "FST"

  } else if (file.exists(in_csv)) {
    panel <- fread(in_csv)
    loaded_from <- "CSV"
  }

  if (is.null(panel)) {
    stop(
      "Could not find directory-enhanced input panel. Missing all of:\n",
      in_rdata, "\n",
      in_fst, "\n",
      in_csv
    )
  }

  message("Loaded directory-enhanced final panel from ", loaded_from, ".")

  setDT(panel)
  panel <- drop_i_cols(panel)

  if (!("join_id" %in% names(panel))) {
    id_guess <- pick_first(
      c("leaid", "ncesdistrictid", "district_id", "nces_id", "geoid"),
      names(panel)
    )
    if (is.na(id_guess)) stop("Could not identify district ID column in input panel.")
    setnames(panel, id_guess, "join_id")
  }

  if (!("year" %in% names(panel))) {
    stop("Input panel must contain `year`.")
  }

  panel[, join_id := std_join_id(join_id)]
  panel[, year := as.integer(year)]
  panel <- panel[year %in% years_use & !is.na(join_id) & !is.na(year)]

  check_unique_keys(
    panel,
    keys = c("join_id", "year"),
    label = "input directory-enhanced final panel",
    out_dir = final_dir
  )

  panel
}

# ------------------------------------------------------------
# 2) READ DIRECTORY-ENHANCED FINAL ANALYTIC PANEL
# ------------------------------------------------------------
district_year <- read_directory_panel()
n_input <- nrow(district_year)

cat("\nInput directory-enhanced final panel:\n")
cat("Rows: ", nrow(district_year), "\n", sep = "")
cat("Districts: ", uniqueN(district_year$join_id), "\n", sep = "")
cat("Years: ", paste(range(district_year$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("Duplicate i.* columns: ", length(grep("^i\\.", names(district_year), value = TRUE)), "\n", sep = "")

expected_input_cols <- c(
  "urban_rural_status",
  "nces_locale_group4",
  "pop_density_per_km2",
  "log_pop_density",
  "pct_white",
  "race_pct_sum",
  "race_pct_sum_flag",
  "enrollment_total",
  "rev_total_pp",
  "ccd_directory_matched"
)
missing_expected <- setdiff(expected_input_cols, names(district_year))
if (length(missing_expected) > 0) {
  warning(
    "Input panel is missing expected columns from previous chunks: ",
    paste(missing_expected, collapse = ", ")
  )
}

gc()

# ------------------------------------------------------------
# 3) READ AND CLEAN DISTRICT COST DATABASE 2025
# ------------------------------------------------------------
# download the 2026 v6 District Cost Database and its codebook if they are missing.
# The 2026 file keeps the columns this code uses (leaid, year, enroll, ppcstot, predcost,
# fundinggap) and covers 2009-2023.
dir.create(DCD_DIR, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(dcd_xlsx)) download.file(DCD_URL, dcd_xlsx, mode = "wb")
if (!file.exists(DCD_CODEBOOK)) download.file(DCD_CODEBOOK_URL, DCD_CODEBOOK, mode = "wb")

if (!file.exists(dcd_xlsx)) {
  stop("Could not find the District Cost Database at: ", dcd_xlsx)  # file name
}

sheet_names <- excel_sheets(dcd_xlsx)
dcd_sheet <- if ("Data" %in% sheet_names) "Data" else sheet_names[1]
message("Reading DCD sheet: ", dcd_sheet)

dcd_raw <- as.data.table(read_excel(dcd_xlsx, sheet = dcd_sheet))
setnames(dcd_raw, names(dcd_raw), clean_names(names(dcd_raw)))

id_col <- pick_first(
  c("leaid", "lea_id", "ncesdistrictid", "nces_district_id", "district_id", "agency_id"),
  names(dcd_raw)
)
year_col <- pick_first(c("year", "school_year", "fiscal_year", "yr"), names(dcd_raw))

if (is.na(id_col)) stop("DCD file must contain a district ID column such as leaid.")
if (is.na(year_col)) stop("DCD file must contain a year column.")

dcd_raw[, join_id := std_join_id(get(id_col))]
dcd_raw[, year := as.integer(safe_num(get(year_col)))]
dcd_raw <- dcd_raw[year %in% years_use & !is.na(join_id) & !is.na(year)]

# Save duplicate diagnostics before collapsing.
dcd_dups <- dcd_raw[, .N, by = .(join_id, year)][N > 1]

if (nrow(dcd_dups) > 0) {
  fwrite(dcd_dups, out_dcd_duplicates_csv)

  dcd_dup_rows <- merge(
    dcd_raw,
    dcd_dups[, .(join_id, year)],
    by = c("join_id", "year"),
    all = FALSE,
    sort = FALSE
  )

  fwrite(dcd_dup_rows[1:min(.N, 5000)], out_dcd_duplicate_rows_csv)

  warning(
    "DCD has duplicate join_id-year rows. Collapsing numeric columns by mean and character columns by first nonmissing. See: ",
    out_dcd_duplicates_csv
  )

  nonkey_cols <- setdiff(names(dcd_raw), c("join_id", "year"))
  dcd_raw <- dcd_raw[
    ,
    lapply(.SD, function(x) {
      if (is.numeric(x) || is.integer(x) || is.logical(x)) {
        mean_numeric_nonmissing(x)
      } else {
        first_nonmissing(x)
      }
    }),
    by = .(join_id, year),
    .SDcols = nonkey_cols
  ]
}

check_unique_keys(
  dcd_raw,
  keys = c("join_id", "year"),
  label = "clean DCD before prefix",
  out_dir = final_dir
)

# Prefix DCD columns after preserving join keys.
dcd_cols <- setdiff(names(dcd_raw), c("join_id", "year"))
setnames(dcd_raw, dcd_cols, paste0("dcd_", dcd_cols))

# Remove accidental double-prefix if input already had dcd_* columns.
setnames(dcd_raw, names(dcd_raw), gsub("^dcd_dcd_", "dcd_", names(dcd_raw)))

# Numeric coercion for key DCD fields when present.
dcd_numeric_candidates <- grep(
  "fund|cost|cst|gap|enroll|pp|ratio|pct|percent|index|score|amount|total|pred|actual",
  names(dcd_raw),
  value = TRUE
)
dcd_numeric_candidates <- setdiff(dcd_numeric_candidates, c("join_id", "year"))

for (v in dcd_numeric_candidates) {
  # Only coerce if doing so creates at least some finite values or if already numeric.
  proposed <- safe_num(dcd_raw[[v]])
  if (is.numeric(dcd_raw[[v]]) || sum(is.finite(proposed), na.rm = TRUE) > 0) {
    dcd_raw[, (v) := proposed]
  }
}

# Derived DCD measures with denominator protection.
if (all(c("dcd_fundinggap", "dcd_predcost") %in% names(dcd_raw))) {
  dcd_raw[, dcd_funding_gap_pct_predcost := safe_ratio(dcd_fundinggap, dcd_predcost)]
}

if (all(c("dcd_ppcstot", "dcd_predcost") %in% names(dcd_raw))) {
  dcd_raw[, dcd_actual_to_required_ratio := safe_ratio(dcd_ppcstot, dcd_predcost)]
}

if (all(c("dcd_fundinggap", "dcd_enroll") %in% names(dcd_raw))) {
  dcd_raw[, dcd_total_funding_gap := safe_num(dcd_fundinggap) * safe_num(dcd_enroll)]
  dcd_raw[!is.finite(dcd_total_funding_gap), dcd_total_funding_gap := NA_real_]
}

# Match flag variable for diagnostics.
dcd_raw[, dcd_has_record := TRUE]

check_unique_keys(
  dcd_raw,
  keys = c("join_id", "year"),
  label = "clean DCD final",
  out_dir = final_dir
)

# DCD ratio QA.
dcd_ratio_diag <- data.table(
  metric = c(
    "dcd_rows",
    "dcd_districts",
    "dcd_year_min",
    "dcd_year_max",
    "n_duplicate_keys_before_collapse",
    "pct_with_funding_gap_pct_predcost",
    "pct_with_actual_to_required_ratio",
    "pct_with_total_funding_gap"
  ),
  value = as.numeric(c(
    nrow(dcd_raw),
    uniqueN(dcd_raw$join_id),
    min(dcd_raw$year, na.rm = TRUE),
    max(dcd_raw$year, na.rm = TRUE),
    nrow(dcd_dups),
    if ("dcd_funding_gap_pct_predcost" %in% names(dcd_raw)) mean(!is.na(dcd_raw$dcd_funding_gap_pct_predcost)) else NA_real_,
    if ("dcd_actual_to_required_ratio" %in% names(dcd_raw)) mean(!is.na(dcd_raw$dcd_actual_to_required_ratio)) else NA_real_,
    if ("dcd_total_funding_gap" %in% names(dcd_raw)) mean(!is.na(dcd_raw$dcd_total_funding_gap)) else NA_real_
  ))
)

fwrite(dcd_raw, out_dcd_clean_csv)
fwrite(dcd_ratio_diag, out_dcd_ratio_diag_csv)

cat("\nClean DCD retained:\n")
cat("Rows: ", nrow(dcd_raw), "\n", sep = "")
cat("Districts: ", uniqueN(dcd_raw$join_id), "\n", sep = "")
cat("Years: ", paste(range(dcd_raw$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("DCD duplicate keys before collapse: ", nrow(dcd_dups), "\n", sep = "")

gc()

# ------------------------------------------------------------
# 4) LEFT JOIN DCD: KEEP ALL DIRECTORY-ENHANCED PANEL ROWS
# ------------------------------------------------------------
district_year_dcd <- left_join_checked(
  district_year,
  dcd_raw,
  by = c("join_id", "year"),
  label_y = "clean DCD",
  out_dir = final_dir
)

district_year_dcd <- drop_i_cols(district_year_dcd)
setorder(district_year_dcd, join_id, year)

if (nrow(district_year_dcd) != n_input) {
  stop("DCD join changed input row count.")
}

check_unique_keys(
  district_year_dcd,
  keys = c("join_id", "year"),
  label = "DCD-augmented final analytic panel",
  out_dir = final_dir
)

if (!("dcd_has_record" %in% names(district_year_dcd))) {
  district_year_dcd[, dcd_has_record := FALSE]
} else {
  district_year_dcd[is.na(dcd_has_record), dcd_has_record := FALSE]
}

# ------------------------------------------------------------
# 5) DIAGNOSTICS
# ------------------------------------------------------------
dcd_nonkey_cols <- setdiff(names(dcd_raw), c("join_id", "year"))

dcd_value_cols <- intersect(
  c(
    "dcd_fundinggap",
    "dcd_predcost",
    "dcd_ppcstot",
    "dcd_enroll",
    "dcd_funding_gap_pct_predcost",
    "dcd_actual_to_required_ratio",
    "dcd_total_funding_gap"
  ),
  names(district_year_dcd)
)

diag_year <- district_year_dcd[
  ,
  .(
    n_rows = as.integer(.N),
    n_districts = as.integer(uniqueN(join_id)),
    n_matched_dcd = as.integer(sum(dcd_has_record == TRUE, na.rm = TRUE)),
    pct_matched_dcd = mean(dcd_has_record == TRUE, na.rm = TRUE),
    pct_with_race = if ("pct_white" %in% names(.SD)) mean(!is.na(pct_white)) else NA_real_,
    pct_with_enrollment_total = if ("enrollment_total" %in% names(.SD)) mean(!is.na(enrollment_total)) else NA_real_,
    pct_with_finance = if ("rev_total_pp" %in% names(.SD)) mean(!is.na(rev_total_pp)) else NA_real_,
    pct_with_urban_rural_status = if ("urban_rural_status" %in% names(.SD)) mean(!is.na(urban_rural_status)) else NA_real_,
    pct_with_pop_density = if ("pop_density_per_km2" %in% names(.SD)) mean(!is.na(pop_density_per_km2)) else NA_real_,
    pct_with_ccd_directory = if ("ccd_directory_matched" %in% names(.SD)) mean(ccd_directory_matched == TRUE, na.rm = TRUE) else NA_real_,
    mean_dcd_fundinggap = if ("dcd_fundinggap" %in% names(.SD)) mean(dcd_fundinggap, na.rm = TRUE) else NA_real_,
    mean_dcd_predcost = if ("dcd_predcost" %in% names(.SD)) mean(dcd_predcost, na.rm = TRUE) else NA_real_,
    mean_dcd_ppcstot = if ("dcd_ppcstot" %in% names(.SD)) mean(dcd_ppcstot, na.rm = TRUE) else NA_real_,
    mean_dcd_funding_gap_pct_predcost = if ("dcd_funding_gap_pct_predcost" %in% names(.SD)) mean(dcd_funding_gap_pct_predcost, na.rm = TRUE) else NA_real_,
    mean_dcd_actual_to_required_ratio = if ("dcd_actual_to_required_ratio" %in% names(.SD)) mean(dcd_actual_to_required_ratio, na.rm = TRUE) else NA_real_
  ),
  by = year
][order(year)]

# Convert NaN from all-missing means to NA.
for (v in names(diag_year)) {
  if (is.numeric(diag_year[[v]])) diag_year[!is.finite(get(v)), (v) := NA_real_]
}

diag_overall <- data.table(
  metric = c(
    "input_rows",
    "output_rows",
    "input_districts",
    "output_districts",
    "dcd_rows",
    "dcd_districts",
    "year_min",
    "year_max",
    "pct_rows_matched_dcd",
    "pct_rows_unmatched_dcd",
    "pct_with_race_pct_white",
    "pct_with_enrollment_total",
    "pct_with_finance_rev_total_pp",
    "pct_with_urban_rural_status",
    "pct_with_pop_density",
    "pct_with_ccd_directory_match",
    "pct_race_pct_sum_ok",
    "n_race_pct_sum_outside_0_99_1_01",
    "n_duplicate_i_cols",
    "n_dcd_columns_added"
  ),
  value = as.numeric(c(
    nrow(district_year),
    nrow(district_year_dcd),
    uniqueN(district_year$join_id),
    uniqueN(district_year_dcd$join_id),
    nrow(dcd_raw),
    uniqueN(dcd_raw$join_id),
    min(district_year_dcd$year, na.rm = TRUE),
    max(district_year_dcd$year, na.rm = TRUE),
    mean(district_year_dcd$dcd_has_record == TRUE, na.rm = TRUE),
    mean(district_year_dcd$dcd_has_record == FALSE, na.rm = TRUE),
    if ("pct_white" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$pct_white)) else NA_real_,
    if ("enrollment_total" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$enrollment_total)) else NA_real_,
    if ("rev_total_pp" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$rev_total_pp)) else NA_real_,
    if ("urban_rural_status" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$urban_rural_status)) else NA_real_,
    if ("pop_density_per_km2" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$pop_density_per_km2)) else NA_real_,
    if ("ccd_directory_matched" %in% names(district_year_dcd)) mean(district_year_dcd$ccd_directory_matched == TRUE, na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(district_year_dcd)) mean(district_year_dcd$race_pct_sum_flag == "ok", na.rm = TRUE) else NA_real_,
    if ("race_pct_sum_flag" %in% names(district_year_dcd)) sum(district_year_dcd$race_pct_sum_flag == "outside_0.99_1.01", na.rm = TRUE) else NA_real_,
    length(grep("^i\\.", names(district_year_dcd), value = TRUE)),
    length(dcd_nonkey_cols)
  ))
)

key_diag <- data.table(
  panel = c("input_directory_final", "dcd_clean", "output_directory_dcd"),
  rows = c(nrow(district_year), nrow(dcd_raw), nrow(district_year_dcd)),
  districts = c(uniqueN(district_year$join_id), uniqueN(dcd_raw$join_id), uniqueN(district_year_dcd$join_id)),
  year_min = c(min(district_year$year, na.rm = TRUE), min(dcd_raw$year, na.rm = TRUE), min(district_year_dcd$year, na.rm = TRUE)),
  year_max = c(max(district_year$year, na.rm = TRUE), max(dcd_raw$year, na.rm = TRUE), max(district_year_dcd$year, na.rm = TRUE))
)

coverage_summary <- rbindlist(
  list(
    data.table(domain = "DCD", variable = "dcd_has_record", pct_rows_present = mean(district_year_dcd$dcd_has_record == TRUE, na.rm = TRUE)),
    data.table(domain = "Race", variable = "pct_white", pct_rows_present = if ("pct_white" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$pct_white)) else NA_real_),
    data.table(domain = "Enrollment", variable = "enrollment_total", pct_rows_present = if ("enrollment_total" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$enrollment_total)) else NA_real_),
    data.table(domain = "Finance", variable = "rev_total_pp", pct_rows_present = if ("rev_total_pp" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$rev_total_pp)) else NA_real_),
    data.table(domain = "Urbanicity", variable = "urban_rural_status", pct_rows_present = if ("urban_rural_status" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$urban_rural_status)) else NA_real_),
    data.table(domain = "Density", variable = "pop_density_per_km2", pct_rows_present = if ("pop_density_per_km2" %in% names(district_year_dcd)) mean(!is.na(district_year_dcd$pop_density_per_km2)) else NA_real_),
    data.table(domain = "CCD directory", variable = "ccd_directory_matched", pct_rows_present = if ("ccd_directory_matched" %in% names(district_year_dcd)) mean(district_year_dcd$ccd_directory_matched == TRUE, na.rm = TRUE) else NA_real_)
  ),
  fill = TRUE
)

unmatched_examples <- district_year_dcd[
  dcd_has_record == FALSE,
  .(
    join_id,
    year,
    district_name = if ("district_name" %in% names(district_year_dcd)) district_name else NA_character_,
    state_fips = if ("state_fips" %in% names(district_year_dcd)) state_fips else NA_character_,
    urban_rural_status = if ("urban_rural_status" %in% names(district_year_dcd)) urban_rural_status else NA_character_,
    has_race = if ("pct_white" %in% names(district_year_dcd)) !is.na(pct_white) else NA,
    has_finance = if ("rev_total_pp" %in% names(district_year_dcd)) !is.na(rev_total_pp) else NA,
    has_density = if ("pop_density_per_km2" %in% names(district_year_dcd)) !is.na(pop_density_per_km2) else NA,
    ccd_directory_matched = if ("ccd_directory_matched" %in% names(district_year_dcd)) ccd_directory_matched else NA
  )
][1:min(.N, 5000)]

print(diag_overall)
print(diag_year)
print(key_diag)
print(coverage_summary)
print(dcd_ratio_diag)

cat("\nDCD columns added:\n")
print(dcd_nonkey_cols)

# ------------------------------------------------------------
# 6) SAVE OUTPUTS + DIAGNOSTICS
# ------------------------------------------------------------
district_year_final_analytic_panel_directory_dcd <- copy(district_year_dcd)

save(
  district_year_final_analytic_panel_directory_dcd,
  dcd_raw,
  diag_overall,
  diag_year,
  key_diag,
  coverage_summary,
  unmatched_examples,
  dcd_ratio_diag,
  file = out_rdata
)

write_fst(
  as.data.frame(district_year_final_analytic_panel_directory_dcd),
  out_fst,
  compress = 50
)

fwrite(district_year_final_analytic_panel_directory_dcd, out_csv)
fwrite(diag_overall, out_diag_overall_csv)
fwrite(diag_year, out_diag_year_csv)
fwrite(key_diag, out_key_diag_csv)
fwrite(coverage_summary, out_coverage_csv)
fwrite(unmatched_examples, out_unmatched_csv)

# dcd_raw and dcd_ratio_diag were already written above, but write again for safety.
fwrite(dcd_raw, out_dcd_clean_csv)
fwrite(dcd_ratio_diag, out_dcd_ratio_diag_csv)

gc()

# ------------------------------------------------------------
# 7) FINAL SUMMARY
# ------------------------------------------------------------
cat("\n==================================================\n")
cat("DONE: DCD-AUGMENTED FINAL ANALYTIC PANEL CREATED\n")
cat("==================================================\n")
cat("Input rows:  ", nrow(district_year), "\n", sep = "")
cat("Output rows: ", nrow(district_year_final_analytic_panel_directory_dcd), "\n", sep = "")
cat("Districts:   ", uniqueN(district_year_final_analytic_panel_directory_dcd$join_id), "\n", sep = "")
cat("Years:       ", paste(range(district_year_final_analytic_panel_directory_dcd$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("DCD match rate: ", round(100 * diag_overall[metric == "pct_rows_matched_dcd", value], 2), "%\n", sep = "")
cat("Race present:        ", "pct_white" %in% names(district_year_final_analytic_panel_directory_dcd), "\n", sep = "")
cat("Enrollment present:  ", "enrollment_total" %in% names(district_year_final_analytic_panel_directory_dcd), "\n", sep = "")
cat("Finance present:     ", "rev_total_pp" %in% names(district_year_final_analytic_panel_directory_dcd), "\n", sep = "")
cat("Urban/rural present: ", "urban_rural_status" %in% names(district_year_final_analytic_panel_directory_dcd), "\n", sep = "")
cat("CCD directory present:", "ccd_directory_matched" %in% names(district_year_final_analytic_panel_directory_dcd), "\n", sep = "")
cat("DCD columns added:   ", length(dcd_nonkey_cols), "\n", sep = "")
cat("Duplicate i.* cols:  ", length(grep("^i\\.", names(district_year_final_analytic_panel_directory_dcd), value = TRUE)), "\n", sep = "")
cat("Saved joined RData:  ", out_rdata, "\n", sep = "")
cat("Saved joined FST:    ", out_fst, "\n", sep = "")
cat("Saved joined CSV:    ", out_csv, "\n", sep = "")
cat("Saved diagnostics:   ", out_diag_overall_csv, "\n", sep = "")
cat("Saved cleaned DCD:   ", out_dcd_clean_csv, "\n", sep = "")

print(district_year_final_analytic_panel_directory_dcd[1:min(10, .N)])

