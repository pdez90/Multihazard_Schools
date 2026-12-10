# ============================================================
# 06_enrollment_race.R
# Urban Institute Education Data API: district enrollment by race 2010-2023
#
# Lifted from SchoolDistricts.Rmd ("#Download education data / #Race" lines 2763-3318).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (4 lines, each marked "# CHANGED").
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #Download education data / #Race  (Rmd lines 2763-3318)
# ---------------------------------------------------------------

# ============================================================
# DEBUG VERSION
# PULL DISTRICT-LEVEL VULNERABILITY METRICS FROM educationdata
# 2010-2023 ONLY
#
# PULLS:
#   1) CCD enrollment by race/ethnicity
#   2) CCD total enrollment (gold standard denominator)
#
# OUTPUT:
#   district-year race-specific counts + shares using gold-standard total enrollment
#
# DEBUG GOALS:
#   - verify sex/grade/race labels in race endpoint
#   - verify total-grade/total-sex filtering worked
#   - verify gold-standard total enrollment is present after merge
#   - compare race-sum diagnostic vs gold-standard total
# ============================================================

suppressPackageStartupMessages({
  library(educationdata)
  library(data.table)
  library(dplyr)
  library(stringr)
  library(readr)
})

options(download.file.method = "libcurl")

years_use <- 2010:2023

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
safe_num <- function(x) {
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
# HELPER: map race labels
# ---------------------------
map_race_group <- function(x) {
  x_low <- str_to_lower(x)

  fifelse(
    str_detect(x_low, "white"), "white",
    fifelse(
      str_detect(x_low, "black|african"), "black",
      fifelse(
        str_detect(x_low, "hisp"), "hispanic",
        fifelse(
          str_detect(x_low, "asian"), "asian",
          fifelse(
            str_detect(x_low, "native.*hawai|pacific"), "nhpi",
            fifelse(
              str_detect(x_low, "american indian|alaska"), "aian",
              fifelse(
                str_detect(x_low, "two or more|mult"), "multiracial",
                "other"
              )
            )
          )
        )
      )
    )
  )
}

# ============================================================
# 1) CCD ENROLLMENT BY RACE / ETHNICITY
# ============================================================
cat("\n==================================================\n")
cat("STEP 1: PULL RACE ENDPOINT\n")
cat("==================================================\n")

enroll_raw <- get_education_data(
  level = "school-districts",
  source = "ccd",
  topic = "enrollment",
  subtopic = "race",
  filters = list(year = years_use),
  add_labels = TRUE,
  csv = TRUE
)

enroll_dt <- as.data.table(enroll_raw)

cat("Race endpoint rows:", nrow(enroll_dt), "\n")
cat("Race endpoint cols:", ncol(enroll_dt), "\n")
cat("First 30 columns:\n")
print(head(names(enroll_dt), 30))

# ---------------------------
# Identify key fields
# ---------------------------
id_var <- pick_first(names(enroll_dt), c("leaid", "nceslea", "agency_id"))
year_var <- pick_first(names(enroll_dt), c("year", "school_year"))
race_var <- pick_first(names(enroll_dt), c("race", "race_ethnicity", "raceethnicity"))
sex_var <- pick_first(names(enroll_dt), c("sex", "sex_label"))
grade_var <- pick_first(names(enroll_dt), c("grade", "grade_label"))
val_var <- pick_first(names(enroll_dt), c("enrollment", "students", "student_count", "count"))

cat("\nDetected race endpoint fields:\n")
print(list(
  id_var = id_var,
  year_var = year_var,
  race_var = race_var,
  sex_var = sex_var,
  grade_var = grade_var,
  val_var = val_var
))

if (is.na(id_var)) stop("Could not find district ID variable in race enrollment pull.")
if (is.na(year_var)) stop("Could not find year variable in race enrollment pull.")
if (is.na(race_var)) stop("Could not find race variable in race enrollment pull.")
if (is.na(sex_var)) stop("Could not find sex variable in race enrollment pull.")
if (is.na(grade_var)) stop("Could not find grade variable in race enrollment pull.")
if (is.na(val_var)) stop("Could not identify enrollment count variable in race enrollment pull.")

# ---------------------------
# Standardize fields
# ---------------------------
enroll_dt[, join_id := std_join_id(get(id_var))]
enroll_dt[, year := as.integer(get(year_var))]
enroll_dt[, race_raw := as.character(get(race_var))]
enroll_dt[, sex_raw := str_to_lower(trimws(as.character(get(sex_var))))]
enroll_dt[, grade_raw := str_to_lower(trimws(as.character(get(grade_var))))]
enroll_dt[, enroll_n := safe_num(get(val_var))]

sex_levels <- sort(unique(enroll_dt$sex_raw))
grade_levels <- sort(unique(enroll_dt$grade_raw))
race_levels <- sort(unique(enroll_dt$race_raw))

cat("\nUnique sex labels:\n")
print(sex_levels)

cat("\nUnique grade labels:\n")
print(grade_levels)

cat("\nUnique race labels:\n")
print(race_levels)

# ---------------------------
# Keep TOTAL sex only
# ---------------------------
sex_exact_candidates <- c("total", "all", "overall", "both", "combined", "all students")
sex_exact_match <- sex_levels[sex_levels %in% sex_exact_candidates]

if (length(sex_exact_match) >= 1) {
  cat("\nUsing exact sex total labels:\n")
  print(sex_exact_match)
  enroll_dt <- enroll_dt[sex_raw %in% sex_exact_match]
} else {
  cat("\nNo exact total sex label found; using regex fallback.\n")
  enroll_dt <- enroll_dt[
    str_detect(sex_raw, "total|all|overall|both|combined|all students")
  ]
}

# ---------------------------
# Keep TOTAL grade only
# ---------------------------
grade_exact_candidates <- c("total", "all", "overall", "all grades", "ungraded total")
grade_exact_match <- grade_levels[grade_levels %in% grade_exact_candidates]

if (length(grade_exact_match) >= 1) {
  cat("\nUsing exact grade total labels:\n")
  print(grade_exact_match)
  enroll_dt <- enroll_dt[grade_raw %in% grade_exact_match]
} else {
  cat("\nNo exact total grade label found; using regex fallback.\n")
  enroll_dt <- enroll_dt[
    str_detect(grade_raw, "total|all|overall|all grades|ungraded total")
  ]
}

cat("\nRows after total-sex and total-grade filtering:", nrow(enroll_dt), "\n")
cat("Unique retained sex labels:\n")
print(sort(unique(enroll_dt$sex_raw)))
cat("Unique retained grade labels:\n")
print(sort(unique(enroll_dt$grade_raw)))

if (nrow(enroll_dt) == 0) {
  stop("After filtering to total sex and total grade, no rows remained.")
}

# ---------------------------
# Drop Total race and Unknown race
# ---------------------------
cat("\nDropping raw race labels 'Total' and 'Unknown' before mapping.\n")
enroll_dt <- enroll_dt[
  !str_to_lower(trimws(race_raw)) %in% c("total", "unknown")
]

cat("Unique retained raw race labels after dropping Total/Unknown:\n")
print(sort(unique(enroll_dt$race_raw)))

# ---------------------------
# Harmonize race labels
# ---------------------------
enroll_dt[, race_grp := map_race_group(race_raw)]

cat("\nMapped race groups:\n")
print(sort(unique(enroll_dt$race_grp)))

# ---------------------------
# Aggregate to district-year-race
# ---------------------------
enroll_race <- enroll_dt[
  !is.na(join_id) & !is.na(year) & !is.na(enroll_n) & !is.na(race_grp),
  .(enrollment = sum(enroll_n, na.rm = TRUE)),
  by = .(join_id, year, race_grp)
]

cat("\nRows in enroll_race:", nrow(enroll_race), "\n")
cat("Unique districts in enroll_race:", uniqueN(enroll_race$join_id), "\n")
cat("Year range in enroll_race:", paste(range(enroll_race$year, na.rm = TRUE), collapse = " - "), "\n")

# ---------------------------
# Wide format
# ---------------------------
enroll_wide <- dcast(
  enroll_race,
  join_id + year ~ race_grp,
  value.var = "enrollment",
  fill = 0
)

expected_race_cols <- c(
  "white", "black", "hispanic", "asian",
  "nhpi", "aian", "multiracial", "other"
)

missing_race_cols <- setdiff(expected_race_cols, names(enroll_wide))
for (cc in missing_race_cols) {
  enroll_wide[, (cc) := 0]
}

setcolorder(enroll_wide, c("join_id", "year", expected_race_cols))

race_cols <- expected_race_cols
enroll_wide[, total_enrollment_race_sum := rowSums(.SD, na.rm = TRUE), .SDcols = race_cols]

cat("\nRows in enroll_wide:", nrow(enroll_wide), "\n")
cat("Unique districts in enroll_wide:", uniqueN(enroll_wide$join_id), "\n")
cat("Largest race-sum totals before merge:\n")
print(
  enroll_wide[order(-total_enrollment_race_sum)][
    1:20, .(join_id, year, total_enrollment_race_sum)
  ]
)

# ============================================================
# 2) CCD TOTAL ENROLLMENT (GOLD STANDARD)
# ============================================================
cat("\n==================================================\n")
cat("STEP 2: PULL GOLD-STANDARD TOTAL ENROLLMENT\n")
cat("==================================================\n")

true_raw <- get_education_data(
  level = "school-districts",
  source = "ccd",
  topic = "enrollment",
  filters = list(year = years_use),
  add_labels = TRUE,
  csv = TRUE
)

true_dt <- as.data.table(true_raw)

cat("Gold-standard endpoint rows:", nrow(true_dt), "\n")
cat("Gold-standard endpoint cols:", ncol(true_dt), "\n")
cat("First 30 columns:\n")
print(head(names(true_dt), 30))

id_var_true    <- pick_first(names(true_dt), c("leaid", "nceslea", "agency_id"))
year_var_true  <- pick_first(names(true_dt), c("year", "school_year"))
val_var_true   <- pick_first(names(true_dt), c("enrollment", "students", "student_count", "count"))
grade_var_true <- pick_first(names(true_dt), c("grade", "grade_label"))
sex_var_true   <- pick_first(names(true_dt), c("sex", "sex_label"))
race_var_true  <- pick_first(names(true_dt), c("race", "race_ethnicity", "raceethnicity"))

cat("\nDetected gold-standard fields:\n")
print(list(
  id_var_true = id_var_true,
  year_var_true = year_var_true,
  val_var_true = val_var_true,
  grade_var_true = grade_var_true,
  sex_var_true = sex_var_true,
  race_var_true = race_var_true
))

if (is.na(id_var_true)) stop("Could not find district ID variable in gold-standard enrollment pull.")
if (is.na(year_var_true)) stop("Could not find year variable in gold-standard enrollment pull.")
if (is.na(val_var_true)) stop("Could not find enrollment variable in gold-standard enrollment pull.")
if (is.na(grade_var_true)) stop("Could not find grade variable in gold-standard enrollment pull.")
if (is.na(sex_var_true)) stop("Could not find sex variable in gold-standard enrollment pull.")
if (is.na(race_var_true)) stop("Could not find race variable in gold-standard enrollment pull.")

true_dt[, join_id := std_join_id(get(id_var_true))]
true_dt[, year := as.integer(get(year_var_true))]
true_dt[, enrollment_total_raw := safe_num(get(val_var_true))]
true_dt[, grade_true_raw := str_to_lower(trimws(as.character(get(grade_var_true))))]
true_dt[, sex_true_raw   := str_to_lower(trimws(as.character(get(sex_var_true))))]
true_dt[, race_true_raw  := str_to_lower(trimws(as.character(get(race_var_true))))]

cat("\nUnique grade labels in gold-standard pull:\n")
print(sort(unique(true_dt$grade_true_raw)))

cat("\nUnique sex labels in gold-standard pull:\n")
print(sort(unique(true_dt$sex_true_raw)))

cat("\nUnique race labels in gold-standard pull:\n")
print(sort(unique(true_dt$race_true_raw)))

# KEEP THE SINGLE ALL-STUDENTS ROW USING LABELS
true_dt <- true_dt[
  grade_true_raw == "total" &
  sex_true_raw   == "total" &
  race_true_raw  == "total"
]

cat("\nRows remaining after gold-standard total filters:", nrow(true_dt), "\n")

if (nrow(true_dt) == 0) {
  stop("Gold-standard total enrollment filter removed all rows.")
}

cat("\nGold-standard raw summary after total filters:\n")
print(true_dt[, .(
  n_rows = .N,
  n_missing_join_id = sum(is.na(join_id)),
  n_missing_year = sum(is.na(year)),
  n_missing_enrollment = sum(is.na(enrollment_total_raw))
)])

# one row per district-year should remain, but aggregate defensively
true_dt <- true_dt[
  !is.na(join_id) & !is.na(year) & !is.na(enrollment_total_raw),
  .(enrollment_total = sum(enrollment_total_raw, na.rm = TRUE)),
  by = .(join_id, year)
]

cat("\nGold-standard summary after aggregation:\n")
print(true_dt[, .(
  n_rows = .N,
  n_districts = uniqueN(join_id),
  min_year = min(year, na.rm = TRUE),
  max_year = max(year, na.rm = TRUE),
  mean_total = mean(enrollment_total, na.rm = TRUE),
  median_total = median(enrollment_total, na.rm = TRUE),
  max_total = max(enrollment_total, na.rm = TRUE)
)])

cat("\nLargest gold-standard totals before merge:\n")
print(
  true_dt[order(-enrollment_total)][
    1:20, .(join_id, year, enrollment_total)
  ]
)

# ============================================================
# 3) MERGE GOLD-STANDARD TOTALS INTO RACE FILE
# ============================================================
cat("\n==================================================\n")
cat("STEP 3: MERGE RACE DATA WITH GOLD-STANDARD TOTALS\n")
cat("==================================================\n")

enroll_wide <- merge(
  enroll_wide,
  true_dt,
  by = c("join_id", "year"),
  all.x = TRUE
)

cat("Rows after merge:", nrow(enroll_wide), "\n")
cat("Share with non-missing gold-standard total:",
    mean(!is.na(enroll_wide$enrollment_total)), "\n")

# ============================================================
# 4) COMPUTE SHARES USING GOLD-STANDARD TOTAL ENROLLMENT
# ============================================================
for (cc in race_cols) {
  pct_name <- paste0("pct_", cc)
  enroll_wide[, (pct_name) := fifelse(
    enrollment_total > 0,
    get(cc) / enrollment_total,
    NA_real_
  )]
}

pct_cols <- paste0("pct_", race_cols)
enroll_wide[, race_share_sum := rowSums(.SD, na.rm = TRUE), .SDcols = pct_cols]

# ============================================================
# 5) DIAGNOSTICS AGAINST GOLD STANDARD
# ============================================================
cat("\n==================================================\n")
cat("STEP 4: DIAGNOSTICS\n")
cat("==================================================\n")

enroll_wide[, ratio_race_sum_to_total := fifelse(
  enrollment_total > 0,
  total_enrollment_race_sum / enrollment_total,
  NA_real_
)]

enroll_wide[, diff_race_sum_minus_total := total_enrollment_race_sum - enrollment_total]

cmp_overall <- enroll_wide[
  ,
  .(
    n = .N,
    n_missing_gold = sum(is.na(enrollment_total)),
    pct_gold_present = mean(!is.na(enrollment_total)),
    mean_ratio = mean(ratio_race_sum_to_total, na.rm = TRUE),
    median_ratio = median(ratio_race_sum_to_total, na.rm = TRUE),
    mean_diff = mean(diff_race_sum_minus_total, na.rm = TRUE),
    median_diff = median(diff_race_sum_minus_total, na.rm = TRUE),
    max_abs_diff = if (all(is.na(diff_race_sum_minus_total))) NA_real_ else max(abs(diff_race_sum_minus_total), na.rm = TRUE),
    mean_share_sum = mean(race_share_sum, na.rm = TRUE),
    median_share_sum = median(race_share_sum, na.rm = TRUE)
  )
]

cat("\nOverall comparison:\n")
print(cmp_overall)

diag_year <- enroll_wide[
  !is.na(enrollment_total),
  .(
    n_districts = uniqueN(join_id),
    mean_enrollment_total = mean(enrollment_total, na.rm = TRUE),
    median_enrollment_total = median(enrollment_total, na.rm = TRUE),
    max_enrollment_total = max(enrollment_total, na.rm = TRUE),
    mean_race_sum = mean(total_enrollment_race_sum, na.rm = TRUE),
    median_race_sum = median(total_enrollment_race_sum, na.rm = TRUE),
    mean_ratio = mean(ratio_race_sum_to_total, na.rm = TRUE),
    median_ratio = median(ratio_race_sum_to_total, na.rm = TRUE),
    mean_share_sum = mean(race_share_sum, na.rm = TRUE),
    median_share_sum = median(race_share_sum, na.rm = TRUE)
  ),
  by = year
][order(year)]

cat("\nBy-year diagnostics:\n")
print(diag_year)

cat("\nLargest district-year GOLD-STANDARD totals:\n")
print(
  enroll_wide[order(-enrollment_total)][
    1:20, .(
      join_id, year, enrollment_total,
      total_enrollment_race_sum, ratio_race_sum_to_total, race_share_sum
    )
  ]
)

cat("\nLargest absolute differences between race-sum and gold-standard totals:\n")
print(
  enroll_wide[
    !is.na(enrollment_total)
  ][order(-abs(diff_race_sum_minus_total))][
    1:50,
    .(
      join_id, year,
      enrollment_total,
      total_enrollment_race_sum,
      diff = diff_race_sum_minus_total,
      ratio = ratio_race_sum_to_total,
      race_share_sum
    )
  ]
)

cat("\nSummary of race_share_sum:\n")
print(summary(enroll_wide$race_share_sum))

cat("\nSummary of ratio_race_sum_to_total:\n")
print(summary(enroll_wide$ratio_race_sum_to_total))

# ============================================================
# 6) FINAL CLEAN OUTPUT
# ============================================================
# For analysis, use enrollment_total as the true district-year total enrollment.
# Use total_enrollment_race_sum only as a diagnostic.
final_cols <- c(
  "join_id", "year",
  "enrollment_total",
  "total_enrollment_race_sum",
  race_cols,
  pct_cols,
  "race_share_sum",
  "ratio_race_sum_to_total",
  "diff_race_sum_minus_total"
)

enroll_clean <- copy(enroll_wide[, ..final_cols])

# ============================================================
# 7) SAVE
# ============================================================
save(
  enroll_clean,
  enroll_race,
  diag_year,
  cmp_overall,
  sex_levels,
  grade_levels,
  race_levels,
  file = file.path(DERIVED_DIR, "educationdata_enrollment_race_2010_2023.RData")  # CHANGED: path from R/00_config.R
)

fwrite(
  enroll_clean,
  file.path(DERIVED_DIR, "educationdata_enrollment_race_2010_2023.csv")  # CHANGED: path from R/00_config.R
)

fwrite(
  diag_year,
  file.path(DERIVED_DIR, "educationdata_enrollment_race_2010_2023_diagnostics.csv")  # CHANGED: path from R/00_config.R
)

fwrite(
  cmp_overall,
  file.path(DERIVED_DIR, "educationdata_enrollment_race_2010_2023_overall_comparison.csv")  # CHANGED: path from R/00_config.R
)

cat("\nDONE: district-year race-specific enrollment saved.\n")
cat("Use enrollment_total as the true district-year total enrollment.\n")
cat("Use total_enrollment_race_sum only as a diagnostic.\n")
