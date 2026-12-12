# ============================================================
# 13c_florida.R
# State facility case study: Florida
#
# Lifted from SchoolDistricts.Rmd ("#Florida" lines 16847-17788).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (lines marked "# CHANGED").
#   - It reads the state facility files from data/raw/state_facilities/florida.
#   - It reads the FISH .xls workbook (May 2026 snapshot) instead of a CSV export. A new
#     block finds the header row and keeps the column names the Rmd expected.
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #Florida  (Rmd lines 16847-17788)
# ---------------------------------------------------------------

# ============================================================
# FLORIDA-ONLY CASE STUDY
# Facility age + climate hazards + maps/figures/tables
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(stringr)
  library(ggplot2)
  library(fst)
  library(sf)
  library(viridis)
  library(patchwork)
  library(stringdist)
})

# ------------------------------------------------------------
# 0) PATHS
# ------------------------------------------------------------

base_dir <- DERIVED_DIR  # CHANGED: path from R/00_config.R

final_dir <- file.path(
  base_dir,
  COEXP_SUBDIR,  # CHANGED: folder depends on OZONE_MAIN
  "final_analytic_panel"
)

panel_rdata <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.RData")
panel_fst   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.fst")
panel_csv   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.csv")

district_panel_rdata <- file.path(base_dir, "district_saipe_panel_final.RData")
fl_file <- FL_FACILITIES_CSV  # CHANGED: path from R/00_config.R

out_dir <- file.path(RESULTS_FINAL_DIR, "florida_infrastructure_case_study_FINAL")
tables_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
objects_dir <- file.path(out_dir, "objects")

for (dd in c(out_dir, tables_dir, fig_dir, objects_dir)) {
  dir.create(dd, recursive = TRUE, showWarnings = FALSE)
}

hazard_avg_year_start <- as.integer(ANALYSIS_START)
hazard_avg_year_end <- as.integer(ANALYSIS_END)

if (!any(file.exists(c(panel_rdata, panel_fst, panel_csv)))) {
  stop("No final analytic panel found in: ", final_dir)
}
if (!file.exists(fl_file)) stop("Florida file not found: ", fl_file)
if (!file.exists(district_panel_rdata)) stop("Geometry file not found: ", district_panel_rdata)

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------

safe_num <- function(x) {
  if (is.numeric(x) || is.integer(x)) {
    out <- as.numeric(x)
  } else {
    x <- as.character(x)
    x <- gsub(",", "", x)
    x <- gsub("\\$", "", x)
    x <- gsub("%", "", x)
    x <- gsub("[^0-9\\.\\-]", "", x)
    x[x == ""] <- NA_character_
    out <- suppressWarnings(as.numeric(x))
  }
  out[!is.finite(out)] <- NA_real_
  out
}

std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

clean_fl_name <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("&", " and ", x)
  x <- gsub("'", "", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("\\bcounty\\b|\\bpublic\\b|\\bschools\\b|\\bschool\\b|\\bdistrict\\b", " ", x)
  x <- gsub("\\bboard\\b|\\beducation\\b|\\bof\\b|\\bthe\\b", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

pick_first <- function(candidates, nms) {
  candidates <- tolower(candidates)
  nms_lower <- tolower(nms)
  hit <- candidates[candidates %in% nms_lower]
  if (length(hit) == 0) return(NA_character_)
  nms[match(hit[1], nms_lower)]
}

mean_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else mean(x)
}

median_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else median(x)
}

pctl <- function(x, p) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else as.numeric(quantile(x, p, names = FALSE, na.rm = TRUE))
}

min_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else min(x)
}

max_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else max(x)
}

mode_nonmissing <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
}

fmt_num <- function(x, digits = 2) {
  fifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
}

sig_stars <- function(p) {
  fifelse(
    is.na(p), "",
    fifelse(p < 0.001, "***",
            fifelse(p < 0.01, "**",
                    fifelse(p < 0.05, "*",
                            fifelse(p < 0.10, "†", ""))))
  )
}

fmt_est <- function(est, se, p, digits = 3) {
  fifelse(
    is.na(est) | is.na(se),
    "",
    paste0(
      sprintf(paste0("%.", digits, "f"), est),
      " (", sprintf(paste0("%.", digits, "f"), se), ")",
      sig_stars(p)
    )
  )
}

save_word_table <- function(x, name) {
  fwrite(x, file.path(tables_dir, paste0(name, ".csv")))
  fwrite(x, file.path(tables_dir, paste0(name, ".txt")), sep = "\t")
}

make_quartile <- function(x) {
  x <- safe_num(x)
  out <- rep(NA_integer_, length(x))
  ok <- is.finite(x)
  if (sum(ok) < 12 || length(unique(x[ok])) < 4) return(out)
  br <- unique(quantile(x[ok], probs = seq(0, 1, 0.25), na.rm = TRUE))
  if (length(br) < 5) return(out)
  out[ok] <- as.integer(cut(x[ok], breaks = br, include.lowest = TRUE, labels = FALSE))
  out
}

fit_lm_one <- function(dt, y, x, covars = character(0)) {
  use_vars <- unique(c(y, x, covars))
  use_vars <- use_vars[use_vars %in% names(dt)]
  z <- copy(dt[, ..use_vars])

  z[, (y) := safe_num(get(y))]
  z[, (x) := safe_num(get(x))]
  z <- z[is.finite(get(y)) & is.finite(get(x))]

  covars_use <- covars[covars %in% names(z)]
  covars_use <- covars_use[vapply(covars_use, function(v) {
    if (is.numeric(z[[v]])) {
      length(unique(z[[v]][is.finite(z[[v]])])) >= 2
    } else {
      length(unique(na.omit(as.character(z[[v]])))) >= 2
    }
  }, logical(1))]

  z <- z[complete.cases(z[, c(y, x, covars_use), with = FALSE])]

  if (nrow(z) < 20 || length(unique(z[[y]])) < 3 || length(unique(z[[x]])) < 3) {
    return(data.table(
      outcome = y, predictor = x, n = nrow(z),
      estimate = NA_real_, se = NA_real_, p = NA_real_, r2 = NA_real_,
      status = "skipped_low_n_or_low_variation"
    ))
  }

  f <- as.formula(paste(y, "~", paste(c(x, covars_use), collapse = " + ")))
  mod <- tryCatch(lm(f, data = z), error = function(e) NULL)

  if (is.null(mod)) {
    return(data.table(
      outcome = y, predictor = x, n = nrow(z),
      estimate = NA_real_, se = NA_real_, p = NA_real_, r2 = NA_real_,
      status = "model_error"
    ))
  }

  co <- summary(mod)$coefficients
  if (!(x %in% rownames(co))) {
    return(data.table(
      outcome = y, predictor = x, n = nrow(z),
      estimate = NA_real_, se = NA_real_, p = NA_real_,
      r2 = summary(mod)$r.squared,
      status = "term_missing"
    ))
  }

  data.table(
    outcome = y,
    predictor = x,
    n = nrow(z),
    estimate = co[x, "Estimate"],
    se = co[x, "Std. Error"],
    p = co[x, "Pr(>|t|)"],
    r2 = summary(mod)$r.squared,
    status = "ok"
  )
}

# ------------------------------------------------------------
# 2) LOAD FINAL ANALYTIC PANEL — FLORIDA ONLY
# ------------------------------------------------------------

if (file.exists(panel_rdata)) {
  e <- new.env()
  load(panel_rdata, envir = e)
  objs <- ls(e)
  obj <- objs[vapply(objs, function(o) is.data.frame(e[[o]]) || is.data.table(e[[o]]), logical(1))]
  obj <- obj[which.max(vapply(obj, function(o) nrow(e[[o]]), integer(1)))]
  district_year <- as.data.table(e[[obj]])
  panel_input_used <- panel_rdata
} else if (file.exists(panel_fst)) {
  district_year <- as.data.table(read_fst(panel_fst))
  panel_input_used <- panel_fst
} else {
  district_year <- fread(panel_csv)
  panel_input_used <- panel_csv
}

setnames(district_year, names(district_year), tolower(names(district_year)))

id_col <- pick_first(
  c("join_id", "leaid", "ncesdistrictid", "nces_district_id", "district_id", "nces_id", "geoid", "ccd_dir_leaid", "dcd_leaid"),
  names(district_year)
)

if (is.na(id_col)) stop("Could not identify district ID column.")
if (id_col != "join_id") setnames(district_year, id_col, "join_id")

district_year[, join_id := std_join_id(join_id)]
district_year[, year := as.integer(year)]
district_year[, state_fips := substr(join_id, 1, 2)]

district_year <- district_year[state_fips == "12"]
district_year[, state := "FL"]

if (nrow(district_year) == 0) {
  stop("After filtering to Florida state_fips == 12, district_year has 0 rows. Check join_id/state filtering.")
}

name_col <- pick_first(
  c("ccd_dir_lea_name", "district_name", "district_name_latest", "lea_name", "agency_name", "name"),
  names(district_year)
)

district_year[, district_name := if (is.na(name_col)) join_id else as.character(get(name_col))]
district_year[, district_name_clean := clean_fl_name(district_name)]

# Florida county-style join key
district_year[, panel_county_key := district_name_clean]
district_year[, panel_county_key := gsub("\\bflorida\\b", " ", panel_county_key)]
district_year[, panel_county_key := gsub("\\s+", " ", panel_county_key)]
district_year[, panel_county_key := trimws(panel_county_key)]

nces_col <- pick_first(
  c("nces_urbanicity_4cat", "nces_locale_group4", "nces_urbanicity", "locale_4cat"),
  names(district_year)
)

if (!is.na(nces_col)) {
  district_year[, nces_urbanicity_4cat := as.character(get(nces_col))]
  district_year[, nces_urbanicity_4cat := fifelse(
    grepl("city", tolower(nces_urbanicity_4cat)), "City",
    fifelse(grepl("suburb", tolower(nces_urbanicity_4cat)), "Suburb",
            fifelse(grepl("town", tolower(nces_urbanicity_4cat)), "Town",
                    fifelse(grepl("rural", tolower(nces_urbanicity_4cat)), "Rural", NA_character_)))
  )]
} else {
  district_year[, nces_urbanicity_4cat := NA_character_]
}

if (!("log_pop_density" %in% names(district_year))) {
  pd_col <- pick_first(c("pop_density_per_km2", "population_density", "density_pop_per_km2"), names(district_year))
  district_year[, log_pop_density := if (!is.na(pd_col)) log1p(safe_num(get(pd_col))) else NA_real_]
}

hazard_vars <- c(
  "Heat" = "days_heat_eh_paper",
  "Ozone >=70 ppb" = "days_ozone_ge140_ugm3",
  "Smoke >0 ug/m3" = "days_smoke_gt0",
  "Tropical storm" = "days_tc_storm_or_hurricane",
  "Wildfire burn" = "days_wildfire_burn_any",
  "At least 2 hazards" = "primary_days_atleast_2_hazards",
  "At least 3 hazards" = "primary_days_atleast_3_hazards"
)

hazard_vars <- hazard_vars[hazard_vars %in% names(district_year)]

fl_panel <- district_year[
  year >= hazard_avg_year_start &
    year <= hazard_avg_year_end
]

for (v in unname(hazard_vars)) fl_panel[, (v) := safe_num(get(v))]

fl_covars <- fl_panel[
  ,
  c(
    .(
      panel_name = district_name[which(!is.na(district_name))[1]],
      panel_name_clean = district_name_clean[which(!is.na(district_name_clean))[1]],
      panel_county_key = panel_county_key[which(!is.na(panel_county_key))[1]],
      n_years_hazard_avg = uniqueN(year),
      nces_urbanicity_4cat = mode_nonmissing(nces_urbanicity_4cat)
    ),
    lapply(.SD, mean_nonmissing)
  ),
  by = join_id,
  .SDcols = c(unname(hazard_vars), "log_pop_density")
]

setnames(fl_covars, unname(hazard_vars), paste0("avg_", make.names(names(hazard_vars))))

hazard_avg_vars <- paste0("avg_", make.names(names(hazard_vars)))
names(hazard_avg_vars) <- names(hazard_vars)

panel_names <- unique(fl_covars[, .(
  join_id,
  panel_name,
  panel_name_clean,
  panel_county_key
)])

fwrite(panel_names, file.path(tables_dir, "CHECK_FL_panel_names.csv"))

cat("\nFlorida panel districts:\n")
print(nrow(panel_names))
print(panel_names[1:10])

# ------------------------------------------------------------
# 3) LOAD AND CLEAN FLORIDA FACILITY AGE DATA
# ------------------------------------------------------------

# CHANGED: the FISH download is now an .xls workbook (May 2026 snapshot), not the CSV the
# Rmd read. The sheet AgePermanentNSF has title rows above a header row that starts with
# "District". The district number sits in the first column and the county name in the
# second. This block finds the header row, names the columns the way the old CSV did and
# keeps one row per district, so the column detection below works unchanged.
fl_sheet <- readxl::read_excel(fl_file, sheet = "AgePermanentNSF", col_names = FALSE,
                               .name_repair = "minimal")
fl_sheet <- as.data.table(fl_sheet)
setnames(fl_sheet, paste0("v", seq_len(ncol(fl_sheet))))
hdr <- which(trimws(fl_sheet$v1) == "District")[1]
if (is.na(hdr)) stop("Could not find the District header row in ", fl_file)
hdr_names <- trimws(gsub("\\s+", " ", as.character(unlist(fl_sheet[hdr]))))
hdr_names[1] <- "fl_number"
hdr_names[2] <- "District"
fl_raw <- fl_sheet[(hdr + 1):.N][!is.na(v2) & nzchar(trimws(v2))]
setnames(fl_raw, make.names(hdr_names, unique = TRUE))

setnames(
  fl_raw,
  names(fl_raw),
  make.names(tolower(trimws(names(fl_raw))), unique = TRUE)
)

cat("\nFlorida column names after forced comma parse:\n")
print(names(fl_raw))

# Expected fields after forced comma parse
district_col  <- grep("^district$|district", names(fl_raw), value = TRUE)[1]
total_nsf_col <- grep("total.*nsf|nsf", names(fl_raw), value = TRUE)[1]
avg_age_col   <- grep("avg.*age|age$", names(fl_raw), value = TRUE)[1]

detected_cols <- data.table(
  field = c("district", "total_nsf", "avg_age"),
  detected_column = c(district_col, total_nsf_col, avg_age_col)
)

print(detected_cols)
fwrite(detected_cols, file.path(tables_dir, "CHECK_FL_detected_columns.csv"))

if (any(is.na(c(district_col, total_nsf_col, avg_age_col)))) {
  stop(
    "Florida columns still not detected. Available columns: ",
    paste(names(fl_raw), collapse = ", ")
  )
}

fl_raw[, facility_district_name := str_to_title(tolower(trimws(as.character(get(district_col)))))]
fl_raw[, facility_district_clean := clean_fl_name(facility_district_name)]
fl_raw[, facility_county_key := facility_district_clean]

fl_raw[, facility_sqft_total := safe_num(get(total_nsf_col))]
fl_raw[, facility_age_mean := safe_num(get(avg_age_col))]

# Keep only Florida county district rows in the analytic panel.
# Drop state/university/special-system rows: FSDB, FAU, FSU, FAMU, UF.
fl_raw <- fl_raw[
  !is.na(facility_county_key) &
    nzchar(facility_county_key) &
    !facility_county_key %in% c("fsdb", "fau", "fsu", "famu", "uf") &
    !grepl("^district$|^total$|statewide|grand total", facility_county_key)
]

fl_raw[
  facility_age_mean < 0 |
    facility_age_mean > 250 |
    !is.finite(facility_age_mean),
  facility_age_mean := NA_real_
]

fl_raw[
  facility_sqft_total <= 0 |
    !is.finite(facility_sqft_total),
  facility_sqft_total := NA_real_
]

fl_district <- fl_raw[
  ,
  .(
    n_facilities = NA_integer_,
    source_facility_rows = .N,
    n_facilities_with_age = as.integer(any(is.finite(facility_age_mean))),
    n_facilities_with_sqft = as.integer(any(is.finite(facility_sqft_total))),
    facility_sqft_total = sum(facility_sqft_total, na.rm = TRUE),
    facility_age_mean = mean_nonmissing(facility_age_mean),
    facility_age_p75 = NA_real_,
    facility_age_max = NA_real_
  ),
  by = .(
    facility_district_name,
    facility_district_clean,
    facility_county_key
  )
]

fwrite(fl_raw, file.path(tables_dir, "CHECK_FL_district_level_cleaned.csv"))
fwrite(fl_district, file.path(tables_dir, "CHECK_FL_district_level_aggregated_before_join.csv"))

cat("\nFlorida facility districts parsed correctly:\n")
print(nrow(fl_district))
print(fl_district[1:10])

# ------------------------------------------------------------
# 4) JOIN FLORIDA FACILITY AGE DATA TO ANALYTIC PANEL
# ------------------------------------------------------------

fl_xwalk <- copy(fl_district)

fl_xwalk[, `:=`(
  join_id = NA_character_,
  panel_name = NA_character_,
  match_method = NA_character_,
  fuzzy_distance = NA_real_
)]

# Exact county-key match
exact_xwalk <- unique(panel_names[, .(
  facility_county_key = panel_county_key,
  exact_join_id = join_id,
  exact_panel_name = panel_name
)])

fl_xwalk <- merge(
  fl_xwalk,
  exact_xwalk,
  by = "facility_county_key",
  all.x = TRUE
)

fl_xwalk[
  !is.na(exact_join_id),
  `:=`(
    join_id = exact_join_id,
    panel_name = exact_panel_name,
    match_method = "exact_county_key"
  )
]

fl_xwalk[, c("exact_join_id", "exact_panel_name") := NULL]

# Fuzzy fallback
unmatched_fl <- fl_xwalk[is.na(join_id)]

if (nrow(unmatched_fl) > 0) {
  fuzzy_candidates <- rbindlist(lapply(seq_len(nrow(unmatched_fl)), function(i) {
    d <- stringdist::stringdist(
      unmatched_fl$facility_county_key[i],
      panel_names$panel_county_key,
      method = "jw"
    )

    best <- which.min(d)

    data.table(
      facility_county_key = unmatched_fl$facility_county_key[i],
      fuzzy_join_id = panel_names$join_id[best],
      fuzzy_panel_name = panel_names$panel_name[best],
      fuzzy_distance_new = d[best]
    )
  }), fill = TRUE)

  fwrite(
    fuzzy_candidates[order(fuzzy_distance_new)],
    file.path(tables_dir, "CHECK_FL_fuzzy_candidates.csv")
  )

  fl_xwalk <- merge(
    fl_xwalk,
    fuzzy_candidates,
    by = "facility_county_key",
    all.x = TRUE
  )

  fl_xwalk[
    is.na(join_id) &
      is.finite(fuzzy_distance_new) &
      fuzzy_distance_new <= 0.12,
    `:=`(
      join_id = fuzzy_join_id,
      panel_name = fuzzy_panel_name,
      match_method = "strict_fuzzy_county_key",
      fuzzy_distance = fuzzy_distance_new
    )
  ]

  fl_xwalk[, c("fuzzy_join_id", "fuzzy_panel_name", "fuzzy_distance_new") := NULL]
}

fl_joined <- merge(
  fl_xwalk[!is.na(join_id)],
  fl_covars,
  by = "join_id",
  all.x = TRUE
)

fwrite(fl_xwalk, file.path(tables_dir, "CHECK_FL_facility_to_panel_crosswalk.csv"))
fwrite(fl_xwalk[is.na(join_id)], file.path(tables_dir, "CHECK_FL_unmatched_districts.csv"))
fwrite(fl_joined, file.path(tables_dir, "FL_state_case_study_analysis_dataset.csv"))

join_diag <- data.table(
  source_rows = nrow(fl_raw),
  facility_dataset_districts = nrow(fl_district),
  panel_districts_available = nrow(panel_names),
  matched_districts = uniqueN(fl_xwalk[!is.na(join_id), facility_county_key]),
  unmatched_districts = uniqueN(fl_xwalk[is.na(join_id), facility_county_key]),
  match_rate_pct = 100 * uniqueN(fl_xwalk[!is.na(join_id), facility_county_key]) / nrow(fl_district),
  analytic_districts = nrow(fl_joined)
)

coverage_diag <- fl_joined[, .(
  analytic_districts = .N,
  has_facility_age_mean = sum(is.finite(facility_age_mean)),
  has_facility_sqft_total = sum(is.finite(facility_sqft_total)),
  has_hazard_covariates = sum(n_years_hazard_avg > 0, na.rm = TRUE)
)]

fwrite(join_diag, file.path(tables_dir, "CHECK_FL_join_diagnostics.csv"))
fwrite(coverage_diag, file.path(tables_dir, "CHECK_FL_analysis_coverage.csv"))

cat("\nFLORIDA JOIN DIAGNOSTICS\n")
print(join_diag)
print(coverage_diag)

cat("\nUnmatched Florida facility districts:\n")
print(fl_xwalk[is.na(join_id), .(facility_district_name, facility_county_key)])

if (nrow(fl_joined) == 0) {
  stop("Florida join produced 0 rows. Open CHECK_FL_panel_names.csv and CHECK_FL_facility_to_panel_crosswalk.csv.")
}

# ------------------------------------------------------------
# 5) TABLES S16-S18
# ------------------------------------------------------------

facility_outcomes <- c("facility_age_mean")

outcome_labels <- c(
  facility_age_mean = "Mean facility age"
)

table_s16_fl <- rbindlist(lapply(facility_outcomes, function(y) {
  z <- safe_num(fl_joined[[y]])
  data.table(
    Outcome = outcome_labels[y],
    Districts = sum(is.finite(z)),
    Mean = mean_nonmissing(z),
    Median = median_nonmissing(z),
    P25 = pctl(z, 0.25),
    P75 = pctl(z, 0.75),
    Min = min_nonmissing(z),
    Max = max_nonmissing(z)
  )
}), fill = TRUE)

for (cc in c("Mean", "Median", "P25", "P75", "Min", "Max")) {
  table_s16_fl[, (cc) := fmt_num(get(cc), 2)]
}

save_word_table(table_s16_fl, "Table_S16_FL_facility_age_descriptives_word_ready")

model_results <- rbindlist(lapply(facility_outcomes, function(y) {
  rbindlist(lapply(names(hazard_avg_vars), function(h) {
    x <- hazard_avg_vars[[h]]
    ans <- fit_lm_one(
      fl_joined,
      y = y,
      x = x,
      covars = c("log_pop_density", "nces_urbanicity_4cat")
    )
    ans[, `:=`(
      hazard = h,
      outcome_label = outcome_labels[y]
    )]
    ans
  }), fill = TRUE)
}), fill = TRUE)

fwrite(model_results, file.path(tables_dir, "FL_adjusted_hazard_facility_models_full.csv"))
fwrite(model_results[status != "ok"], file.path(tables_dir, "CHECK_FL_skipped_or_failed_models.csv"))

model_ok <- model_results[status == "ok"]
model_ok[, cell := fmt_est(estimate, se, p, 3)]

table_s17_fl <- dcast(
  model_ok,
  outcome_label ~ hazard,
  value.var = "cell"
)

setnames(table_s17_fl, "outcome_label", "Outcome")
save_word_table(table_s17_fl, "Table_S17_FL_adjusted_hazard_facility_models_word_ready")

quartile_long <- rbindlist(lapply(names(hazard_avg_vars), function(h) {
  hv <- hazard_avg_vars[[h]]
  dt <- copy(fl_joined)
  dt[, hazard_q := make_quartile(get(hv))]

  if (!all(1:4 %in% dt$hazard_q)) return(NULL)

  rbindlist(lapply(facility_outcomes, function(y) {
    tmp <- dt[
      !is.na(hazard_q) & is.finite(safe_num(get(y))),
      .(
        Districts = .N,
        Mean = mean_nonmissing(get(y)),
        Median = median_nonmissing(get(y)),
        P25 = pctl(get(y), 0.25),
        P75 = pctl(get(y), 0.75)
      ),
      by = .(Quartile = hazard_q)
    ]

    if (nrow(tmp) == 0) return(NULL)

    tmp[, `:=`(
      Hazard = h,
      Outcome = outcome_labels[y]
    )]

    tmp
  }), fill = TRUE)
}), fill = TRUE)

if (nrow(quartile_long) > 0) {
  quartile_long[, cell := paste0(
    fmt_num(Mean, 2), " [", fmt_num(P25, 2), ", ", fmt_num(P75, 2), "]"
  )]

  table_s18_fl <- dcast(
    quartile_long,
    Hazard + Outcome ~ paste0("Q", Quartile),
    value.var = "cell"
  )

  save_word_table(table_s18_fl, "Table_S18_FL_hazard_quartile_facility_gradients_word_ready")
}

# ------------------------------------------------------------
# 6) FIGURES: COEFFICIENTS + QUARTILES
# ------------------------------------------------------------

if (nrow(model_ok) > 0) {
  plot_models <- copy(model_ok)
  plot_models[, `:=`(
    ci_low = estimate - 1.96 * se,
    ci_high = estimate + 1.96 * se,
    hazard = factor(hazard, levels = rev(names(hazard_avg_vars)))
  )]

  p_coef <- ggplot(plot_models, aes(x = estimate, y = hazard)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0) +
    geom_point(size = 1.8) +
    facet_wrap(~ outcome_label, scales = "free_x") +
    labs(
      title = "Florida case study: adjusted associations between climate hazards and facility age",
      subtitle = "Models control for NCES urbanicity and log(population density + 1)",
      x = "Coefficient estimate with 95% CI",
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))

  ggsave(file.path(fig_dir, "Figure_FL_hazard_facility_coefficients.png"),
         p_coef, width = 10, height = 6, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, "Figure_FL_hazard_facility_coefficients.pdf"),
         p_coef, width = 10, height = 6, bg = "white")
}

if (exists("quartile_long") && nrow(quartile_long) > 0) {
  p_quartile <- ggplot(quartile_long, aes(x = Quartile, y = Mean, group = Hazard, color = Hazard)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1.8) +
    facet_wrap(~ Outcome, scales = "free_y") +
    scale_x_continuous(breaks = 1:4) +
    labs(
      title = "Florida case study: facility age across climate hazard quartiles",
      subtitle = "Quartile 1 = lowest hazard exposure; Quartile 4 = highest",
      x = "Hazard exposure quartile",
      y = "Mean facility age",
      color = "Hazard"
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          strip.text = element_text(face = "bold"),
          legend.position = "bottom")

  ggsave(file.path(fig_dir, "Figure_FL_facility_age_by_hazard_quartile.png"),
         p_quartile, width = 10, height = 6, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, "Figure_FL_facility_age_by_hazard_quartile.pdf"),
         p_quartile, width = 10, height = 6, bg = "white")
}

# ------------------------------------------------------------
# 7) MAPS
# ------------------------------------------------------------

extract_join_id_from_sf <- function(shp) {
  names(shp) <- tolower(names(shp))

  id_col <- pick_first(
    c("join_id", "leaid", "ncesdistrictid", "nces_district_id", "district_id", "geoid", "affgeoid20", "geoid20"),
    names(shp)
  )

  if (is.na(id_col)) stop("No district ID field found in geometry object.")

  raw_id <- as.character(shp[[id_col]])
  raw_id <- gsub("^.*US", "", raw_id)
  raw_id <- gsub("[^0-9]", "", raw_id)
  raw_id <- ifelse(nchar(raw_id) > 7, substr(raw_id, nchar(raw_id) - 6, nchar(raw_id)), raw_id)

  std_join_id(raw_id)
}

load_fl_geometry <- function() {
  e <- new.env()
  load(district_panel_rdata, envir = e)

  sf_objs <- ls(e)[vapply(ls(e), function(x) inherits(e[[x]], "sf"), logical(1))]
  if (length(sf_objs) == 0) stop("No sf object found in district_panel_rdata")

  geom_inventory <- rbindlist(lapply(sf_objs, function(obj) {
    shp <- e[[obj]]
    ids <- extract_join_id_from_sf(shp)
    ids <- ids[substr(ids, 1, 2) == "12"]

    data.table(
      sf_object = obj,
      n_fl_ids = uniqueN(ids),
      overlap_panel = length(intersect(unique(ids), panel_names$join_id)),
      overlap_facility = length(intersect(unique(ids), fl_joined$join_id))
    )
  }), fill = TRUE)

  fwrite(geom_inventory, file.path(tables_dir, "CHECK_FL_geometry_inventory.csv"))

  best_obj <- geom_inventory[which.max(overlap_panel + overlap_facility)]$sf_object

  shp <- e[[best_obj]]
  names(shp) <- tolower(names(shp))
  shp$join_id <- extract_join_id_from_sf(shp)

  shp <- shp[substr(shp$join_id, 1, 2) == "12", ]

  if ("year" %in% names(shp)) {
    shp$year <- suppressWarnings(as.integer(shp$year))
    shp <- shp[order(shp$join_id, -shp$year), ]
  }

  shp <- shp[!duplicated(shp$join_id), ]
  shp
}

fl_geom <- load_fl_geometry()

map_data <- merge(
  panel_names,
  fl_joined[, .(
    join_id,
    facility_age_mean,
    facility_sqft_total,
    source_facility_rows
  )],
  by = "join_id",
  all.x = TRUE
)

fl_geom_map <- merge(
  fl_geom,
  map_data,
  by = "join_id",
  all.x = TRUE
)

map_dt <- as.data.table(sf::st_drop_geometry(fl_geom_map))

grey_by_metric <- rbindlist(list(
  map_dt[is.na(facility_age_mean), .(metric = "Mean facility age", join_id, panel_name, district_name)],
  map_dt[is.na(facility_sqft_total), .(metric = "Total NSF", join_id, panel_name, district_name)]
), fill = TRUE)

cat("\nGrey districts by metric:\n")
print(grey_by_metric)

fwrite(grey_by_metric, file.path(tables_dir, "CHECK_FL_grey_districts_by_metric_final.csv"))

make_fl_choropleth <- function(fill_var, fill_label, filename_stub, title, subtitle) {
  p <- ggplot(fl_geom_map) +
    geom_sf(aes(fill = .data[[fill_var]]), color = "white", linewidth = 0.05) +
    scale_fill_viridis_c(option = "magma", na.value = "grey85", name = fill_label) +
    labs(
      title = title,
      subtitle = subtitle,
      caption = "Grey = district with no matched non-missing value for that specific metric."
    ) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(size = 10),
      plot.caption = element_text(size = 8),
      legend.position = "right"
    )

  ggsave(file.path(fig_dir, paste0(filename_stub, ".png")),
         p, width = 8, height = 6, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(filename_stub, ".pdf")),
         p, width = 8, height = 6, bg = "white")

  p
}

p_map_age <- make_fl_choropleth(
  "facility_age_mean",
  "Mean facility age",
  "Figure_FL_map_mean_facility_age",
  "Florida district-level school facility age",
  "Districts shaded by district-level average facility age"
)

p_map_nsf <- make_fl_choropleth(
  "facility_sqft_total",
  "Total NSF",
  "Figure_FL_map_total_nsf",
  "Florida district-level facility square footage",
  "Districts shaded by total net square footage"
)

combined_maps <- p_map_age | p_map_nsf +
  plot_annotation(
    title = "Florida district-level school facility conditions",
    subtitle = "Florida district-level age-of-facilities file matched to analytic-panel school district geometries",
    caption = "Grey = district with no matched non-missing value for that specific metric."
  ) &
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9)
  )

ggsave(file.path(fig_dir, "Figure_FL_facility_maps_combined_2panel.png"),
       combined_maps, width = 14, height = 6, dpi = 300, bg = "white")

ggsave(file.path(fig_dir, "Figure_FL_facility_maps_combined_2panel.pdf"),
       combined_maps, width = 14, height = 6, bg = "white")

# ------------------------------------------------------------
# 8) SAVE OBJECTS
# ------------------------------------------------------------

save(
  district_year,
  fl_raw,
  fl_district,
  panel_names,
  fl_xwalk,
  fl_joined,
  fl_geom_map,
  join_diag,
  coverage_diag,
  table_s16_fl,
  table_s17_fl,
  model_results,
  model_ok,
  grey_by_metric,
  file = file.path(objects_dir, "FL_state_case_study_objects_FINAL.RData")
)

cat("\nDONE. Florida outputs saved in:\n")
cat(out_dir, "\n")
cat("\nPanel input used:\n")
cat(panel_input_used, "\n")
