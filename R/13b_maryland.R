# ============================================================
# 13b_maryland.R
# State facility case study: Maryland
#
# Lifted from SchoolDistricts.Rmd ("#Maryland" lines 15854-16843).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (lines marked "# CHANGED").
#   - It reads the state facility files from data/raw/state_facilities/maryland.
#   - It reads the December 2026 Maryland export, so results may differ slightly from the
#     submitted version, which used the April 2026 export.
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #Maryland  (Rmd lines 15854-16843)
# ---------------------------------------------------------------

# ============================================================
# MARYLAND-ONLY CASE STUDY
# Facility conditions + climate hazards + maps/figures/tables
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
md_file <- MD_FACILITIES_CSV  # CHANGED: path from R/00_config.R

out_dir <- file.path(RESULTS_FINAL_DIR, "maryland_infrastructure_case_study_FINAL")
tables_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
objects_dir <- file.path(out_dir, "objects")

for (dd in c(out_dir, tables_dir, fig_dir, objects_dir)) {
  dir.create(dd, recursive = TRUE, showWarnings = FALSE)
}

hazard_avg_year_start <- as.integer(ANALYSIS_START)
hazard_avg_year_end <- as.integer(ANALYSIS_END)
reference_year_for_age <- 2026L

if (!any(file.exists(c(panel_rdata, panel_fst, panel_csv)))) {
  stop("No final analytic panel found in: ", final_dir)
}
if (!file.exists(md_file)) stop("Maryland facility file not found: ", md_file)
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

clean_md_name <- function(x) {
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

max_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else max(x)
}

min_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else min(x)
}

safe_weighted_mean <- function(x, w = NULL) {
  x <- safe_num(x)
  if (is.null(w)) w <- rep(1, length(x))
  w <- safe_num(w)
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  weighted.mean(x[ok], w[ok])
}

safe_weighted_quantile <- function(x, w = NULL, p = 0.75) {
  x <- safe_num(x)
  if (is.null(w)) w <- rep(1, length(x))
  w <- safe_num(w)
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  x <- x[ok]
  w <- w[ok]
  ord <- order(x)
  x <- x[ord]
  w <- w[ord]
  cw <- cumsum(w) / sum(w)
  x[which(cw >= p)[1]]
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
# 2) LOAD FINAL ANALYTIC PANEL — MARYLAND ONLY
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
district_year <- district_year[state_fips == "24"]
district_year[, state := "MD"]

name_col <- pick_first(
  c("ccd_dir_lea_name", "district_name", "district_name_latest", "lea_name", "agency_name", "name"),
  names(district_year)
)

district_year[, district_name := if (is.na(name_col)) join_id else as.character(get(name_col))]
district_year[, district_name_clean := clean_md_name(district_name)]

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

md_panel <- district_year[
  year >= hazard_avg_year_start &
    year <= hazard_avg_year_end
]

for (v in unname(hazard_vars)) md_panel[, (v) := safe_num(get(v))]

md_covars <- md_panel[
  ,
  c(
    .(
      panel_name = district_name[which(!is.na(district_name))[1]],
      panel_name_clean = district_name_clean[which(!is.na(district_name_clean))[1]],
      n_years_hazard_avg = uniqueN(year),
      nces_urbanicity_4cat = mode_nonmissing(nces_urbanicity_4cat)
    ),
    lapply(.SD, mean_nonmissing)
  ),
  by = join_id,
  .SDcols = c(unname(hazard_vars), "log_pop_density")
]

setnames(md_covars, unname(hazard_vars), paste0("avg_", make.names(names(hazard_vars))))

hazard_avg_vars <- paste0("avg_", make.names(names(hazard_vars)))
names(hazard_avg_vars) <- names(hazard_vars)

panel_names <- unique(md_covars[, .(
  join_id,
  panel_name,
  panel_name_clean
)])

# ------------------------------------------------------------
# 3) LOAD AND CLEAN MARYLAND FACILITY DATA
# ------------------------------------------------------------

md_raw <- fread(md_file)
setnames(md_raw, names(md_raw), make.names(tolower(names(md_raw)), unique = TRUE))

required_md_cols <- c(
  "lea_id", "lea_name", "facility_name", "school_name",
  "maintenance_rating", "life_cycle", "year_built",
  "effective_age", "total_sqft"
)

missing_required <- setdiff(required_md_cols, names(md_raw))
if (length(missing_required) > 0) {
  stop("Missing expected Maryland columns: ", paste(missing_required, collapse = ", "))
}

md_raw[, facility_district_name := as.character(lea_name)]
md_raw[, facility_name := fifelse(
  !is.na(facility_name) & nzchar(facility_name),
  as.character(facility_name),
  as.character(school_name)
)]

md_raw[, life_cycle_clean := toupper(trimws(as.character(life_cycle)))]
md_raw <- md_raw[life_cycle_clean == "ACTIVE"]

md_raw[, facility_sqft := safe_num(total_sqft)]
md_raw[, facility_age := safe_num(effective_age)]
md_raw[!is.finite(facility_age) & is.finite(safe_num(year_built)),
       facility_age := reference_year_for_age - safe_num(year_built)]

md_raw[facility_sqft <= 0 | !is.finite(facility_sqft), facility_sqft := NA_real_]
md_raw[facility_age < 0 | facility_age > 250 | !is.finite(facility_age), facility_age := NA_real_]

md_raw[, maintenance_rating_clean := tolower(trimws(as.character(maintenance_rating)))]

md_raw[, maintenance_score := fifelse(
  grepl("excellent|superior", maintenance_rating_clean), 5,
  fifelse(grepl("\\bgood\\b", maintenance_rating_clean), 4,
          fifelse(grepl("adequate", maintenance_rating_clean) & !grepl("not adequate", maintenance_rating_clean), 3,
                  fifelse(grepl("not adequate|poor|deficient|unsatisfactory", maintenance_rating_clean), 2, NA_real_)))
)]

md_raw[, poor_condition_flag := fifelse(
  grepl("not adequate|poor|deficient|unsatisfactory", maintenance_rating_clean),
  1L,
  fifelse(!is.na(maintenance_rating_clean) & nzchar(maintenance_rating_clean), 0L, NA_integer_)
)]

md_raw[, facility_district_clean := clean_md_name(facility_district_name)]

fwrite(md_raw, file.path(tables_dir, "CHECK_MD_facility_level_cleaned_ACTIVE_only.csv"))

md_district <- md_raw[
  !is.na(facility_district_clean) & nzchar(facility_district_clean),
  .(
    n_facilities = .N,
    n_facilities_with_age = sum(is.finite(facility_age)),
    n_facilities_with_sqft = sum(is.finite(facility_sqft)),
    source_facility_rows = .N,
    facility_sqft_total = sum(facility_sqft, na.rm = TRUE),
    facility_age_mean = safe_weighted_mean(facility_age, facility_sqft),
    facility_age_p75 = safe_weighted_quantile(facility_age, facility_sqft, 0.75),
    facility_age_max = max_nonmissing(facility_age),
    maintenance_score_mean = safe_weighted_mean(maintenance_score, facility_sqft),
    poor_condition_pct = ifelse(
      sum(is.finite(poor_condition_flag)) > 0,
      100 * safe_weighted_mean(poor_condition_flag, facility_sqft),
      NA_real_
    )
  ),
  by = .(facility_district_name, facility_district_clean)
]

fwrite(md_district, file.path(tables_dir, "CHECK_MD_district_level_aggregated_before_join.csv"))

# ------------------------------------------------------------
# 4) JOIN MARYLAND FACILITIES TO ANALYTIC PANEL
# ------------------------------------------------------------

md_district[, facility_key := facility_district_clean]
panel_names[, panel_key := panel_name_clean]

# Maryland panel often uses county school-system names.
# This manual key table keeps joins explicit and transparent.
manual_md_xwalk <- data.table(
  facility_district_name = c(
    "Allegany", "Anne Arundel", "Baltimore City", "Baltimore County",
    "Calvert", "Caroline", "Carroll", "Cecil", "Charles",
    "Dorchester", "Frederick", "Garrett", "Harford", "Howard",
    "Kent", "Montgomery", "Prince George's", "Queen Anne's",
    "Somerset", "St. Mary's", "Talbot", "Washington", "Wicomico",
    "Worcester"
  )
)

manual_md_xwalk[, facility_key := clean_md_name(facility_district_name)]

# Match by strongest token overlap first
manual_md_xwalk[, panel_key_pattern := facility_key]

md_xwalk <- copy(md_district)
md_xwalk[, `:=`(
  join_id = NA_character_,
  panel_name = NA_character_,
  match_method = NA_character_,
  fuzzy_distance = NA_real_
)]

# Exact clean-name match
exact_xwalk <- unique(panel_names[, .(
  facility_key = panel_key,
  exact_join_id = join_id,
  exact_panel_name = panel_name
)])

md_xwalk <- merge(md_xwalk, exact_xwalk, by = "facility_key", all.x = TRUE)

md_xwalk[
  !is.na(exact_join_id),
  `:=`(
    join_id = exact_join_id,
    panel_name = exact_panel_name,
    match_method = "exact_clean_name"
  )
]

md_xwalk[, c("exact_join_id", "exact_panel_name") := NULL]

# Regex/manual county-name match for remaining rows
for (ii in seq_len(nrow(md_xwalk))) {
  if (!is.na(md_xwalk$join_id[ii])) next

  key <- md_xwalk$facility_key[ii]

  cand <- panel_names[
    grepl(key, panel_name_clean, ignore.case = TRUE) |
      grepl(panel_name_clean, key, ignore.case = TRUE)
  ]

  if (nrow(cand) > 0) {
    md_xwalk[
      ii,
      `:=`(
        join_id = cand$join_id[1],
        panel_name = cand$panel_name[1],
        match_method = "manual_county_name"
      )
    ]
  }
}

# Fuzzy fallback for remaining rows
unmatched_md <- md_xwalk[is.na(join_id)]

if (nrow(unmatched_md) > 0) {
  fuzzy_candidates <- rbindlist(lapply(seq_len(nrow(unmatched_md)), function(i) {
    d <- stringdist::stringdist(
      unmatched_md$facility_key[i],
      panel_names$panel_key,
      method = "jw"
    )
    best <- which.min(d)

    data.table(
      facility_key = unmatched_md$facility_key[i],
      fuzzy_join_id = panel_names$join_id[best],
      fuzzy_panel_name = panel_names$panel_name[best],
      fuzzy_distance_new = d[best]
    )
  }), fill = TRUE)

  md_xwalk <- merge(md_xwalk, fuzzy_candidates, by = "facility_key", all.x = TRUE)

  md_xwalk[
    is.na(join_id) & is.finite(fuzzy_distance_new) & fuzzy_distance_new <= 0.18,
    `:=`(
      join_id = fuzzy_join_id,
      panel_name = fuzzy_panel_name,
      match_method = "strict_fuzzy",
      fuzzy_distance = fuzzy_distance_new
    )
  ]

  md_xwalk[, c("fuzzy_join_id", "fuzzy_panel_name", "fuzzy_distance_new") := NULL]
}

md_joined <- merge(
  md_xwalk[!is.na(join_id)],
  md_covars,
  by = "join_id",
  all.x = TRUE
)

fwrite(md_xwalk, file.path(tables_dir, "CHECK_MD_facility_to_panel_crosswalk.csv"))
fwrite(md_xwalk[is.na(join_id)], file.path(tables_dir, "CHECK_MD_unmatched_districts.csv"))
fwrite(md_joined, file.path(tables_dir, "MD_state_case_study_analysis_dataset.csv"))

join_diag <- data.table(
  source_facility_rows_active = nrow(md_raw),
  facility_dataset_districts = nrow(md_district),
  matched_districts = uniqueN(md_xwalk[!is.na(join_id), facility_key]),
  unmatched_districts = uniqueN(md_xwalk[is.na(join_id), facility_key]),
  match_rate_pct = 100 * uniqueN(md_xwalk[!is.na(join_id), facility_key]) / nrow(md_district),
  panel_districts_available = nrow(panel_names),
  analytic_districts = nrow(md_joined),
  active_facility_rows_joined = sum(md_xwalk[!is.na(join_id), source_facility_rows], na.rm = TRUE)
)

coverage_diag <- md_joined[, .(
  analytic_districts = .N,
  has_facility_age_mean = sum(is.finite(facility_age_mean)),
  has_facility_age_p75 = sum(is.finite(facility_age_p75)),
  has_facility_age_max = sum(is.finite(facility_age_max)),
  has_maintenance_score = sum(is.finite(maintenance_score_mean)),
  has_poor_condition_pct = sum(is.finite(poor_condition_pct)),
  has_hazard_covariates = sum(n_years_hazard_avg > 0, na.rm = TRUE)
)]

fwrite(join_diag, file.path(tables_dir, "CHECK_MD_join_diagnostics.csv"))
fwrite(coverage_diag, file.path(tables_dir, "CHECK_MD_analysis_coverage.csv"))

print(join_diag)
print(coverage_diag)

# ------------------------------------------------------------
# 5) TABLES S16-S18
# ------------------------------------------------------------

facility_outcomes <- c(
  "facility_age_mean",
  "facility_age_p75",
  "facility_age_max",
  "maintenance_score_mean",
  "poor_condition_pct"
)

outcome_labels <- c(
  facility_age_mean = "Mean facility age",
  facility_age_p75 = "P75 facility age",
  facility_age_max = "Maximum facility age",
  maintenance_score_mean = "Mean maintenance score",
  poor_condition_pct = "Poor-condition facilities (%)"
)

table_s16_md <- rbindlist(lapply(facility_outcomes, function(y) {
  z <- safe_num(md_joined[[y]])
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
  table_s16_md[, (cc) := fmt_num(get(cc), 2)]
}

save_word_table(table_s16_md, "Table_S16_MD_facility_condition_descriptives_word_ready")

model_results <- rbindlist(lapply(facility_outcomes, function(y) {
  rbindlist(lapply(names(hazard_avg_vars), function(h) {
    x <- hazard_avg_vars[[h]]
    ans <- fit_lm_one(
      md_joined,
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

fwrite(model_results, file.path(tables_dir, "MD_adjusted_hazard_facility_models_full.csv"))
fwrite(model_results[status != "ok"], file.path(tables_dir, "CHECK_MD_skipped_or_failed_models.csv"))

model_ok <- model_results[status == "ok"]
model_ok[, cell := fmt_est(estimate, se, p, 3)]

table_s17_md <- dcast(
  model_ok,
  outcome_label ~ hazard,
  value.var = "cell"
)

setnames(table_s17_md, "outcome_label", "Outcome")
save_word_table(table_s17_md, "Table_S17_MD_adjusted_hazard_facility_models_word_ready")

quartile_long <- rbindlist(lapply(names(hazard_avg_vars), function(h) {
  hv <- hazard_avg_vars[[h]]
  dt <- copy(md_joined)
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

  table_s18_md <- dcast(
    quartile_long,
    Hazard + Outcome ~ paste0("Q", Quartile),
    value.var = "cell"
  )

  save_word_table(table_s18_md, "Table_S18_MD_hazard_quartile_facility_gradients_word_ready")
}

# ------------------------------------------------------------
# 6) FIGURES: COEFFICIENTS + QUARTILES
# ------------------------------------------------------------

plot_models <- model_ok[
  outcome_label %in% c(
    "Mean facility age",
    "Mean maintenance score",
    "Poor-condition facilities (%)"
  )
]

if (nrow(plot_models) > 0) {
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
      title = "Maryland case study: adjusted associations between climate hazards and facility conditions",
      subtitle = "Models control for NCES urbanicity and log(population density + 1)",
      x = "Coefficient estimate with 95% CI",
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))

  ggsave(file.path(fig_dir, "Figure_MD_hazard_facility_coefficients.png"),
         p_coef, width = 12, height = 7, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, "Figure_MD_hazard_facility_coefficients.pdf"),
         p_coef, width = 12, height = 7, bg = "white")
}

if (exists("quartile_long") && nrow(quartile_long) > 0) {
  plot_q <- quartile_long[
    Outcome %in% c("Mean facility age", "Mean maintenance score", "Poor-condition facilities (%)")
  ]

  p_quartile <- ggplot(plot_q, aes(x = Quartile, y = Mean, group = Hazard, color = Hazard)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1.8) +
    facet_wrap(~ Outcome, scales = "free_y") +
    scale_x_continuous(breaks = 1:4) +
    labs(
      title = "Maryland case study: facility conditions across climate hazard quartiles",
      subtitle = "Quartile 1 = lowest hazard exposure; Quartile 4 = highest",
      x = "Hazard exposure quartile",
      y = "Mean facility condition measure",
      color = "Hazard"
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"),
          strip.text = element_text(face = "bold"),
          legend.position = "bottom")

  ggsave(file.path(fig_dir, "Figure_MD_facility_conditions_by_hazard_quartile.png"),
         p_quartile, width = 12, height = 7, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, "Figure_MD_facility_conditions_by_hazard_quartile.pdf"),
         p_quartile, width = 12, height = 7, bg = "white")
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

load_md_geometry <- function() {
  e <- new.env()
  load(district_panel_rdata, envir = e)

  sf_objs <- ls(e)[vapply(ls(e), function(x) inherits(e[[x]], "sf"), logical(1))]
  if (length(sf_objs) == 0) stop("No sf object found in district_panel_rdata")

  geom_inventory <- rbindlist(lapply(sf_objs, function(obj) {
    shp <- e[[obj]]
    ids <- extract_join_id_from_sf(shp)
    ids <- ids[substr(ids, 1, 2) == "24"]

    data.table(
      sf_object = obj,
      n_md_ids = uniqueN(ids),
      overlap_panel = length(intersect(unique(ids), panel_names$join_id)),
      overlap_facility = length(intersect(unique(ids), md_joined$join_id))
    )
  }), fill = TRUE)

  fwrite(geom_inventory, file.path(tables_dir, "CHECK_MD_geometry_inventory.csv"))

  best_obj <- geom_inventory[which.max(overlap_panel + overlap_facility)]$sf_object

  shp <- e[[best_obj]]
  names(shp) <- tolower(names(shp))
  shp$join_id <- extract_join_id_from_sf(shp)

  shp <- shp[substr(shp$join_id, 1, 2) == "24", ]

  if ("year" %in% names(shp)) {
    shp$year <- suppressWarnings(as.integer(shp$year))
    shp <- shp[order(shp$join_id, -shp$year), ]
  }

  shp <- shp[!duplicated(shp$join_id), ]
  shp
}

md_geom <- load_md_geometry()

map_data <- merge(
  panel_names,
  md_joined[, .(
    join_id,
    n_facilities,
    facility_age_mean,
    facility_age_p75,
    facility_age_max,
    maintenance_score_mean,
    poor_condition_pct
  )],
  by = "join_id",
  all.x = TRUE
)

md_geom_map <- merge(
  md_geom,
  map_data,
  by = "join_id",
  all.x = TRUE
)

map_dt <- as.data.table(sf::st_drop_geometry(md_geom_map))

grey_by_metric <- rbindlist(list(
  map_dt[is.na(facility_age_mean), .(metric = "Mean facility age", join_id, panel_name, district_name)],
  map_dt[is.na(maintenance_score_mean), .(metric = "Mean maintenance score", join_id, panel_name, district_name)],
  map_dt[is.na(poor_condition_pct), .(metric = "Poor-condition facilities (%)", join_id, panel_name, district_name)],
  map_dt[is.na(n_facilities), .(metric = "Matched facilities", join_id, panel_name, district_name)]
), fill = TRUE)

cat("\nGrey districts by metric:\n")
print(grey_by_metric)

fwrite(grey_by_metric, file.path(tables_dir, "CHECK_MD_grey_districts_by_metric_final.csv"))

make_md_choropleth <- function(fill_var, fill_label, filename_stub, title, subtitle) {
  p <- ggplot(md_geom_map) +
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

p_map_age <- make_md_choropleth(
  "facility_age_mean",
  "Mean facility age",
  "Figure_MD_map_mean_facility_age",
  "Maryland district-level school facility age",
  "Districts shaded by mean active-facility age"
)

p_map_maintenance <- make_md_choropleth(
  "maintenance_score_mean",
  "Maintenance score",
  "Figure_MD_map_maintenance_score",
  "Maryland district-level facility maintenance",
  "Higher scores indicate better maintenance rating"
)

p_map_poor <- make_md_choropleth(
  "poor_condition_pct",
  "Poor condition (%)",
  "Figure_MD_map_poor_condition_pct",
  "Maryland district-level poor-condition facilities",
  "Districts shaded by percentage of active facilities rated Not Adequate or worse"
)

p_map_count <- make_md_choropleth(
  "n_facilities",
  "Facilities",
  "Figure_MD_map_matched_facility_count",
  "Maryland matched active school facilities per district",
  "Districts shaded by number of matched active facilities"
)

combined_maps <- (p_map_age | p_map_maintenance) / (p_map_poor | p_map_count) +
  plot_annotation(
    title = "Maryland district-level school facility conditions",
    subtitle = "Active Maryland facilities aggregated to analytic-panel school district geometries",
    caption = "Grey = district with no matched non-missing value for that specific metric."
  ) &
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9)
  )

ggsave(file.path(fig_dir, "Figure_MD_facility_maps_combined_4panel.png"),
       combined_maps, width = 14, height = 10, dpi = 300, bg = "white")

ggsave(file.path(fig_dir, "Figure_MD_facility_maps_combined_4panel.pdf"),
       combined_maps, width = 14, height = 10, bg = "white")

# ------------------------------------------------------------
# 8) SAVE OBJECTS
# ------------------------------------------------------------

save(
  district_year,
  md_raw,
  md_district,
  panel_names,
  md_xwalk,
  md_joined,
  md_geom_map,
  join_diag,
  coverage_diag,
  table_s16_md,
  table_s17_md,
  model_results,
  model_ok,
  grey_by_metric,
  file = file.path(objects_dir, "MD_state_case_study_objects_FINAL.RData")
)

cat("\nDONE. Maryland outputs saved in:\n")
cat(out_dir, "\n")
cat("\nPanel input used:\n")
cat(panel_input_used, "\n")
