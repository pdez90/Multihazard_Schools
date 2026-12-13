# ============================================================
# 13a_colorado.R
# State facility case study: Colorado
#
# Lifted from SchoolDistricts.Rmd ("#Colorado" lines 15008-15851).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (lines marked "# CHANGED").
#   - It reads the state facility files from data/raw/state_facilities/colorado.
#   - NEW CODE, not in the Rmd: section 7b adds the adjusted hazard-facility regressions,
#     which the Rmd never contained. They mirror the Maryland and Florida models, add
#     specification variants (unadjusted, unweighted, excluding CDE-modeled campuses) and
#     report Benjamini-Hochberg q-values within the Colorado family.
#   - NEW CODE, not in the Rmd: section 7c joins CDE's district HVAC summary
#     (260604-State_HVAC_Systems_SCI.xlsx) and models HVAC condition on hazards.
#     The Academy 20 system-level HVAC file is documented but not used.
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #Colorado  (Rmd lines 15008-15851)
# ---------------------------------------------------------------

# ============================================================
# COLORADO-ONLY STATE CASE STUDY — FINAL CLEAN STAND-ALONE CHUNK
# Facility conditions + district climate hazards + maps
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
  library(stringr)
  library(ggplot2)
  library(fst)
  library(sf)
  library(viridis)
  library(dplyr)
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
co_file <- CO_FACILITIES_XLSX  # CHANGED: path from R/00_config.R

out_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL")
tables_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
objects_dir <- file.path(out_dir, "objects")

for (dd in c(out_dir, tables_dir, fig_dir, objects_dir)) {
  dir.create(dd, recursive = TRUE, showWarnings = FALSE)
}

reference_year_for_age <- 2026L
hazard_avg_year_start <- as.integer(ANALYSIS_START)
hazard_avg_year_end <- as.integer(ANALYSIS_END)

if (!any(file.exists(c(panel_rdata, panel_fst, panel_csv)))) {
  stop("No final analytic panel found in: ", final_dir)
}
if (!file.exists(district_panel_rdata)) stop("Missing: ", district_panel_rdata)
if (!file.exists(co_file)) stop("Missing: ", co_file)

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------

safe_num <- function(x) {
  if (is.null(x)) return(rep(NA_real_, 0))
  if (is.numeric(x)) {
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

clean_name <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("&", " and ", x)
  x <- gsub("'", "", x)
  x <- gsub("\\.", " ", x)
  x <- gsub("-", " ", x)
  x <- gsub(",", " ", x)
  x <- gsub("\\bjoint\\b", "jt", x)
  x <- gsub("\\bpublic\\b|\\bschools\\b|\\bschool\\b|\\bdistrict\\b", " ", x)
  x <- gsub("\\bno\\b|\\bnumber\\b|\\bof\\b|\\bthe\\b|\\bin\\b|\\band\\b|\\bstate\\b|\\bcolorado\\b", " ", x)
  x <- gsub("\\bcounty\\b|\\bcounties\\b", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

clean_co_key <- function(x) {
  x <- clean_name(x)
  x <- gsub("\\bre ([0-9]+[a-z]*)\\b", "re \\1", x)
  x <- gsub("\\br ([0-9]+[a-z]*)\\b", "r \\1", x)
  x <- gsub("\\brj ([0-9]+[a-z]*)\\b", "rj \\1", x)
  trimws(gsub("\\s+", " ", x))
}

extract_co_code <- function(x) {
  z <- tolower(as.character(x))
  z <- gsub("[-\\.,]", " ", z)
  z <- gsub("\\s+", " ", z)
  code <- str_extract(
    z,
    "\\b(re|r|rj|jt r|jt|j|c|d|rc)\\s*\\d+[a-z]*\\b|\\b\\d+[a-z]*\\b"
  )
  code <- gsub("\\s+", "", code)
  code[code %in% c("1", "2")] <- NA_character_
  code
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

pick_first <- function(candidates, nms) {
  candidates <- tolower(candidates)
  nms_lower <- tolower(nms)
  hit <- candidates[candidates %in% nms_lower]
  if (length(hit) == 0) return(NA_character_)
  nms[match(hit[1], nms_lower)]
}

pick_grep <- function(patterns, nms) {
  nms_lower <- tolower(nms)
  for (pat in patterns) {
    hit <- nms[grepl(pat, nms_lower)]
    if (length(hit) > 0) return(hit[1])
  }
  NA_character_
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
  if (length(x) == 0) NA_real_ else as.numeric(quantile(x, p, names = FALSE))
}

max_nonmissing <- function(x) {
  x <- safe_num(x)
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else max(x)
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

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits, big.mark = ","))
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

save_word_table <- function(x, name) {
  fwrite(x, file.path(tables_dir, paste0(name, ".csv")))
  fwrite(x, file.path(tables_dir, paste0(name, ".txt")), sep = "\t")
}

# ------------------------------------------------------------
# 2) LOAD DISTRICT-YEAR PANEL
# ------------------------------------------------------------

if (file.exists(panel_rdata)) {
  e <- new.env()
  load(panel_rdata, envir = e)
  objs <- ls(e)
  obj <- objs[vapply(objs, function(o) is.data.frame(e[[o]]) || is.data.table(e[[o]]), logical(1))]
  obj <- obj[which.max(vapply(obj, function(o) nrow(e[[o]]), integer(1)))]
  district_year <- as.data.table(e[[obj]])
} else if (file.exists(panel_fst)) {
  district_year <- as.data.table(read_fst(panel_fst))
} else {
  district_year <- fread(panel_csv)
}

setnames(district_year, names(district_year), tolower(names(district_year)))

id_col <- pick_first(
  c("join_id", "leaid", "ncesdistrictid", "nces_district_id", "district_id", "nces_id", "geoid"),
  names(district_year)
)
if (is.na(id_col)) stop("Could not identify district ID column.")
if (id_col != "join_id") setnames(district_year, id_col, "join_id")

district_year[, join_id := std_join_id(join_id)]
district_year[, year := as.integer(year)]
district_year[, state_fips := substr(join_id, 1, 2)]
district_year <- district_year[state_fips == "08"]

name_col <- pick_first(
  c("ccd_dir_lea_name", "district_name", "district_name_latest", "lea_name", "agency_name", "name"),
  names(district_year)
)
district_year[, district_name := if (is.na(name_col)) join_id else as.character(get(name_col))]
district_year[, district_name_clean := clean_co_key(district_name)]
district_year[, district_code := extract_co_code(district_name)]

nces_col <- pick_first(
  c("nces_urbanicity_4cat", "nces_locale_group4", "nces_urbanicity", "locale_4cat"),
  names(district_year)
)

if (!is.na(nces_col)) {
  district_year[, nces_urbanicity_4cat := as.character(get(nces_col))]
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

co_panel <- district_year[year >= hazard_avg_year_start & year <= hazard_avg_year_end]
for (v in unname(hazard_vars)) co_panel[, (v) := safe_num(get(v))]

co_covars <- co_panel[
  ,
  c(
    .(
      panel_name = district_name[which(!is.na(district_name))[1]],
      panel_name_clean = district_name_clean[which(!is.na(district_name_clean))[1]],
      panel_code = district_code[which(!is.na(district_code))[1]],
      n_years_hazard_avg = uniqueN(year),
      nces_urbanicity_4cat = names(sort(table(nces_urbanicity_4cat), decreasing = TRUE))[1]
    ),
    lapply(.SD, mean_nonmissing)
  ),
  by = join_id,
  .SDcols = c(unname(hazard_vars), "log_pop_density")
]

setnames(co_covars, unname(hazard_vars), paste0("avg_", make.names(names(hazard_vars))))
hazard_avg_vars <- paste0("avg_", make.names(names(hazard_vars)))
names(hazard_avg_vars) <- names(hazard_vars)

panel_names <- unique(co_covars[, .(
  join_id, panel_name, panel_name_clean, panel_code
)])

# ------------------------------------------------------------
# 3) LOAD AND CLEAN COLORADO FACILITY DATA
# ------------------------------------------------------------

sheets <- excel_sheets(co_file)

co_raw <- rbindlist(lapply(sheets, function(sh) {
  x <- as.data.table(read_excel(co_file, sheet = sh, guess_max = 50000))
  if (nrow(x) == 0) return(NULL)
  setnames(x, names(x), make.names(tolower(names(x)), unique = TRUE))
  x[, source_sheet := sh]
  x
}), fill = TRUE)

district_col <- pick_grep(c("district.*boces.*name", "district.*name"), names(co_raw))
campus_col <- pick_grep(c("campus.*name", "facility.*name", "school.*name"), names(co_raw))
sqft_col <- pick_grep(c("campus.*area.*sf", "area.*sf", "sq.*ft", "square"), names(co_raw))
year_col <- pick_grep(c("year.*constructed", "year.*built", "construction.*year"), names(co_raw))
fci_col <- pick_grep(c("campus.*fci", "\\bfci\\b"), names(co_raw))
adequacy_col <- pick_grep(c("campus.*adequacy.*index", "adequacy"), names(co_raw))
condition_budget_col <- pick_grep(c("condition.*budget"), names(co_raw))
replacement_value_col <- pick_grep(c("campus.*replacement.*value", "replacement.*value"), names(co_raw))

detected_cols <- data.table(
  field = c(
    "district", "campus", "sqft", "year_constructed", "fci",
    "condition_budget", "replacement_value", "adequacy"
  ),
  detected_column = c(
    district_col, campus_col, sqft_col, year_col, fci_col,
    condition_budget_col, replacement_value_col, adequacy_col
  )
)

fwrite(detected_cols, file.path(tables_dir, "CHECK_CO_detected_columns.csv"))
print(detected_cols)

if (is.na(district_col)) stop("Could not detect Colorado district column.")

co_raw[, facility_district_name := as.character(get(district_col))]
co_raw <- co_raw[!is.na(facility_district_name) & nzchar(facility_district_name)]

co_raw[, facility_name_tmp := if (!is.na(campus_col)) as.character(get(campus_col)) else NA_character_]

co_raw <- co_raw[
  !grepl("\\btotal\\b|statewide", tolower(facility_district_name)) &
    !grepl("\\btotal\\b", tolower(facility_name_tmp))
]

co_raw[, facility_name_tmp := NULL]

co_raw[, statewide_authorizer := grepl(
  "charter school institute|boces|expeditionary boces|colorado school for deaf|statewide",
  tolower(facility_district_name)
)]

co_raw[, facility_name := if (!is.na(campus_col)) as.character(get(campus_col)) else facility_district_name]
co_raw[, facility_sqft := if (!is.na(sqft_col)) safe_num(get(sqft_col)) else NA_real_]
co_raw[, facility_age := if (!is.na(year_col)) reference_year_for_age - safe_num(get(year_col)) else NA_real_]

# FCI: use Campus FCI when available; otherwise calculate from budget/replacement value.
co_raw[, fci_direct := if (!is.na(fci_col)) safe_num(get(fci_col)) else NA_real_]
co_raw[, condition_budget_num := if (!is.na(condition_budget_col)) safe_num(get(condition_budget_col)) else NA_real_]
co_raw[, replacement_value_num := if (!is.na(replacement_value_col)) safe_num(get(replacement_value_col)) else NA_real_]
co_raw[, fci_calc := fifelse(
  is.finite(condition_budget_num) & is.finite(replacement_value_num) & replacement_value_num > 0,
  condition_budget_num / replacement_value_num,
  NA_real_
)]
co_raw[, fci := fifelse(is.finite(fci_direct), fci_direct, fci_calc)]

co_raw[, adequacy_index := if (!is.na(adequacy_col)) safe_num(get(adequacy_col)) else NA_real_]

co_raw[facility_sqft <= 0 | !is.finite(facility_sqft), facility_sqft := NA_real_]
co_raw[facility_age < 0 | facility_age > 250 | !is.finite(facility_age), facility_age := NA_real_]
co_raw[fci > 1.5, fci := fci / 100]
co_raw[fci < 0 | fci > 1 | !is.finite(fci), fci := NA_real_]
co_raw[adequacy_index > 1.5, adequacy_index := adequacy_index / 100]
co_raw[adequacy_index < 0 | adequacy_index > 1 | !is.finite(adequacy_index), adequacy_index := NA_real_]

co_raw[, facility_district_clean := clean_co_key(facility_district_name)]
co_raw[, facility_code := extract_co_code(facility_district_name)]

cat("\nMountain Valley cleaned source row:\n")
print(
  co_raw[
    grepl("mountain\\s*valley", facility_district_name, ignore.case = TRUE),
    .(
      facility_district_name,
      facility_name,
      facility_sqft,
      facility_age,
      fci_direct,
      condition_budget_num,
      replacement_value_num,
      fci_calc,
      fci,
      adequacy_index
    )
  ]
)

co_district <- co_raw[
  statewide_authorizer == FALSE,
  .(
    n_facilities = .N,
    n_facilities_with_age = sum(is.finite(facility_age)),
    n_facilities_with_sqft = sum(is.finite(facility_sqft)),
    facility_sqft_total = sum(facility_sqft, na.rm = TRUE),
    facility_age_mean = safe_weighted_mean(facility_age, facility_sqft),
    facility_age_p75 = safe_weighted_quantile(facility_age, facility_sqft, 0.75),
    facility_age_max = max_nonmissing(facility_age),
    fci_mean = safe_weighted_mean(fci, facility_sqft),
    fci_p75 = safe_weighted_quantile(fci, facility_sqft, 0.75),
    adequacy_mean = safe_weighted_mean(adequacy_index, facility_sqft),
    poor_condition_pct = ifelse(
      sum(is.finite(fci)) > 0,
      100 * safe_weighted_mean(as.integer(fci >= 0.30), facility_sqft),
      NA_real_
    ),
    facility_code = facility_code[which(!is.na(facility_code))[1]]
  ),
  by = .(facility_district_name, facility_district_clean)
]

fwrite(co_raw, file.path(tables_dir, "CHECK_CO_facility_level_cleaned.csv"))
fwrite(co_district, file.path(tables_dir, "CHECK_CO_district_level_aggregated_before_join.csv"))

# ------------------------------------------------------------
# 4) JOIN FACILITIES TO ANALYTIC-PANEL DISTRICTS
# ------------------------------------------------------------

co_raw[, facility_key := facility_district_clean]
panel_names[, panel_key := panel_name_clean]

co_raw_joined <- copy(co_raw[statewide_authorizer == FALSE])
co_raw_joined[, `:=`(
  join_id = NA_character_,
  panel_name = NA_character_,
  match_method = NA_character_,
  fuzzy_distance = NA_real_
)]

manual_id_xwalk <- data.table(
  facility_regex = c(
    "south\\s*conejos", "plateau\\s*valley", "platte\\s*valley.*re[- ]?3", "platte\\s*canyon",
    "bayfield", "boulder\\s*valley", "calhan", "cheraw", "cherry\\s*creek",
    "cheyenne\\s*mountain", "colorado\\s*springs", "dolores\\s*county",
    "kiowa\\s*county|kiowa\\s*re[- ]?1", "kiowa\\s*c[- ]?2", "eads\\s*re[- ]?1",
    "ellicott", "fountain", "fowler", "hanover", "genoa|hugo", "ignacio",
    "julesburg", "weld\\s*county\\s*re[- ]?7|weld\\s*re[- ]?7", "west\\s*grand",
    "north\\s*conejos", "east\\s*otero", "thompson", "manitou\\s*springs",
    "meeker", "moffat\\s*county", "lewis|palmer", "ouray", "rangely",
    "ridgway", "rocky\\s*ford", "swink", "brush", "delta", "miami|yoder",
    "weldon\\s*valley", "wiggins", "englewood", "center", "edison",
    "weld\\s*re[- ]?8", "fort\\s*morgan", "manzanola", "buffalo", "plateau\\b",
    "peyton", "weld\\s*re[- ]?4", "district\\s*49|\\b49\\b", "adams.*arapahoe|28j",
    "denver", "westminster", "widefield", "canon", "elizabeth", "garfield\\s*16",
    "ault|highland", "stratton", "briggsdale", "cotopaxi", "custer", "pawnee",
    "prairie", "plainview", "revere", "eaton", "frenchman", "valley\\s*re[- ]?1$",
    "mountain\\s*valley", "st\\s*vrain", "weld\\s*county\\s*re[- ]?1|weld\\s*re[- ]?1$",
    "johnstown|milliken", "weld.*re[- ]?3j", "hi[- ]?plains", "academy\\s*20",
    "adams\\s*county\\s*14", "aspen", "greeley", "harrison", "littleton", "mapleton",
    "pueblo\\s*city", "trinidad", "upper\\s*rio", "moffat\\s*2", "arriba|flagler",
    "de\\s*beque", "sanford", "silverton",
    # Added in the December 2026 audit: these three districts were dropped before.
    "27j", "estes\\s*park", "creede", "platte\\s*valley.*re[- ]?7"
  ),
  join_id = c(
    "0802130", "0803030", "0806000", "0802370", "0802400", "0802490", "0802730",
    "0802880", "0802910", "0802940", "0803060", "0803420", "0803510", "0805010",
    "0803510", "0803750", "0804080", "0804110", "0804500", "0804740", "0804770",
    "0804860", "0804950", "0805070", "0805100", "0805130", "0805400", "0805490",
    "0805610", "0805730", "0805820", "0805970", "0806180", "0806210", "0806270",
    "0806840", "0802610", "0803330", "0805670", "0807140", "0807290", "0803780",
    "0802850", "0803630", "0804020", "0804050", "0805520", "0805640", "0806030",
    "0806060", "0807350", "0803870", "0802340", "0803360", "0807230", "0806480",
    "0802790", "0803720", "0804380", "0802310", "0806780", "0802550", "0803120",
    "0807200", "0804440", "0806720", "0806930", "0806000", "0803600", "0803930",
    "0806690", "0806300", "0805370", "0804200", "0804830", "0804920", "0806510",
    "0801920", "0801950", "0802280", "0804410", "0804530", "0805310", "0805550",
    "0806120", "0806960", "0803300", "0805700", "0802260", "0803240", "0806390",
    "0806570", "0802580", "0803810", "0803150", "0804950"
  )
)

manual_id_xwalk <- merge(
  manual_id_xwalk,
  panel_names[, .(join_id, manual_panel_name = panel_name)],
  by = "join_id",
  all.x = TRUE
)

fwrite(manual_id_xwalk, file.path(tables_dir, "CHECK_CO_manual_id_xwalk.csv"))

for (ii in seq_len(nrow(manual_id_xwalk))) {
  hit <- grepl(manual_id_xwalk$facility_regex[ii], co_raw_joined$facility_district_name, ignore.case = TRUE) |
    grepl(manual_id_xwalk$facility_regex[ii], co_raw_joined$facility_district_clean, ignore.case = TRUE)

  co_raw_joined[
    hit & is.na(join_id),
    `:=`(
      join_id = manual_id_xwalk$join_id[ii],
      panel_name = manual_id_xwalk$manual_panel_name[ii],
      match_method = "manual_regex_id"
    )
  ]
}

hard_override <- function(pattern, correct_join_id, label) {
  hit <- grepl(pattern, co_raw_joined$facility_district_name, ignore.case = TRUE) |
    grepl(pattern, co_raw_joined$facility_district_clean, ignore.case = TRUE)

  co_raw_joined[
    hit,
    `:=`(
      join_id = correct_join_id,
      panel_name = panel_names[join_id == correct_join_id, panel_name][1],
      match_method = paste0("hard_override_", label),
      fuzzy_distance = NA_real_
    )
  ]
}

hard_override("^\\s*mountain\\s*valley\\s*re\\s*1\\s*$", "0806300", "mountain_valley")
hard_override("^\\s*platte\\s*valley\\s*re[- ]?7\\s*$", "0804950", "platte_valley")
hard_override("^\\s*eads\\s*re[- ]?1\\s*$", "0803510", "eads_re1")

exact_xwalk <- unique(panel_names[, .(
  facility_key = panel_key,
  exact_join_id = join_id,
  exact_panel_name = panel_name
)])

co_raw_joined <- merge(co_raw_joined, exact_xwalk, by = "facility_key", all.x = TRUE)

co_raw_joined[
  is.na(join_id) & !is.na(exact_join_id),
  `:=`(
    join_id = exact_join_id,
    panel_name = exact_panel_name,
    match_method = "exact_standardized_name"
  )
]

co_raw_joined[, c("exact_join_id", "exact_panel_name") := NULL]

co_raw_joined <- unique(co_raw_joined)

co_join_facility_agg <- co_raw_joined[
  !is.na(join_id),
  .(
    n_facilities = .N,
    n_facilities_with_age = sum(is.finite(facility_age)),
    n_facilities_with_sqft = sum(is.finite(facility_sqft)),
    facility_sqft_total = sum(facility_sqft, na.rm = TRUE),
    facility_age_mean = safe_weighted_mean(facility_age, facility_sqft),
    facility_age_p75 = safe_weighted_quantile(facility_age, facility_sqft, 0.75),
    facility_age_max = max_nonmissing(facility_age),
    fci_mean = safe_weighted_mean(fci, facility_sqft),
    fci_p75 = safe_weighted_quantile(fci, facility_sqft, 0.75),
    adequacy_mean = safe_weighted_mean(adequacy_index, facility_sqft),
    poor_condition_pct = ifelse(
      sum(is.finite(fci)) > 0,
      100 * safe_weighted_mean(as.integer(fci >= 0.30), facility_sqft),
      NA_real_
    )
  ),
  by = join_id
]

co_joined <- merge(
  co_join_facility_agg,
  co_covars,
  by = "join_id",
  all.x = TRUE
)

fwrite(co_raw_joined, file.path(tables_dir, "CHECK_CO_facility_rows_joined.csv"))
fwrite(co_join_facility_agg, file.path(tables_dir, "CHECK_CO_facility_aggregated_to_join_id.csv"))
fwrite(co_joined, file.path(tables_dir, "CO_state_case_study_analysis_dataset.csv"))

cat("\nMountain Valley aggregated row after FCI fix:\n")
print(co_join_facility_agg[join_id == "0806300"])

# ------------------------------------------------------------
# 5) TABLES
# ------------------------------------------------------------

facility_outcomes <- c(
  "facility_age_mean",
  "facility_age_p75",
  "facility_age_max",
  "fci_mean",
  "fci_p75",
  "adequacy_mean",
  "poor_condition_pct"
)

outcome_labels <- c(
  facility_age_mean = "Mean facility age",
  facility_age_p75 = "P75 facility age",
  facility_age_max = "Maximum facility age",
  fci_mean = "Mean FCI",
  fci_p75 = "P75 FCI",
  adequacy_mean = "Mean adequacy index",
  poor_condition_pct = "Poor-condition facilities (%)"
)

table_s16_co <- rbindlist(lapply(facility_outcomes, function(y) {
  z <- safe_num(co_joined[[y]])
  data.table(
    Outcome = outcome_labels[y],
    Districts = sum(is.finite(z)),
    Mean = mean_nonmissing(z),
    Median = median_nonmissing(z),
    P25 = pctl(z, 0.25),
    P75 = pctl(z, 0.75),
    Min = ifelse(any(is.finite(z)), min(z, na.rm = TRUE), NA_real_),
    Max = ifelse(any(is.finite(z)), max(z, na.rm = TRUE), NA_real_)
  )
}), fill = TRUE)

for (cc in c("Mean", "Median", "P25", "P75", "Min", "Max")) {
  table_s16_co[, (cc) := fmt_num(get(cc), 2)]
}

save_word_table(table_s16_co, "Table_S16_CO_facility_condition_descriptives_word_ready")

# ------------------------------------------------------------
# 6) MAPS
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

load_best_co_geometry <- function() {
  e <- new.env()
  load(district_panel_rdata, envir = e)

  sf_objs <- ls(e)[vapply(ls(e), function(x) inherits(e[[x]], "sf"), logical(1))]
  if (length(sf_objs) == 0) stop("No sf object found in district_panel_rdata")

  geom_inventory <- rbindlist(lapply(sf_objs, function(obj) {
    shp <- e[[obj]]
    ids <- extract_join_id_from_sf(shp)
    ids <- ids[substr(ids, 1, 2) == "08"]
    data.table(
      sf_object = obj,
      n_co_ids = uniqueN(ids),
      overlap_panel = length(intersect(unique(ids), panel_names$join_id)),
      overlap_facility = length(intersect(unique(ids), co_join_facility_agg$join_id))
    )
  }), fill = TRUE)

  fwrite(geom_inventory, file.path(tables_dir, "CHECK_CO_geometry_inventory.csv"))

  best_obj <- geom_inventory[which.max(overlap_panel + overlap_facility)]$sf_object
  shp <- e[[best_obj]]
  names(shp) <- tolower(names(shp))

  shp$join_id_original_geometry <- extract_join_id_from_sf(shp)
  shp$join_id <- shp$join_id_original_geometry
  shp <- shp[substr(shp$join_id, 1, 2) == "08", ]

  if ("year" %in% names(shp)) {
    shp$year <- suppressWarnings(as.integer(shp$year))
    shp <- shp[order(shp$join_id, -shp$year), ]
  }

  shp
}

co_geom <- load_best_co_geometry()

geom_names <- tolower(paste(
  if ("nces_name" %in% names(co_geom)) co_geom$nces_name else "",
  if ("district_name" %in% names(co_geom)) co_geom$district_name else ""
))

co_geom$join_id_before_name_patch <- co_geom$join_id
co_geom$join_id[grepl("platte\\s*valley.*re[- ]?3", geom_names)] <- "0806000"
co_geom$join_id[grepl("platte\\s*valley.*re[- ]?7", geom_names)] <- "0804950"
co_geom$join_id[grepl("eads|kiowa\\s*county", geom_names)] <- "0803510"

map_data <- merge(
  panel_names,
  co_join_facility_agg,
  by = "join_id",
  all.x = TRUE
)

co_geom_map <- merge(
  co_geom,
  map_data,
  by = "join_id",
  all.x = TRUE
)

map_dt <- as.data.table(sf::st_drop_geometry(co_geom_map))

grey_by_metric <- rbindlist(list(
  map_dt[is.na(facility_age_mean), .(metric = "Mean facility age", join_id, panel_name, nces_name, district_name)],
  map_dt[is.na(fci_mean), .(metric = "Mean FCI", join_id, panel_name, nces_name, district_name)],
  map_dt[is.na(adequacy_mean), .(metric = "Mean adequacy index", join_id, panel_name, nces_name, district_name)],
  map_dt[is.na(n_facilities), .(metric = "Matched facilities", join_id, panel_name, nces_name, district_name)]
), fill = TRUE)

cat("\nGrey districts by metric:\n")
print(grey_by_metric)

fwrite(grey_by_metric, file.path(tables_dir, "CHECK_CO_grey_districts_by_metric_final.csv"))

make_co_choropleth <- function(fill_var, fill_label, filename_stub, title, subtitle) {
  p <- ggplot(co_geom_map) +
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

  ggsave(file.path(fig_dir, paste0(filename_stub, ".png")), p, width = 11, height = 8, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(filename_stub, ".pdf")), p, width = 11, height = 8, bg = "white")
  p
}

p_map_age <- make_co_choropleth(
  "facility_age_mean",
  "Mean facility age",
  "Figure_CO_map_mean_facility_age",
  "Colorado district-level school facility age",
  "Districts shaded by mean campus age"
)

p_map_fci <- make_co_choropleth(
  "fci_mean",
  "Mean FCI",
  "Figure_CO_map_mean_fci",
  "Colorado district-level facility condition",
  "Districts shaded by mean Campus FCI; higher FCI indicates poorer condition"
)

p_map_adequacy <- make_co_choropleth(
  "adequacy_mean",
  "Mean adequacy index",
  "Figure_CO_map_mean_adequacy",
  "Colorado district-level facility adequacy",
  "Districts shaded by mean campus adequacy index"
)

p_map_facility_count <- make_co_choropleth(
  "n_facilities",
  "Matched facilities",
  "Figure_CO_map_matched_facility_count",
  "Colorado matched school facilities per district",
  "Districts shaded by number of matched facilities"
)

# ------------------------------------------------------------
# 7) COMBINED 4-PANEL MAP
# ------------------------------------------------------------

make_panel_map <- function(fill_var, fill_label, panel_title) {
  ggplot(co_geom_map) +
    geom_sf(aes(fill = .data[[fill_var]]), color = "white", linewidth = 0.04) +
    scale_fill_viridis_c(option = "magma", na.value = "grey85", name = fill_label) +
    labs(title = panel_title) +
    theme_void(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 12),
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8),
      legend.position = "right"
    )
}

map_A <- make_panel_map("facility_age_mean", "Mean age", "A) Mean facility age")
map_B <- make_panel_map("fci_mean", "Mean FCI", "B) Mean FCI")
map_C <- make_panel_map("adequacy_mean", "Mean adequacy", "C) Mean adequacy index")
map_D <- make_panel_map("n_facilities", "Facilities", "D) Matched facilities")

combined_maps <- (map_A | map_B) / (map_C | map_D) +
  plot_annotation(
    title = "Colorado district-level school facility conditions",
    subtitle = "District-level facility metrics from Colorado facilities data matched to analytic-panel school district geometries",
    caption = "Grey = district with no matched non-missing value for that specific metric."
  ) &
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9)
  )

ggsave(file.path(fig_dir, "Figure_CO_facility_maps_combined_4panel.png"),
       combined_maps, width = 16, height = 11, dpi = 300, bg = "white")

ggsave(file.path(fig_dir, "Figure_CO_facility_maps_combined_4panel.pdf"),
       combined_maps, width = 16, height = 11, bg = "white")


# ------------------------------------------------------------
# 7b) ADJUSTED HAZARD-FACILITY MODELS  (NEW CODE, not in the Rmd)
# The Rmd's Colorado chunk stops at descriptives and maps. These models mirror the
# Maryland and Florida case studies: one lm per facility outcome and hazard, with the
# 2013-2020 district hazard average as the predictor and log population density and NCES
# urbanicity as covariates. Variants test how the results depend on the specification.
# ------------------------------------------------------------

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

# Aggregates joined facility rows to districts. weighted = TRUE matches the descriptives
# (square-footage weights). drop_modeled = TRUE keeps only campuses CDE assessed in person.
co_aggregate <- function(rows, weighted = TRUE, drop_modeled = FALSE) {
  r <- copy(rows[!is.na(join_id)])
  if (drop_modeled) r <- r[!(tolower(trimws(as.character(modeled))) %in% c("yes", "y", "true", "1"))]
  r[, w_use := if (weighted) facility_sqft else 1]
  r[, .(
    n_facilities = .N,
    facility_age_mean = safe_weighted_mean(facility_age, w_use),
    facility_age_p75 = safe_weighted_quantile(facility_age, w_use, 0.75),
    facility_age_max = max_nonmissing(facility_age),
    fci_mean = safe_weighted_mean(fci, w_use),
    fci_p75 = safe_weighted_quantile(fci, w_use, 0.75),
    adequacy_mean = safe_weighted_mean(adequacy_index, w_use),
    poor_condition_pct = ifelse(sum(is.finite(fci)) > 0,
                                100 * safe_weighted_mean(as.integer(fci >= 0.30), w_use), NA_real_)
  ), by = join_id]
}

co_specs <- list(
  main = list(label = "Adjusted, sqft-weighted, all campuses", weighted = TRUE, drop_modeled = FALSE,
              covars = c("log_pop_density", "nces_urbanicity_4cat")),
  unadjusted = list(label = "Unadjusted, sqft-weighted, all campuses", weighted = TRUE, drop_modeled = FALSE,
                    covars = character(0)),
  unweighted = list(label = "Adjusted, unweighted campus means, all campuses", weighted = FALSE, drop_modeled = FALSE,
                    covars = c("log_pop_density", "nces_urbanicity_4cat")),
  no_modeled = list(label = "Adjusted, sqft-weighted, excluding CDE-modeled campuses", weighted = TRUE, drop_modeled = TRUE,
                    covars = c("log_pop_density", "nces_urbanicity_4cat"))
)

co_model_results <- rbindlist(lapply(names(co_specs), function(s) {
  sp <- co_specs[[s]]
  d <- merge(co_aggregate(co_raw_joined, sp$weighted, sp$drop_modeled), co_covars, by = "join_id", all.x = TRUE)
  res <- rbindlist(lapply(facility_outcomes, function(y) {
    rbindlist(lapply(names(hazard_avg_vars), function(h) {
      ans <- fit_lm_one(d, y = y, x = hazard_avg_vars[[h]], covars = sp$covars)
      ans[, `:=`(hazard = h, outcome_label = outcome_labels[y])]
      ans
    }), fill = TRUE)
  }), fill = TRUE)
  # Benjamini-Hochberg q-values within the Colorado family for this specification,
  # as in 15_reviewer_analyses.R.
  res[status == "ok", q_bh := p.adjust(p, method = "BH")]
  res[, `:=`(spec = s, spec_label = sp$label, n_campuses_used = sum(d$n_facilities, na.rm = TRUE))]
  res
}), fill = TRUE)

fwrite(co_model_results, file.path(tables_dir, "CO_adjusted_hazard_facility_models_full.csv"))
fwrite(co_model_results[status != "ok"], file.path(tables_dir, "CHECK_CO_skipped_or_failed_models.csv"))

co_model_ok <- co_model_results[status == "ok"]
co_model_ok[, cell := fmt_est(estimate, se, p, 3)]

table_s17_co <- dcast(co_model_ok[spec == "main"], outcome_label ~ hazard, value.var = "cell")
setnames(table_s17_co, "outcome_label", "Outcome")
save_word_table(table_s17_co, "Table_S17_CO_adjusted_hazard_facility_models_word_ready")

table_s17_co_specs <- dcast(co_model_ok, outcome_label + hazard ~ spec, value.var = "cell")
save_word_table(table_s17_co_specs, "Table_S17b_CO_models_by_specification_word_ready")

plot_co <- co_model_ok[spec == "main" & outcome_label %in% c("Mean FCI", "Mean adequacy index",
                                                             "Poor-condition facilities (%)", "Mean facility age")]
if (nrow(plot_co) > 0) {
  plot_co[, `:=`(ci_low = estimate - 1.96 * se, ci_high = estimate + 1.96 * se,
                 hazard = factor(hazard, levels = rev(names(hazard_avg_vars))))]
  p_coef_co <- ggplot(plot_co, aes(x = estimate, y = hazard)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = 0, orientation = "y") +
    geom_point(size = 1.8) +
    facet_wrap(~ outcome_label, scales = "free_x") +
    labs(
      title = "Colorado case study: adjusted associations between climate hazards and facility conditions",
      subtitle = "Models control for NCES urbanicity and log(population density + 1)",
      x = "Coefficient estimate with 95% CI", y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))
  ggsave(file.path(fig_dir, "Figure_CO_hazard_facility_coefficients.png"), p_coef_co, width = 12, height = 7, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, "Figure_CO_hazard_facility_coefficients.pdf"), p_coef_co, width = 12, height = 7, bg = "white")
}


# ------------------------------------------------------------
# 7c) HVAC CONDITION MODELS  (NEW CODE, not in the Rmd)
# Joins CDE's district HVAC summary (260604-State_HVAC_Systems_SCI.xlsx) to the
# panel districts by name, using the same facility-district-to-join_id matches as
# the campus file. SCI is HVAC needs divided by HVAC replacement cost (higher = worse).
# Models match section 7b (main specification).
# ------------------------------------------------------------

hvac_file <- file.path(dirname(CO_FACILITIES_XLSX), "260604-State_HVAC_Systems_SCI.xlsx")

if (file.exists(hvac_file)) {
  hvac <- as.data.table(read_excel(hvac_file))
  setnames(hvac, c("hvac_district_name", "hvac_replacement_cost", "hvac_needs", "hvac_sci_reported"))
  hvac[, facility_district_name := trimws(sub("\\s*Total\\s*$", "", hvac_district_name))]

  name_to_join <- unique(co_raw_joined[!is.na(join_id), .(facility_district_name = trimws(facility_district_name), join_id)])
  hvac <- merge(hvac, name_to_join, by = "facility_district_name", all.x = TRUE)
  fwrite(hvac[is.na(join_id), .(hvac_district_name)], file.path(tables_dir, "CHECK_CO_hvac_unmatched_names.csv"))

  # Share of each district's square footage on campuses CDE modeled rather than inspected.
  modeled_share <- co_raw_joined[!is.na(join_id), .(
    modeled_sqft_share = sum(facility_sqft[tolower(trimws(as.character(modeled))) %in% c("yes", "y", "true", "1")], na.rm = TRUE) /
      sum(facility_sqft, na.rm = TRUE)
  ), by = join_id]

  # Enrollment: the latest panel year with a value.
  co_enroll <- district_year[!is.na(join_id) & is.finite(safe_num(enrollment)) & safe_num(enrollment) > 0,
                             .(enrollment = safe_num(enrollment)[which.max(year)]), by = join_id]

  hvac_district <- hvac[!is.na(join_id), .(
    hvac_replacement_cost = sum(hvac_replacement_cost, na.rm = TRUE),
    hvac_needs = sum(hvac_needs, na.rm = TRUE)
  ), by = join_id]
  hvac_district[, hvac_sci := fifelse(hvac_replacement_cost > 0, hvac_needs / hvac_replacement_cost, NA_real_)]

  hvac_joined <- Reduce(function(a, b) merge(a, b, by = "join_id", all.x = TRUE),
                        list(hvac_district, co_join_facility_agg[, .(join_id, facility_sqft_total)],
                             modeled_share, co_enroll, co_covars))
  hvac_joined[, `:=`(
    hvac_needs_musd = hvac_needs / 1e6,
    hvac_needs_per_sqft = fifelse(facility_sqft_total > 0, hvac_needs / facility_sqft_total, NA_real_),
    hvac_needs_per_pupil = fifelse(enrollment > 0, hvac_needs / enrollment, NA_real_)
  )]
  fwrite(hvac_joined, file.path(tables_dir, "CO_hvac_analysis_dataset.csv"))

  hvac_outcomes <- c(
    hvac_sci = "HVAC system condition index",
    hvac_needs_musd = "HVAC needs ($ millions)",
    hvac_needs_per_sqft = "HVAC needs per sq ft ($)",
    hvac_needs_per_pupil = "HVAC needs per pupil ($)"
  )

  hvac_specs <- list(
    main = hvac_joined,
    mostly_inspected = hvac_joined[is.finite(modeled_sqft_share) & modeled_sqft_share < 0.5]
  )

  hvac_results <- rbindlist(lapply(names(hvac_specs), function(s) {
    res <- rbindlist(lapply(names(hvac_outcomes), function(y) {
      rbindlist(lapply(names(hazard_avg_vars), function(h) {
        ans <- fit_lm_one(hvac_specs[[s]], y = y, x = hazard_avg_vars[[h]],
                          covars = c("log_pop_density", "nces_urbanicity_4cat"))
        ans[, `:=`(hazard = h, outcome_label = hvac_outcomes[[y]])]
        ans
      }), fill = TRUE)
    }), fill = TRUE)
    res[status == "ok", q_bh := p.adjust(p, method = "BH")]
    res[, spec := s]
    res
  }), fill = TRUE)

  fwrite(hvac_results, file.path(tables_dir, "CO_hvac_hazard_models_full.csv"))
  hvac_ok <- hvac_results[status == "ok"]
  hvac_ok[, cell := fmt_est(estimate, se, p, 3)]
  table_co_hvac <- dcast(hvac_ok[spec == "main"], outcome_label ~ hazard, value.var = "cell")
  setnames(table_co_hvac, "outcome_label", "Outcome")
  save_word_table(table_co_hvac, "Table_CO_hvac_hazard_models_word_ready")

  # Descriptive gradient: HVAC condition by quartile of heat and smoke days.
  hvac_quartiles <- rbindlist(lapply(c("Heat", "Smoke >0 ug/m3"), function(h) {
    hv <- hazard_avg_vars[[h]]
    if (is.null(hv)) return(NULL)
    d <- copy(hvac_joined)
    d[, quartile := as.character(make_quartile(get(hv)))]
    # About a quarter of Colorado districts average zero heat days, which breaks quartiles.
    # Then the groups are zero days and thirds of the districts with any.
    if (all(is.na(d$quartile))) {
      x <- d[[hv]]
      pos <- x > 0 & is.finite(x)
      br <- quantile(x[pos], c(0, 1/3, 2/3, 1), na.rm = TRUE)
      d[, quartile := fifelse(get(hv) == 0, "0 days",
                              paste0("Tercile ", cut(get(hv), br, include.lowest = TRUE, labels = FALSE), " of >0"))]
    }
    d[!is.na(quartile), .(
      districts = .N,
      mean_hazard_days = mean(get(hv), na.rm = TRUE),
      mean_hvac_sci = mean(hvac_sci, na.rm = TRUE),
      median_hvac_sci = median(hvac_sci, na.rm = TRUE),
      mean_needs_per_pupil = mean(hvac_needs_per_pupil, na.rm = TRUE),
      mean_needs_per_sqft = mean(hvac_needs_per_sqft, na.rm = TRUE)
    ), by = quartile][order(quartile)][, hazard := h][]
  }), fill = TRUE)
  fwrite(hvac_quartiles, file.path(tables_dir, "Table_CO_hvac_by_hazard_quartile.csv"))

  plot_hvac <- hvac_ok[spec == "main"]
  if (nrow(plot_hvac) > 0) {
    plot_hvac[, `:=`(ci_low = estimate - 1.96 * se, ci_high = estimate + 1.96 * se,
                     hazard = factor(hazard, levels = rev(names(hazard_avg_vars))))]
    p_hvac <- ggplot(plot_hvac, aes(x = estimate, y = hazard)) +
      geom_vline(xintercept = 0, linetype = "dashed") +
      geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = 0, orientation = "y") +
      geom_point(size = 1.8) +
      facet_wrap(~ outcome_label, scales = "free_x") +
      labs(
        title = "Colorado: climate hazards and district HVAC condition",
        subtitle = "Models control for NCES urbanicity and log(population density + 1)",
        x = "Coefficient estimate with 95% CI", y = NULL
      ) +
      theme_minimal(base_size = 11) +
      theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))
    ggsave(file.path(fig_dir, "Figure_CO_hvac_hazard_coefficients.png"), p_hvac, width = 12, height = 7, dpi = 300, bg = "white")
    ggsave(file.path(fig_dir, "Figure_CO_hvac_hazard_coefficients.pdf"), p_hvac, width = 12, height = 7, bg = "white")
  }
}

# ------------------------------------------------------------
# 8) SAVE FINAL OBJECTS
# ------------------------------------------------------------

save(
  district_year,
  co_raw,
  co_district,
  panel_names,
  manual_id_xwalk,
  co_raw_joined,
  co_join_facility_agg,
  co_joined,
  co_model_results,
  co_geom_map,
  table_s16_co,
  grey_by_metric,
  file = file.path(objects_dir, "CO_state_case_study_objects_FINAL.RData")
)

cat("\nDONE. Outputs saved in:\n")
cat(out_dir, "\n")
