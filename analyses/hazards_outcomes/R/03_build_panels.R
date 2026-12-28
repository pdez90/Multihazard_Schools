# ============================================================
# 03_build_panels.R -- district x school-year panels linking hazards to outcomes.
#
# Writes (data/derived):
#   panel_scores_district_sy.fst    SEDA 2025.2 math and reading/ELA means (CS scale, SD units)
#   panel_absence_district_sy.fst   chronic absenteeism, CRDC (15+ days) and EDFacts (10%+ of days)
#   crdc_school_chronic_absence.fst school-level CRDC chronic absenteeism (for step 06)
# School year t = 1 July (t-1) to 30 June t, labelled by its spring year (sy).
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
suppressPackageStartupMessages(library(fst))
log_file <- file.path(LOG_DIR, "03_build_panels.log"); unlink(log_file)
# left-pad an id with zeros (written out, because zero-padding strings with formatC or sprintf
# differs between platforms)
pad <- function(x, n) {
  x <- sub("\\.0$", "", trimws(as.character(x)))
  paste0(strrep("0", pmax(0, n - nchar(x))), x)
}

# ---------------- hazards by school year ----------------
hz <- fst::read_fst(file.path(DERIVED_DIR, "district_schoolyear_hazards.fst"), as.data.table = TRUE)
hz <- hz[sy %in% SY_RANGE]
n_all <- nrow(hz)
# Keep district-years observed on every day of the school year (districts that enter or leave
# the boundary files part way through a school year are dropped).
hz <- hz[n_days >= 365]
say("school-year rows ", min(SY_RANGE), "-", max(SY_RANGE), ": ", n_all, "; with all days observed: ", nrow(hz), log = log_file)

# ---- mutually exclusive day types ("only" profiles) ----
# The daily file's combination columns are co-occurrence counts: heat_smoke counts every day
# with heat and smoke, whatever else happened that day. Days with exactly a given set S of
# hazards and no other follow by inclusion-exclusion over the supersets T of S:
#   only_S = sum over T containing S of (-1)^(|T|-|S|) * days_T
# These profiles are mutually exclusive, and with the no-hazard days they add up to n_days.
hn <- names(HAZARDS)
subsets <- unlist(lapply(1:5, function(k) combn(hn, k, simplify = FALSE)), recursive = FALSE)
col_of <- function(S) paste0("days_", paste(S, collapse = "_"))     # hazards kept in HAZARDS order
for (suf in c("", "_insession")) {
  for (S in subsets) {
    val <- rep(0, nrow(hz))
    for (Tset in subsets) if (all(S %in% Tset)) {
      val <- val + (-1)^(length(Tset) - length(S)) * hz[[paste0(col_of(Tset), suf)]]
    }
    set(hz, j = paste0("days_only_", paste(S, collapse = "_"), suf), value = val)
  }
  only_cols <- paste0("days_only_", vapply(subsets, paste, "", collapse = "_"), suf)
  stopifnot(all(as.matrix(hz[, ..only_cols]) >= 0))
  # the profiles add up to the days with any hazard, and those with k hazards to exactly_k
  stopifnot(all(rowSums(hz[, ..only_cols]) == hz[[paste0("days_any_hazard", suf)]]))
  for (k in 1:5) {
    kc <- only_cols[lengths(subsets) == k]
    stopifnot(all(rowSums(hz[, ..kc]) == hz[[paste0("days_exactly_", k, suf)]]))
  }
}
say("mutually exclusive day types built and checked against the hazard-count columns (", length(subsets), " profiles)", log = log_file)

# Covariates and heat missingness from the main analytic panel (calendar year).
cov <- fst::read_fst(PANEL_FST, as.data.table = TRUE,
                     columns = c("join_id", "year", "days_heat_eh_paper", "est_population_5_17",
                                 "est_population_5_17_poverty_pct", "nces_locale_group4",
                                 "urban_rural_status", "district_type", "pct_black", "pct_hispanic", "pct_white"))
setnames(cov, "join_id", "leaid")
# The main panel sets heat (and so every count that involves heat) to missing for district-years
# without a PRISM baseline. The daily file codes those days 0, so carry the panel's missingness
# over: a school year is missing if either calendar year it spans is missing.
heat_na <- cov[is.na(days_heat_eh_paper), .(leaid, year)]
na_key <- unique(rbind(heat_na[, .(leaid, sy = year)], heat_na[, .(leaid, sy = year + 1L)]))
na_key[, heat_missing := TRUE]
hz <- merge(hz, na_key, by = c("leaid", "sy"), all.x = TRUE)
hz[is.na(heat_missing), heat_missing := FALSE]
say("school-years with heat set to missing (no PRISM baseline): ", sum(hz$heat_missing), log = log_file)
day_cols <- grep("^days_", names(hz), value = TRUE)
# every variable that depends on heat: heat itself, any combination containing heat, all
# hazard-count variables (exactly_k, atleast_k, any_hazard) and all exclusive day types
heat_dep <- grep("^days_(heat|exactly_|atleast_|any_hazard|only_)", day_cols, value = TRUE)
for (v in heat_dep) set(hz, which(hz$heat_missing), v, NA_real_)
# Smoke, ozone and storms: the products cover only the lower 48 states and DC. Elsewhere the daily file holds zeros (or, for smoke,
# the value of the nearest mainland cell), so these counts are unknown, not zero.
for (v in setdiff(day_cols, c("days_heat", "days_burn", "days_heat_insession", "days_burn_insession"))) set(hz, which(hz$state_fips %in% c("02", "15", "60", "66", "69", "72", "78")), v, NA_real_)

# Covariates from the fall of the school year (calendar year t-1): SAIPE child poverty and
# school-age population, NCES locale. (The main panel's CCD enrollment column comes with the
# finance files and ends in 2020, so SAIPE school-age population is the size control.)
cv <- cov[, .(leaid, sy = year + 1L, est_population_5_17_poverty_pct, est_population_5_17,
              nces_locale_group4, urban_rural_status, district_type, pct_black, pct_hispanic, pct_white)]
panel <- merge(hz, cv, by = c("leaid", "sy"), all.x = TRUE)
panel[, log_pop517 := fifelse(est_population_5_17 > 0, log(est_population_5_17), NA_real_)]

# ---------------- SEDA 2025.2 test scores ----------------
seda <- fread(file.path(RAW_DIR, "seda", "seda_admindist_annualsub_cs_2025.2.csv"),
              select = c("sedaadmin", "sedaadminname", "year", "subcat", "subgroup", "tot_asmts_mth", "tot_asmts_rla",
                         "cs_mn_avg_mth_ol", "cs_mn_avg_rla_ol", "cs_mn_avg_mth_ol_se", "cs_mn_avg_rla_ol_se"))
seda <- seda[subcat == "all" & subgroup == "all"][, c("subcat", "subgroup") := NULL]
seda[, leaid := pad(sedaadmin, 7)]
setnames(seda, "year", "sy")
say("SEDA district-years (all students): ", nrow(seda), "; years: ", paste(sort(unique(seda$sy)), collapse = " "), log = log_file)
s_in <- seda[sy %in% SY_RANGE]
matched <- merge(s_in[, .(leaid, sy, tot_asmts_mth)], hz[, .(leaid, sy, ok = TRUE)], by = c("leaid", "sy"), all.x = TRUE)
say(sprintf("SEDA district-years %d-%d: %d; matched to a full hazard school year: %d (%.1f%%); share of math tests in unmatched rows: %.1f%%",
            min(SY_RANGE), max(SY_RANGE), nrow(s_in), sum(!is.na(matched$ok)), 100 * mean(!is.na(matched$ok)),
            100 * sum(matched[is.na(ok)]$tot_asmts_mth, na.rm = TRUE) / sum(matched$tot_asmts_mth, na.rm = TRUE)), log = log_file)
scores <- merge(panel, seda, by = c("leaid", "sy"))
fst::write_fst(scores, file.path(DERIVED_DIR, "panel_scores_district_sy.fst"), compress = 75)
say("score panel: ", nrow(scores), " district-years, ", uniqueN(scores$leaid), " districts", log = log_file)

# ---------------- chronic absenteeism ----------------
# (a) CRDC, school level. Urban codes year by the fall of the school year, so sy = year + 1.
# CRDC counts students absent 15 or more school days. Negative values are missing, suppressed or
# not applicable. All-student rows: 99 = total; a blank breakdown also means the total.
crdc_sch <- rbindlist(lapply(CRDC_YEARS, function(y) {
  ca <- fread(file.path(RAW_DIR, "crdc", sprintf("crdc_chronic-absenteeism_%d.csv", y)), colClasses = "character")
  en <- fread(file.path(RAW_DIR, "crdc", sprintf("crdc_enrollment_%d.csv", y)), colClasses = "character")
  for (cc in intersect(c("disability", "lep", "homeless"), names(ca))) ca <- ca[is.na(get(cc)) | get(cc) == "" | get(cc) == "99"]
  for (cc in intersect(c("disability", "lep"), names(en))) en <- en[is.na(get(cc)) | get(cc) == "" | get(cc) == "99"]
  # Key on the CRDC record id (a few CRDC-only records share an NCES school id with a regular
  # school). Where the CRDC id is blank (some 2017-18 rows), the NCES school id serves as the id.
  for (d in list(ca, en)) {
    d[is.na(crdc_id) | crdc_id == "", crdc_id := ncessch]
    d[, crdc_id := pad(crdc_id, 12)]
    d[, leaid := pad(leaid, 7)]
  }
  stopifnot(!anyDuplicated(ca$crdc_id), !anyDuplicated(en$crdc_id))
  s <- merge(ca[, .(crdc_id, leaid, students_chronically_absent = as.numeric(students_chronically_absent))],
             en[, .(crdc_id, enrollment_crdc = as.numeric(enrollment_crdc))], by = "crdc_id")
  s <- s[!is.na(students_chronically_absent) & students_chronically_absent >= 0 & !is.na(enrollment_crdc) & enrollment_crdc > 0]
  s[, sy := as.integer(y + 1)]
  say(sprintf("CRDC %d-%02d: schools with valid counts %d", y, (y + 1) %% 100, nrow(s)), log = log_file)
  s
}))
fst::write_fst(crdc_sch, file.path(DERIVED_DIR, "crdc_school_chronic_absence.fst"), compress = 75)
crdc <- crdc_sch[, .(n_abs = sum(students_chronically_absent), n_enr = sum(enrollment_crdc), n_sch = .N), by = .(leaid, sy)]
crdc[, `:=`(chronic_abs_pct = 100 * n_abs / n_enr, source = "CRDC (15+ days)")]

# (b) ED Data Express, EDFacts DG814PCT at LEA level (ED aggregates school reports to the LEA;
# a student chronically absent at two schools is counted twice). Absent 10%+ of school days.
ede_files <- list.files(file.path(RAW_DIR, "ed_data_express"), pattern = "DG814PCT_LEA.*\\.csv$", recursive = TRUE, full.names = TRUE)
stopifnot(length(ede_files) == 3)
ede <- rbindlist(lapply(ede_files, function(f) {
  d <- fread(f, colClasses = "character", encoding = "UTF-8")
  setnames(d, sub("^﻿", "", names(d)))
  d <- unique(d[SUBGROUP == "ALLLEA", .(leaid = pad(LEAID, 7), sy = as.integer(substr(SCHOOL_YEAR, 6, 9)),
                                        n_abs = as.numeric(NUMERATOR), n_enr = as.numeric(DENOMINATOR),
                                        chronic_abs_pct = as.numeric(NUMERIC_VALUE))])
  say("ED Data Express ", basename(f), ": LEA rows ", nrow(d), ", with a value ", sum(!is.na(d$chronic_abs_pct)), log = log_file)
  d
}))
ede[, `:=`(n_sch = NA_integer_, source = "EDFacts (10%+ of days)")]
absn <- rbind(crdc, ede, use.names = TRUE)
absn <- absn[!is.na(chronic_abs_pct) & n_enr > 0]
say("district-years with chronic absence above 100% (dropped): ", sum(absn$chronic_abs_pct > 100), log = log_file)
absn <- absn[chronic_abs_pct <= 100]
stopifnot(!anyDuplicated(absn[, .(leaid, sy)]))
abs_panel <- merge(panel, absn, by = c("leaid", "sy"))
fst::write_fst(abs_panel, file.path(DERIVED_DIR, "panel_absence_district_sy.fst"), compress = 75)
say("absenteeism panel: ", nrow(abs_panel), " district-years, ", uniqueN(abs_panel$leaid), " districts; by school year: ",
    paste(names(table(abs_panel$sy)), table(abs_panel$sy), sep = "=", collapse = " "), log = log_file)
