# ============================================================
# 13e_colorado_campus_locations.R   (NEW CODE, not in the Rmd)
#
# Locates the Colorado campuses in CDE's facility files so the campus-level supplement can
# measure hazards at each school's own location.
#
# CDE's files name each campus but give no coordinates. This script matches each campus to
# the NCES Common Core of Data school directory (through the Urban Institute Education Data
# Portal, Colorado schools, 2014-2022) within the same district (NCES LEA ID), by comparing
# normalized school names with Jaro-Winkler string distance. A match is accepted when its
# distance is at most 0.12, at most 0.20 when it also beats the next-best candidate by at
# least 0.05, or at most 0.16 when both names start with the same word (for example "Akron
# K-12" and "Akron Elementary School", usually one building in a small town). The aim is a
# location, and schools sharing a name stem in one district sit in the same town. Every other campus stays unmatched and out of the campus-level models.
#
# Inputs: R/13d campus indicators (which carry the district ID from R/13a).
# Outputs (local only, in the 13d hvac_systems folder):
#   campus_locations.csv            matched campuses with NCES ID, coordinates and score
#   tables/CHECK_CO_campus_location_matches.csv   audit table of every campus and its best
#                                    candidate, with scores
#   tables/Table_SI_CO_campus_location_match_rate.csv
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(stringdist)
  library(educationdata)
})
source(here::here("R", "00_config.R"))

hv_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL", "hvac_systems")
tab_dir <- file.path(hv_dir, "tables")
campus <- fread(file.path(hv_dir, "campus_hvac_indicators.csv"), colClasses = list(character = "join_id"))
campus <- unique(campus[!is.na(join_id), .(join_id, district_name, campus_name)])

# NCES school directory for Colorado, cached locally
cache <- file.path(RAW_DIR, "nces_schools_colorado_ccd_directory_2014_2022.csv")
if (!file.exists(cache)) {
  dirx <- rbindlist(lapply(2014:2022, function(y) {
    x <- as.data.table(get_education_data(level = "schools", source = "ccd", topic = "directory",
                                          filters = list(year = y, fips = 8)))
    x[, .(year, ncessch, leaid, school_name, latitude, longitude, school_level, charter)]
  }), fill = TRUE)
  fwrite(dirx, cache)
}
dirx <- fread(cache, colClasses = list(character = c("ncessch", "leaid")))
dirx[, leaid := formatC(as.integer(leaid), width = 7, flag = "0")]
# One record per school: its latest year with coordinates
dirx <- dirx[is.finite(latitude) & is.finite(longitude)][order(-year)][, .SD[1], by = ncessch]

norm_name <- function(x) {
  x <- tolower(x)
  x <- gsub("&", " and ", x)
  x <- gsub("[^a-z0-9 ]", " ", x)
  repl <- c("elementary school" = "es", "elementary" = "es", "middle school" = "ms", "middle" = "ms",
            "junior high school" = "jhs", "junior high" = "jhs", "high school" = "hs", "high" = "hs",
            "senior" = "", "school" = "", "academy" = "acad", "saint" = "st", "mountain" = "mtn",
            "charter" = "", "public" = "", "campus" = "", "k 8" = "k8", "pk 8" = "k8", "preschool" = "prek")
  for (k in names(repl)) x <- gsub(paste0("\\b", k, "\\b"), repl[[k]], x)
  trimws(gsub("\\s+", " ", x))
}
campus[, nm := norm_name(campus_name)]
dirx[, nm := norm_name(school_name)]

best <- rbindlist(lapply(seq_len(nrow(campus)), function(i) {
  cand <- dirx[leaid == campus$join_id[i]]
  if (!nrow(cand)) return(data.table(dist = NA_real_, gap = NA_real_, ncessch = NA_character_, school_name = NA_character_,
                                     latitude = NA_real_, longitude = NA_real_, candidates = 0L))
  d <- stringdist(campus$nm[i], cand$nm, method = "jw", p = 0.1)
  o <- order(d)
  data.table(dist = d[o[1]], gap = if (length(o) > 1) d[o[2]] - d[o[1]] else 1,
             ncessch = cand$ncessch[o[1]], school_name = cand$school_name[o[1]],
             latitude = cand$latitude[o[1]], longitude = cand$longitude[o[1]], candidates = nrow(cand))
}))
audit <- cbind(campus[, .(join_id, district_name, campus_name)], best)
audit[, nces_nm := norm_name(school_name)]
audit[, same_stem := sub(" .*", "", norm_name(campus_name)) == sub(" .*", "", nces_nm)]
audit[, accepted := !is.na(dist) & (dist <= 0.12 | (dist <= 0.20 & gap >= 0.05) | (dist <= 0.16 & same_stem))]
# Two CDE campuses can match one NCES school (for example, a shared building). Keep both,
# since they share a location.
fwrite(audit[order(-accepted, dist)], file.path(tab_dir, "CHECK_CO_campus_location_matches.csv"))
fwrite(audit[accepted == TRUE, .(join_id, district_name, campus_name, ncessch, nces_school_name = school_name,
                                 latitude, longitude, match_distance = dist)],
       file.path(hv_dir, "campus_locations.csv"))

rate <- data.table(
  campuses_with_district = nrow(audit),
  districts_with_nces_candidates = audit[candidates > 0, uniqueN(join_id)],
  matched = audit[, sum(accepted)],
  match_rate_pct = 100 * audit[, mean(accepted)],
  exact_or_near_exact = audit[, sum(accepted & dist <= 0.05)]
)
fwrite(rate, file.path(tab_dir, "Table_SI_CO_campus_location_match_rate.csv"))
print(rate)
