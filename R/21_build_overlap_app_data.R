# Build app/data/overlap.rds: overlapping hazards, the school calendar, and the disparity and finance checks
#
# Reads the national result tables written by the revision scripts:
#   output/revision/school_year_windows/  (R/15g) hazard days, trends, disparities and co-occurrence
#                                          counted over the calendar year, August-June and September-May
#   output/revision/seasonal_coexposure/  (R/15f) co-occurrence against random days in the same month
#   output/revision/disparity_widening/   (R/15h) widening and within-county disparity models
#   output/revision/finance_robustness/   finance models under stricter comparisons
#   output/revision/planning_numbers/     (R/15u) national shares of students above smoke thresholds
# and, when present, output/revision/school_year_windows/district_year_sep_may.csv for the
# September-May option on the district map. Everything else is a national estimate.
#
# Run from the repository root:  Rscript R/21_build_overlap_app_data.R

suppressPackageStartupMessages(library(data.table))
source(file.path("R", "site_intervals.R"))   # state_clusters for the tables whose intervals the app draws

REV <- Sys.getenv("REVISION_DIR", file.path("output", "revision"))
APP_DIR <- file.path("app", "data")
rd <- function(...) {
  p <- file.path(REV, ...)
  if (!file.exists(p)) stop("Missing ", p, ". Run the revision scripts first.")
  fread(p)
}

out <- list(
  window_means     = rd("school_year_windows", "window_means.csv"),
  window_by_year   = rd("school_year_windows", "window_means_by_year.csv"),
  window_trends    = rd("school_year_windows", "window_trends.csv"),
  window_race      = rd("school_year_windows", "window_race.csv"),
  window_ratio     = rd("school_year_windows", "window_coexposure_ratio.csv"),
  seasonal         = rd("seasonal_coexposure", "seasonal_obs_vs_expected.csv"),
  seasonal_pairs   = rd("seasonal_coexposure", "seasonal_obs_vs_expected_pairs.csv"),
  seasonal_region  = rd("seasonal_coexposure", "seasonal_obs_vs_expected_region.csv"),
  widening         = rd("disparity_widening", "widening_models.csv"),
  geography        = rd("disparity_widening", "geographic_attenuation.csv"),
  finance_checks   = rd("finance_robustness", "finance_robustness.csv")
)
out$seasonal[, scope := as.character(scope)]

# Between-district and within-district finance models, and the alternative uncertainty checks
opt <- list(finance_between_within = file.path(REV, "finance_between_within", "finance_between_within.csv"),
            inference_checks = file.path(REV, "inference_checks", "inference_checks.csv"),
            trend_inference = file.path(REV, "inference_checks", "trend_inference.csv"),
            # national shares of districts and students above smoke thresholds (R/15u), no district values
            planning_thresholds = file.path(REV, "planning_numbers", "pn_thresholds.csv"))
for (n in names(opt)) if (file.exists(opt[[n]])) out[[n]] <- fread(opt[[n]]) else message("Missing ", opt[[n]])

# Columns that identify models on the same sample, for rows whose p value cannot give the number of clusters
same_sample <- list(window_trends = list("window"), window_race = list("window"), widening = list(c("spec", "n_obs"), "spec"),
                    finance_checks = list(c("spec", "outcome", "n_obs"), c("spec", "outcome")),
                    finance_between_within = list(c("model", "outcome", "n_obs"), c("model", "outcome")))
for (n in intersect(names(same_sample), names(out))) out[[n]] <- add_state_clusters(out[[n]], n, "estimate", "se", "p", same_sample[[n]])

# District-year September-May counts for the map, when the revision script has written them
dfile <- file.path(REV, "school_year_windows", "district_year_sep_may.csv")
if (file.exists(dfile)) {
  d <- fread(dfile, colClasses = list(character = "join_id"))
  out$district_sep_may <- d
  message("District September-May counts: ", nrow(d), " district-years")
} else message("No district September-May file, so the map option stays off: ", dfile)

for (n in names(out)) message(sprintf("  %-16s %d rows", n, nrow(out[[n]])))
saveRDS(out, file.path(APP_DIR, "overlap.rds"))
message("Wrote ", file.path(APP_DIR, "overlap.rds"))
