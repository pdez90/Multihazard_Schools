# Build app/data/outcomes.rds: hazard associations with test scores and chronic absenteeism
#
# Reads the results of two companion pipelines that sit beside this repository:
#   ../hazards_outcomes/output/           national district-year models (SEDA scores, CRDC and EDFacts absenteeism)
#   ../hazards_outcomes_colorado/output/  Colorado school-level models (CMAS, CDE attendance, CRDC)
# Set HO_OUT or CO_OUT to read them from somewhere else.
#
# Only model estimates go into the app. No district or school outcome values are copied,
# and NACR PM2.5 results stay out because NACR is released for research use only.
#
# Run from the repository root:  Rscript R/20_build_outcomes_app_data.R

suppressPackageStartupMessages(library(data.table))

HO_OUT  <- Sys.getenv("HO_OUT", file.path("..", "hazards_outcomes", "output"))
CO_OUT  <- Sys.getenv("CO_OUT", file.path("..", "hazards_outcomes_colorado", "output"))
APP_DIR <- file.path("app", "data")
PUBLIC_PM25 <- c("ushighpm25", "globalhighpm25")   # NACR is research use only

rd <- function(dir, f, required = TRUE) {
  p <- file.path(dir, f)
  if (!file.exists(p)) {
    if (required) stop("Missing ", p, ". Run the outcomes pipeline first.")
    message("  not found, skipped: ", p)
    return(data.table())
  }
  fread(p)
}

outcome_short <- c("Math score (SD)" = "Math", "Reading/ELA score (SD)" = "Reading", "Chronic absenteeism (% of students)" = "Chronic absence")

message("National results from ", normalizePath(HO_OUT, mustWork = FALSE))
nat <- list(
  single     = rd(HO_OUT, "assoc_single_hazards.csv"),
  combos     = rd(HO_OUT, "assoc_combinations.csv"),
  day_types  = rd(HO_OUT, "assoc_day_types.csv"),
  counts     = rd(HO_OUT, "assoc_hazard_counts.csv"),
  mixture    = rd(HO_OUT, "mixture_qgcomp.csv"),
  weights    = rd(HO_OUT, "mixture_qgcomp_weights.csv"),
  placebo    = rd(HO_OUT, "placebo_lead.csv", required = FALSE),
  loso       = rd(HO_OUT, "leave_one_state_out_summary.csv", required = FALSE),
  poverty    = rd(HO_OUT, "poverty_split.csv", required = FALSE),
  school     = rd(HO_OUT, "school_level_absence_check.csv", required = FALSE)
)
pm_files <- list.files(HO_OUT, "^assoc_pm25_.*\\.csv$")
nat$pm25 <- rbindlist(lapply(pm_files, function(f) rd(HO_OUT, f)), fill = TRUE)
if (nrow(nat$pm25)) nat$pm25 <- nat$pm25[product %in% PUBLIC_PM25]
for (n in names(nat)) if (nrow(nat[[n]]) && "outcome" %in% names(nat[[n]])) nat[[n]][, outcome_short := outcome_short[outcome]]
stopifnot(!any(grepl("nacr", unlist(lapply(nat, function(d) if ("product" %in% names(d)) d$product)), ignore.case = TRUE)))

message("Colorado results from ", normalizePath(CO_OUT, mustWork = FALSE))
co <- list(
  models  = rd(CO_OUT, "Table_CO_school_hazard_models_long.csv"),
  sample  = rd(CO_OUT, "Table_CO_sample_summary.csv"),
  windows = rd(CO_OUT, "Table_CO_campus_hazard_days_by_window.csv", required = FALSE),
  pm25    = rd(CO_OUT, "Table_CO_pm25_absenteeism.csv", required = FALSE)
)
if (nrow(co$pm25)) co$pm25 <- co$pm25[product %in% PUBLIC_PM25]
# the sample table keeps counts and means only
co$sample <- co$sample[, intersect(names(co$sample), c("outcome", "spec", "rows", "schools", "districts", "years", "mean_y", "sd_y",
                                                       "mean_heat", "mean_heat90", "mean_smoke", "mean_ozone", "mean_burn",
                                                       "mean_any_hazard", "mean_atleast_2")), with = FALSE]

out <- list(national = nat, colorado = co, built = Sys.time())
saveRDS(out, file.path(APP_DIR, "outcomes.rds"))
message(sprintf("Wrote %s (%.0f KB): national PM2.5 products %s; Colorado PM2.5 products %s",
                file.path(APP_DIR, "outcomes.rds"), file.size(file.path(APP_DIR, "outcomes.rds")) / 1024,
                paste(unique(nat$pm25$product), collapse = ", "), paste(unique(co$pm25$product), collapse = ", ")))
