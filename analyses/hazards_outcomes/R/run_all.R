# ============================================================
# run_all.R -- runs the whole hazards-outcomes analysis in order.
#
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_outcomes/R/run_all.R
#
# Run it from the SchoolDistricts folder so that R uses that project's renv library.
# A step whose output already exists is skipped; set FORCE=1 to run everything again, or
# ONLY_STEPS="04,05" to run chosen steps. Each step's console output is also saved in logs/.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
need <- c("data.table", "fst", "fixest", "educationdata")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Missing R packages: ", paste(miss, collapse = ", "),
                       ". Run this from ~/Downloads/SchoolDistricts (renv), or install them.", call. = FALSE)
cat("R ", as.character(getRversion()), "; fixest ", as.character(packageVersion("fixest")),
    "; data.table ", as.character(packageVersion("data.table")), "\n", sep = "")

steps <- list(
  list(id = "01", file = "01_schoolyear_hazards.R",   done = file.path(DERIVED_DIR, "district_schoolyear_hazards.fst")),
  list(id = "02", file = "02_download_outcomes.R",    done = file.path(RAW_DIR, "crdc", sprintf("crdc_enrollment_%d.csv", max(CRDC_YEARS)))),
  list(id = "03", file = "03_build_panels.R",         done = file.path(DERIVED_DIR, "panel_absence_district_sy.fst")),
  list(id = "04", file = "04_single_hazards.R",       done = file.path(OUT_DIR, "assoc_single_hazards.csv")),
  list(id = "05", file = "05_combinations_counts.R",  done = file.path(OUT_DIR, "assoc_hazard_counts.csv")),
  list(id = "06", file = "06_mixture_qgcomp.R",       done = file.path(OUT_DIR, "mixture_qgcomp_weights.csv")),
  list(id = "07", file = "07_school_absence_check.R", done = file.path(OUT_DIR, "school_level_absence_check.csv")),
  list(id = "08", file = "08_placebo_robustness.R",   done = file.path(OUT_DIR, "poverty_split.csv")),
  list(id = "09", file = "09_pm25.R",                 done = file.path(OUT_DIR, "assoc_pm25.csv")),
  list(id = "10", file = "10_ozone_confounding.R",    done = file.path(OUT_DIR, "ozone_by_season.csv")))
only  <- trimws(strsplit(Sys.getenv("ONLY_STEPS", ""), ",")[[1]])
force <- Sys.getenv("FORCE") == "1"
rscript <- file.path(R.home("bin"), "Rscript")
for (s in steps) {
  if (length(only) && !s$id %in% only) next
  if (!force && !length(only) && file.exists(s$done)) { cat("step", s$id, "already done, skipping\n"); next }
  cat("\n=========== step", s$id, s$file, "===========\n")
  t0 <- Sys.time()
  out <- file.path(LOG_DIR, paste0(sub("\\.R$", "", s$file), "_console.txt"))
  status <- system2(rscript, shQuote(file.path(HO_DIR, "R", s$file)), stdout = out, stderr = out)
  cat(tail(readLines(out, warn = FALSE), 25), sep = "\n")
  if (status != 0) stop("step ", s$id, " failed; see ", out, call. = FALSE)
  cat(sprintf("step %s finished in %.1f minutes\n", s$id, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
cat("\nAll steps finished. Results are in ", OUT_DIR, "\n", sep = "")
