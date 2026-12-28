# ============================================================
# run_all.R -- runs every step in order; a step whose output exists is skipped.
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_national_schools/R/run_all.R
# FORCE=1 runs everything again; ONLY_STEPS="07,08" runs chosen steps; HN_WORKERS sets the number of processes (default 5).
# Console output of each step goes to logs/, with sessionInfo in logs/sessionInfo.txt.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
D <- function(...) file.path(DERIVED_DIR, ...); O <- function(...) file.path(OUT_DIR, ...)
steps <- list(c("01", "01_download_ccd.R", "", file.path(RAW_DIR, "ccd", "race_2021.csv")), c("02", "02_outcome_panel.R", "", D("outcome_kept.fst")), c("03", "03_points.R", "", D("school_points.fst")),
  c("04", "04_extract_points.R", "smoke", D("daily", "smoke_2023.rds")), c("04", "04_extract_points.R", "burn", D("daily", "burn_2023.rds")), c("04", "04_extract_points.R", "ozone", D("daily", "ozone_2023.rds")), c("04", "04_extract_points.R", "pm", D("daily", "pm_2022.rds")),
  c("05", "05_exposure_panel.R", "", D("exposure_points_sy.fst")), c("06", "06_analysis_panel.R", "", D("analysis_panel.fst")), c("07", "07_models.R", "", O("leave_one_state_out.csv")), c("07", "07b_pair_totals.R", "", O("pair_totals_checks.csv")), c("08", "08_strata.R", "", O("strata_differences.csv")),
  c("10", "10_provenance.R", "", O("sources.csv")))
only <- trimws(strsplit(Sys.getenv("ONLY_STEPS", ""), ",")[[1]]); force <- Sys.getenv("FORCE") == "1"
for (s in steps) {
  if (length(only) && !s[1] %in% only) next
  if (!force && !length(only) && file.exists(s[4])) { cat("step", s[1], s[3], "already done, skipping\n"); next }
  out <- file.path(LOG_DIR, paste0(sub("\\.R$", "", s[2]), if (nzchar(s[3])) paste0("_", s[3]), "_console.txt")); t0 <- Sys.time(); cat("step", s[1], s[2], s[3], "...")
  st <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HN_DIR, "R", s[2])), s[3]), stdout = out, stderr = out); if (st != 0) stop("step ", s[1], " failed; see ", out)
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins")); cat(sprintf(" %.1f minutes\n", mins)); cat(format(Sys.time()), s[2], s[3], sprintf("%.1f min\n", mins), file = file.path(LOG_DIR, "run_times.txt"), append = TRUE)
}
