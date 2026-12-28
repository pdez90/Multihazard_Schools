# ============================================================
# run_all.R -- cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_storm_closures/R/run_all.R
# A step whose output exists is skipped. FORCE=1 repeats all; ONLY_STEPS="05,06" runs chosen steps; SC_WORKERS sets processes (default 5).
# ============================================================
source(file.path(Sys.getenv("SC_DIR", "~/Downloads/hazards_storm_closures"), "R", "00_config.R"))
steps <- list(c("01_download.R", file.path(RAW_DIR, "cdc", "sources.csv")), c("02_closures.R", file.path(DERIVED_DIR, "closures.fst")), c("03_events.R", file.path(DERIVED_DIR, "district_events.fst")), c("04_describe.R", file.path(OUT_DIR, "closures_by_cause.csv")),
  c("05_closure_models.R", file.path(OUT_DIR, "closure_rates_by_group.csv")), c("06_scores.R", file.path(OUT_DIR, "scores_leave_one_out.csv")), c("07_provenance.R", file.path(OUT_DIR, "sources.csv")))
only <- trimws(strsplit(Sys.getenv("ONLY_STEPS", ""), ",")[[1]]); force <- Sys.getenv("FORCE") == "1"
for (s in steps) { if (length(only) && !substr(s[1], 1, 2) %in% only) next; if (!force && !length(only) && file.exists(s[2])) { cat(s[1], "already done, skipping\n"); next }
  o <- file.path(LOG_DIR, sub("\\.R$", "_console.txt", s[1])); t0 <- Sys.time(); if (system2(file.path(R.home("bin"), "Rscript"), shQuote(file.path(SC_DIR, "R", s[1])), stdout = o, stderr = o) != 0) stop(s[1], " failed; see ", o)
  m <- sprintf("%s %s %.0f s", format(Sys.time()), s[1], as.numeric(difftime(Sys.time(), t0, units = "secs"))); cat(m, "\n"); cat(m, "\n", file = file.path(LOG_DIR, "run_times.txt"), append = TRUE) }
