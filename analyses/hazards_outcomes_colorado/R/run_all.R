# ============================================================
# run_all.R -- runs the Colorado school-level hazards analysis from start to finish.
#
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_outcomes_colorado/R/run_all.R
#
# Running from the SchoolDistricts folder uses that repository's renv library (data.table,
# fixest, fst, readxl, jsonlite, ggplot2). Downloads are skipped when the files already exist.
# Steps listed together do not depend on each other and run at the same time.
# Each step writes a log to logs/.
# ============================================================
co_dir <- Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado")
steps <- list("01_download_outcomes.R",
              c("02_campus_schoolyear_hazards.R", "02b_campus_schoolyear_pm25.R", "03_build_panels.R"),
              "04_models.R",
              "05_figures.R")
run_step <- function(s) {
  t0 <- Sys.time()
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), shQuote(file.path(path.expand(co_dir), "R", s)), stdout = TRUE, stderr = TRUE))
  st <- attr(out, "status")
  cat("\n==== ", s, " ====\n", paste(out, collapse = "\n"), sprintf("\n%s finished in %.1f min\n", s, as.numeric(difftime(Sys.time(), t0, units = "mins"))), sep = "")
  if (is.null(st)) 0L else st
}
for (g in steps) {
  res <- unlist(parallel::mclapply(g, run_step, mc.cores = length(g), mc.preschedule = FALSE))
  if (length(res) != length(g) || !all(res == 0)) stop(paste(g[res != 0], collapse = ", "), " failed. See the output above and the logs in ", file.path(co_dir, "logs"))
}
cat("\nDone. Results are in", file.path(co_dir, "output"), "\n")
