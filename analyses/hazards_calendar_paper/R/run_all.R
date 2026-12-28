# cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_calendar_paper/R/run_all.R
D <- path.expand(Sys.getenv("HCP_DIR", "~/Downloads/hazards_calendar_paper"))
for (s in c("01_figure1_data.R", "02_figure1_national.R", "03_figure2_scores.R")) { cat("==", s, "\n"); if (system2("Rscript", shQuote(file.path(D, "R", s))) != 0) stop(s, " failed") }
writeLines(c(R.version.string, vapply(c("data.table", "fst", "ggplot2", "patchwork", "ragg"), function(p) paste(p, packageVersion(p)), "")), file.path(D, "data", "software_versions.txt"))
