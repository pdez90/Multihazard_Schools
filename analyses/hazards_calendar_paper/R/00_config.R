# Paths. Run from ~/Downloads/SchoolDistricts so that its renv library is used (see README.md).
suppressPackageStartupMessages({ library(data.table); library(fst); library(ggplot2); library(patchwork) })
DIR  <- normalizePath(Sys.getenv("HCP_DIR", "~/Downloads/hazards_calendar_paper"))
HCS  <- normalizePath(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"))   # read only
MAIN <- normalizePath(Sys.getenv("MAIN_REPO", "~/Downloads/SchoolDistricts"))         # read only
PANEL <- file.path(MAIN, "data/derived/coexposure_outputs_liu/final_analytic_panel/district_year_final_analytic_panel_directory_dcd.fst")
DAT <- file.path(DIR, "data"); FIG <- file.path(DIR, "figures")
for (p in c(DAT, FIG)) dir.create(p, showWarnings = FALSE)
threads_fst(4); setDTthreads(4)
