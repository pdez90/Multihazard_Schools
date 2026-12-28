# Run everything from the SchoolDistricts folder: cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_compound_scores/R/run_all.R
D <- path.expand(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores")); dir.create(file.path(D, "logs"), showWarnings = FALSE)
run <- function(s, env = character()) { cat(s, env, "\n"); st <- system2("Rscript", shQuote(file.path(D, "R", s)), env = env); if (st != 0) stop(s, " failed") }
for (s in c("02_daily_build.R", "03_windows.R", "04_model_data.R", "05_step1_timing.R", "06_step2_classes.R", "07_step3_intensity.R")) run(s)
for (o in c("reading", "math")) for (w in c("D", "A")) run("08_step4_confounding.R", c(paste0("OUTCOME=", o), paste0("WINDOW=", w)))
for (s in c("10_figures.R", "11_final_summer_test.R", "12_final_summer_calendar.R")) run(s)
