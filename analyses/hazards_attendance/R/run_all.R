# ============================================================
# run_all.R -- runs the whole analysis, from downloads to figures, in order. Everything is R.
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_attendance/R/run_all.R
# Run it from the SchoolDistricts folder so that its renv library is used. A step whose output is
# newer than the outputs it needs (column needs), whose code and settings have not changed (output/step_code_used.csv), and whose files from other projects are the same as last time (checksums, R/shared_inputs.R; about a minute at the start), is skipped; column with = settings for that step; DRY_RUN=1 only lists what would run. FORCE=1 runs all steps again (downloads, the power statement and the held-out run are
# still kept); ONLY_STEPS="05,06" runs chosen steps. Console output goes to logs/<step>_console.txt.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
S <- fread(text = "id,file,done,needs,with,lane
01a,01a_download_nyc.R,output/nyc_download_check.csv,
01b,01b_download_ri.R,data/raw/ri/calendar/2010-01.csv,
01c,01c_download_weather.R,data/raw/prism_box/weather_complete.csv,
02a,02a_download_ccd.R,data/raw/ccd_directory_nyc_ri_2009_2023.csv,
30,30_round2_download.R,output/round2_downloads.csv,
02b,02b_outcomes_qc.R,output/ri_calendar_summary.csv,01a 01b
02f,02f_school_positions.R,output/school_positions_check.csv,02b 30
02c,02c_match_schools.R,data/derived/school_year_match.fst,02a 02b
03a,03a_point_hazards.R,data/derived/points/points_complete.csv,01c 02c
03g,03g_storm_days.R,data/derived/points/geo.rds,03a
04,04_panels.R,output/district_points_vs_national.csv,02f 03a 03g
04c,04c_panel_fingerprints.R,output/panel_fingerprints.csv,04
05,05_descriptives.R,output/ri_missing_on_hazards.csv,04
06,06b_run_models.R,output/parts/models_complete.csv,04
07,07_tables_figures.R,output/figure2_ri_reporting.png,05 06
07b,07b_added_checks.R,output/added_heat90_permutation.csv,04
02d,02d_download_ccd_strata.R,data/raw/ccd_strata/complete.csv,
02e,02e_download_cooling.R,data/raw/cooling/nyc_ac_2021_02_summary1.pdf,
09,09_followup_day_counts.R,output/followup_A_smoke_product_dates.csv,04
10,10_followup_definitions.R,output/followup_B_definitions.csv,04n 04r
12a,12a_followup_build_strata.R,output/followup_D_strata_description.csv,02d 04n 04r
11,11_followup_dlnm.R,output/followup_C_support.csv,04n 04r
12b,12b_followup_strata_models.R,output/followup_D_dlnm_strata.csv,11 12a 04
13,13_followup_figures.R,output/figure5_strata.png,11 12b
20,20_replication_download.R,output/replication_downloads.csv,
21,21_replication_sample.R,output/replication_sample_check.csv,02c 20 04n
21b,21b_replication_exam_dates.R,output/replication_exam_dates.csv,
54a,54_adjustment_comparison.R,output/parts_calendar/adjustment_draws_main_NYC.fst,21 21b,\"HA_PLACE=NYC HA_PART=main HA_DRAWS=2000,1000\",b
54b,54_adjustment_comparison.R,output/parts_calendar/adjustment_draws_se_NYC.fst,21 21b,\"HA_PLACE=NYC HA_PART=se HA_DRAWS=2000,500\",b
54c,54_adjustment_comparison.R,output/parts_calendar/adjustment_draws_main_RI.fst,04n 04r 12a 21b,\"HA_PLACE=RI HA_PART=main HA_DRAWS=2000,1000\",b
54d,54_adjustment_comparison.R,output/parts_calendar/adjustment_draws_se_RI.fst,04n 04r 12a 21b,\"HA_PLACE=RI HA_PART=se HA_DRAWS=2000,500\",b
54e,54_adjustment_comparison.R,output/parts_calendar/adjustment_draws_all_NYC.fst,21 21b,\"HA_PLACE=NYC HA_PART=all HA_DRAWS=1000,500\",b
22,22_replication_item1.R,output/replication_smoke_dates.csv,21
23,23_replication_bridge.R,output/replication_bridge_single_terms.csv,04n 04r 21
24,24_replication_end_of_year.R,output/replication_smoke_dates_split.csv,04n 04r 21
26,26_replication_calendar_null.R,output/replication_null_small_example.csv,04n 04r 21
27,27_replication_leave_out.R,output/replication_influential.csv,04n 04r 21
24b,24b_replication_ladder.R,output/replication_ladder_calendar_terms.csv,21 21b 27
25,25_replication_future_smoke.R,output/replication_future_smoke.csv,04n 04r 21
29,29_replication_uncertainty.R,output/replication_coverage.csv,21
28,28_replication_figures.R,output/replication_figure4.png,24 25 26 27
28b,28b_replication_figures.R,output/paper_figure2_v2.png,21 25
33,33_round2_heldout_build.R,output/round2_grid_agreement.csv,02f 30 03a 04n 04r
32,32_round2_poverty_temperature.R,output/round2_support.csv,04n 04r 12a
34,34_round2_heldout_power.R,output/round2_heldout_power.csv,33
35,35_round2_heldout_run.R,output/round2_heldout_smoke.csv,32 34
36,36_round2_calendar_tables.R,output/calendar_adjustment_steps.csv,04n 04r 21b
37,37_round2_table_figure.R,output/round2_figure2.png,32 35
40,40_calendar_placebo.R,output/calendar_placebo.csv,21 04n 04r 12a
41,41_calendar_last_days.R,output/calendar_last_days_tertile_episodes.csv,21
42,42_calendar_known_effects.R,output/calendar_known_effects_subset.csv,21 21b
42r,42_calendar_known_effects.R,output/calendar_known_effects_extra_RI.csv,21 04n 04r 21b,HA_EXTRA=1 HA_PLACE=RI
42n,42_calendar_known_effects.R,output/calendar_known_effects_extra_NYC.csv,21 21b,HA_EXTRA=1 HA_PLACE=NYC
42a,42_calendar_known_effects.R,output/calendar_known_effects_all_schools.csv,21 21b,HA_SCHOOLS=all
43,43_calendar_placebo_report.R,output/calendar_placebo_table.csv,40
44,44_paper_figures.R,output/paper_figure4_v2.png,42 42a 04n 04r 36
45,45_poverty_composition.R,output/supplement_composition.png,04n 04r 12a 32
46,46_calendar_ri_smoke.R,output/calendar_ri_smoke_without_june2011.csv,04n 04r 12a
47,47_calendar_summary_figures.R,output/calendar_generality_exact.png,43
49,49_released_students.R,output/calendar_known_effects_D3_O2.csv,40 42
48,48_known_effects_false_positives.R,output/calendar_known_effects_false_positives.csv,42 42a 43 49
50,50_ri_heat.R,output/ri_heat_time.csv,04n 04r 12a
50b,50b_ri_heat_reporting_june.R,output/ri_heat_future_dates.csv,50
51,51_ri_heat_swapped_years.R,output/ri_heat_swapped.csv,50
52,52_ri_heat_other_years.R,output/ri_heat_other_years.csv,50 33
53,53_ri_heat_figure.R,output/paper_figureS3_ri_heat.png,50 50b 51
56,56_ri_heat_and_smoke.R,output/ri_heat_smoke_models.csv,04n 04r 12a
57,57_lim_smoke_dates.R,output/lim_smoke_dates_versions.csv,02c 03a 21
58,58_lim_closest_versions.R,output/lim_closest_versions.csv,57
60,60_ri_9june_storm_record.R,output/ri_9june2011_schools_coded.csv,02c
61,61_ri_9june_excess.R,output/ri_9june2011_criteria.csv,02f 04n 04r 12a 60
63,63_ri_9june_groups_map.R,output/paper_figureS4_june9_map.png,03a 60 61
64,64_ri_9june_refits.R,output/ri_9june2011_swapped.csv,04n 04r 12a 60
55,55_adjustment_comparison_tables.R,output/adjustment_performance.csv,54a 54b 54c 54d 54e
75,75_ri_heat_date_sets.R,output/ri_heat_verdict_by_date_set.csv,50 53
76,76_simulation_table.R,output/simulation_table_paper.csv,46 49 55
08,08_provenance.R,output/provenance_files.csv,28 28b 29 37 13 41 42r 42n 44 45 46 47 48 50b 51 52 53 55 56 58 61 63 64 75 76", colClasses = "character", fill = TRUE)
only <- trimws(strsplit(Sys.getenv("ONLY_STEPS", ""), ",")[[1]]); force <- Sys.getenv("FORCE") == "1"; S[is.na(needs), needs := ""][is.na(with), with := ""][is.na(lane), lane := ""]
once <- grepl("^(0(1|2a|2d|2e)|20|30|34|35|52)", S$id)      # downloads, the power statement and the held-out run: made once and never repeated
mt <- function(f) if (file.exists(f)) as.numeric(file.mtime(f)) else NA; D <- file.path(HA_DIR, S$done); names(D) <- S$id
# 04n and 04r in column needs: the tables of step 04 without the storm columns, as fingerprints of step 04c (NYC, which has no storm school-day; RI). Their file times change only when the contents do.
D <- c(D, "04n" = file.path(DERIVED_DIR, "fingerprints", "nyc.csv"), "04r" = file.path(DERIVED_DIR, "fingerprints", "ri_without_storm.csv")); at_ <- function(u) match(sub("^04[nr]$", "04c", u), S$id)
# Files of other projects are compared by checksum with those each step last used (R/shared_inputs.R); a step whose own file changed is repeated.
source(file.path(HA_DIR, "R", "shared_inputs.R")); NOW <- shared_now(if (length(only)) only else S$id[!(once & file.exists(file.path(HA_DIR, S$done)))]); USED <- shared_used(); print(NOW); WOULD <- character(0)
changed <- function(s) { u <- USED[step == s & input %in% NOW$input]; if (!nrow(u)) return(character(0)); u[is.na(md5) | md5 != NOW$md5[match(input, NOW$input)], input] }
missing_input <- function(s) setdiff(USED[step == s, input], NOW$input)
# The code of a step is its script, every file of R/ that the script or its helpers source or start, and the settings read from environment variables. Its checksum (without comments and spacing) is kept
# in output/step_code_used.csv, so a change in 00_config.R or a functions file repeats the steps that use it. A step without a record is up to date only if its output is newer than all those files.
code_files <- function(f, seen = character(0)) { if (f %in% seen || !file.exists(f)) return(seen); seen <- c(seen, f); L <- sub("(^|\\s)#.*", "", readLines(f, warn = FALSE)); k <- setdiff(unlist(regmatches(L, gregexpr("[A-Za-z0-9_]+\\.R\\b", L))), "run_all.R"); for (g in file.path(HA_DIR, "R", k)) seen <- code_files(g, seen); seen }
code_sum <- function(i) { f <- code_files(file.path(HA_DIR, "R", S$file[i])); x <- unlist(lapply(f, function(p) vapply(parse(p, keep.source = FALSE), function(e) paste(deparse(e), collapse = "\n"), "")))
  v <- unique(gsub("Sys.getenv\\(\"|\"", "", unlist(regmatches(x, gregexpr("Sys.getenv\\(\"[A-Za-z0-9_]+\"", x))))); v <- sort(v[!grepl("DIR$|REPO$|LIB$|CORES|^FORCE$|^ONLY_STEPS$|^DRY_RUN$", v)]); md5s(c(x, S$with[i], paste(v, Sys.getenv(v)))) }
CODE_USED <- file.path(OUT_DIR, "step_code_used.csv"); code_read <- function() if (file.exists(CODE_USED)) fread(CODE_USED, colClasses = "character") else data.table(step = character(0), code = character(0))
code_ok <- function(i, t) { r <- code_read()[step == S$id[i], code]; if (length(r)) identical(r[1], code_sum(i)) else all(t > vapply(code_files(file.path(HA_DIR, "R", S$file[i])), mt, 1)) }
code_record <- function(i) fwrite(rbind(code_read()[step != S$id[i]], data.table(step = S$id[i], code = code_sum(i)))[order(step)], CODE_USED)
for (s in unique(USED$step)) if (length(k <- changed(s)) && file.exists(D[[s]])) cat("step", s, "was made with another version of, or has no record of:", k, "\n")
stopifnot(!anyNA(at_(unlist(strsplit(S$needs, " ")))), vapply(seq_len(nrow(S)), function(i) all(at_(strsplit(S$needs[i], " ")[[1]]) < i), TRUE))
# One step: skipped when it is up to date, otherwise run in its own R process. Steps of lane b (the long simulations of step 54) run one after another beside the others, with HA_CORES_B processes; a step that needs one of them waits.
# Every step with a check of its own ends with an error when they fail, and that stops the whole list.
step_ <- function(i) { s <- S$id[i]; f <- file.path(HA_DIR, "R", S$file[i]); done <- D[[s]]; t <- mt(done); up <- setdiff(strsplit(S$needs[i], " ")[[1]], S$id[once]); ch <- changed(s)
  if (!is.na(t) && (once[i] || (!force && !length(only) && !length(ch) && !any(up %in% WOULD) && code_ok(i, t) && all(vapply(up, function(u) isTRUE(t > mt(D[[u]])), TRUE))))) { cat("step", s, "already done, skipping\n"); return("ok") }
  if (Sys.getenv("DRY_RUN") == "1") { WOULD <<- c(WOULD, s); if (s == "04c") cat("(steps that need only 04n and 04r run too if step 04c finds a change)\n"); cat("step", s, "would run\n"); return("ok") }
  if (length(m <- missing_input(s))) return(paste("step", s, "needs files that are not on disk:", paste(m, collapse = ", ")))
  if (s == "03a") for (k in intersect(ch, c("smoke", "ozone", "ushigh", "ghap"))) { g <- file.path(DERIVED_DIR, "points", paste0(k, ".rds")); if (file.exists(g)) file.rename(g, paste0(g, ".before")) }      # 03a skips finished products
  out <- file.path(LOG_DIR, paste0(s, "_console.txt")); t0 <- Sys.time(); ev <- strsplit(S$with[i], " ")[[1]]; if (S$lane[i] == "b") ev <- c(ev, paste0("HA_CORES=", Sys.getenv("HA_CORES_B", "7")))
  st <- system2(file.path(R.home("bin"), "Rscript"), shQuote(f), env = ev, stdout = out, stderr = out)
  if (st != 0 && file.exists(done) && file.mtime(done) >= t0 - 2) file.rename(done, paste0(done, ".failed"))      # so that a test that failed after writing its table is not skipped the next time
  if (st != 0 || !file.exists(done) || file.mtime(done) < t0 - 2) { cat("step", s, "FAILED; see", out, "\n"); return(paste("step", s, "failed; see", out)) }
  shared_record(s, NOW); code_record(i); cat(sprintf("%s step %s finished in %.1f minutes\n", format(Sys.time(), "%H:%M:%S"), s, as.numeric(difftime(Sys.time(), t0, units = "mins")))); "ok" }
sel <- which(!length(only) | S$id %in% only); B <- sel[S$lane[sel] == "b"]; A <- setdiff(sel, B); job <- NULL; need_b <- function(i) any(strsplit(S$needs[i], " ")[[1]] %in% S$id[B])
start_b <- function() job <<- parallel::mcparallel({ r <- "ok"; for (i in B) { r <- step_(i); if (r != "ok") break }; r }); end_b <- function() if (!is.null(job)) { r <- parallel::mccollect(job)[[1]]; job <<- NULL; if (!identical(r, "ok")) stop(r, call. = FALSE) }
for (i in A) { if (length(B) && i > max(B) && is.null(job) && !isTRUE(get0("b_started"))) { start_b(); b_started <- TRUE }; if (need_b(i)) end_b(); r <- step_(i); if (r != "ok") stop(r, call. = FALSE) }
if (length(B) && !isTRUE(get0("b_started"))) start_b(); end_b(); cat("run_all finished", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
