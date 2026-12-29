# Build app/data/outcomes.rds: hazard associations with test scores and chronic absenteeism
#
# Reads model results from a companion pipeline that sits beside this repository:
#   ../hazards_national_schools/output/lea10/models/    national district-year models (steps 11 to 14 and 16 there)
#   ../hazards_national_schools/output/lea10/colorado/  Colorado school-level models (steps 15 and 16 there)
#   ../hazards_compound_scores/output/                  timing and stricter checks of days with both heat and smoke (steps 1 and 4 there)
# Those steps rerun ../hazards_outcomes and ../hazards_outcomes_colorado with one definition of chronic absence, students who
# missed at least 10% of school days: 2016-17, 2017-18, 2018-19, 2021-22 and 2022-23 for districts, and 2017-18, 2021-22 and
# 2022-23 for Colorado schools. The CRDC counts for 2013-14 and 2015-16 use 15 or more days, so they are left out. Test score
# estimates are the same as in the original pipelines. Set HO_OUT or CO_OUT to read results from somewhere else.
#
# The checks at the end stop the build when the results no longer support the wording in app/outcomes_page.R.
#
# Only model estimates go into the app. No district or school outcome values are copied,
# and NACR PM2.5 results stay out because NACR is released for research use only.
#
# Run from the repository root:  Rscript R/20_build_outcomes_app_data.R

suppressPackageStartupMessages(library(data.table))

HO_OUT  <- Sys.getenv("HO_OUT", file.path("..", "hazards_national_schools", "output", "lea10", "models"))
CO_OUT  <- Sys.getenv("CO_OUT", file.path("..", "hazards_national_schools", "output", "lea10", "colorado"))
HS_OUT  <- Sys.getenv("HS_OUT", file.path("..", "hazards_compound_scores", "output"))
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
  sensitivity = rd(HO_OUT, "absence_sensitivity.csv"),
  coverage   = rd(file.path(HO_OUT, ".."), "coverage_by_year.csv")
)
nat$single[spec == "EDFacts years only (2021-22, 2022-23)", spec := "2021-22 and 2022-23 only"]
nat$coverage <- nat$coverage[version == "main", .(school_year = sprintf("%d-%02d", sy - 1L, sy %% 100L), districts, states, students, mean_pct)]
# state-clustered p-values beside the leave-one-state-out results
ps <- rbind(nat$single[spec == "main" & model == "one hazard per model", .(outcome, model = exposure, exposure, p_state)],
            nat$counts[spec == "main" & model == "counts in one model", .(outcome, model = "counts", exposure, p_state)],
            nat$combos[spec == "main" & model == "adjusted for components", .(outcome, model = paste0(exposure, "_adjusted"), exposure, p_state)])
nat$loso <- merge(nat$loso, ps, by = c("outcome", "model", "exposure"), all.x = TRUE, sort = FALSE)
stopifnot(!anyNA(nat$loso$p_state))
pm_files <- list.files(HO_OUT, "^assoc_pm25_.*\\.csv$")
nat$pm25 <- rbindlist(lapply(pm_files, function(f) rd(HO_OUT, f)), fill = TRUE)
if (nrow(nat$pm25)) nat$pm25 <- nat$pm25[product %in% PUBLIC_PM25]
nat$pm25_placebo <- rbindlist(lapply(PUBLIC_PM25, function(p) rd(HO_OUT, sprintf("placebo_pm25_%s.csv", p))))
nat$pm25_sepmay <- rd(HO_OUT, "pm25_september_may_check.csv")[product %in% PUBLIC_PM25]
nat$pm25_loso <- rbindlist(lapply(PUBLIC_PM25, function(p) rd(HO_OUT, sprintf("leave_one_state_out_pm25_%s.csv", p))))
# Days with both heat and smoke against scores: when they happen, September to March days, district trends and later years' days.
# Every row is the association beyond heat days and smoke days, in state-years with spring tests. Errors are clustered by state.
hs_keep <- c("outcome", "check", "term", "estimate", "ci_low", "ci_high", "p_state", "n")
hs_win <- rd(HS_OUT, "step1_windows.csv")[sample == "spring-testing" & term == "excess" & window %in% c("A Jul-Jun", "D Sep-Mar")]
hs_win[, `:=`(check = window, term = "this year")]
hs_mod <- rbindlist(lapply(c("reading", "math"), function(o) rd(HS_OUT, sprintf("step4_models_%s_A.csv", o))))[sample == "spring-testing"]
hs_mod <- rbind(hs_mod[common_sample == "L1" & exposures == "this year" & model %in% c("M1 current model", "M2 + district trends")][, check := paste(model, "2011-2019 and 2022", sep = ", ")],
                hs_mod[common_sample == "L2" & model == "M1 current model" & exposures %in% c("one-year lead alone", "two-year lead alone")][, check := "later years' days, 2011-2019"])
nat$heat_smoke_checks <- rbind(hs_win[, ..hs_keep], hs_mod[, ..hs_keep])[, `:=`(outcome_short = c(reading = "Reading", math = "Math")[outcome], outcome = NULL)]
nat$heat_smoke_months <- rd(HS_OUT, "step1_overlap_by_month.csv")[, .(month = m, days = HS, share = share_HS)]
nat$heat_smoke_support <- rd(HS_OUT, "step1_support.csv")[sample == "spring-testing" & window == "D Sep-Mar", .(outcome_short = c(reading = "Reading", math = "Math")[outcome], window, district_years, share_exposed)]
for (n in names(nat)) if (nrow(nat[[n]]) && "outcome" %in% names(nat[[n]])) nat[[n]][, outcome_short := outcome_short[outcome]]
stopifnot(!any(grepl("nacr", unlist(lapply(nat, function(d) if ("product" %in% names(d)) d$product)), ignore.case = TRUE)))

message("Colorado results from ", normalizePath(CO_OUT, mustWork = FALSE))
co <- list(
  models  = rd(CO_OUT, "Table_CO_school_hazard_models_long.csv"),
  sample  = rd(CO_OUT, "Table_CO_sample_summary.csv"),
  windows = rd(file.path("..", "hazards_outcomes_colorado", "output"), "Table_CO_campus_hazard_days_by_window.csv", required = FALSE),
  building_years = rd(CO_OUT, "modifier_year_check.csv"),
  pm25    = rd(CO_OUT, "Table_CO_pm25_absenteeism.csv", required = FALSE)
)
if (nrow(co$pm25)) co$pm25 <- co$pm25[product %in% PUBLIC_PM25]
co$models <- co$models[!grepl("^pm25", family)][, product := NULL]      # PM2.5 has its own table
co$sample <- co$sample[!grepl("^PM2.5", spec)]
# the sample table keeps counts and means only
co$sample <- co$sample[, intersect(names(co$sample), c("outcome", "spec", "rows", "schools", "districts", "years", "mean_y", "sd_y",
                                                       "mean_heat", "mean_heat90", "mean_smoke", "mean_ozone", "mean_burn",
                                                       "mean_any_hazard", "mean_atleast_2")), with = FALSE]

# ------------------------------------------------------------
# The page's wording rests on these statements about the results
# ------------------------------------------------------------
ab <- "Chronic absence"
one <- function(r) { stopifnot(nrow(r) == 1); r }
checks <- function(o, m, x, est) {     # correction, placebo, leave one state out (always the same sign and p < 0.05), state clustering
  l <- one(nat$loso[outcome_short == o & model == m & exposure == x])
  pl <- one(nat$placebo[outcome_short == o & model == m & exposure == x & timing == "next year (placebo)"])
  c(correction = est$q_bh < 0.05, placebo = pl$p >= 0.05, states = l$same_sign == l$n_states & l$p_below_05 == l$n_states, clustering = l$p_state < 0.05)
}
sg <- function(o, x) one(nat$single[outcome_short == o & exposure == x & spec == "main" & model == "one hazard per model"])
cb <- function(o, x) one(nat$combos[outcome_short == o & exposure == x & spec == "main" & model == "adjusted for components"])
ct <- function(o, x) one(nat$counts[outcome_short == o & exposure == x & spec == "main" & model == "counts in one model"])
hs1 <- function(ch, tm = "this year") one(nat$heat_smoke_checks[outcome_short == "Reading" & check == ch & term == tm])
pm1 <- nat$pm25[spec == "main" & model == "one PM2.5 measure per model" & outcome_short == ab]
stopifnot(
  "chronic absence uses a year without the 10% definition" = !any(grepl("2014|2016", unlist(lapply(nat, function(d) if (all(c("outcome_short", "years") %in% names(d))) d[outcome_short == ab, years])))),
  "heat and smoke with reading no longer passes every check" = all(checks("Reading", "heat_smoke_adjusted", "heat_smoke", cb("Reading", "heat_smoke"))) && cb("Reading", "heat_smoke")$estimate < 0,
  "heat and smoke with reading, September to March" = hs1("D Sep-Mar")$p_state >= 0.05,
  "heat and smoke with reading, district trends" = hs1("M2 + district trends, 2011-2019 and 2022")[, p_state >= 0.05 & estimate < 0],
  # the page says days two years later go with lower scores and days one year later show no clear association
  "heat and smoke with reading, later years" = hs1("later years' days, 2011-2019", "two-year lead")[, p_state < 0.05 & estimate < 0] && hs1("later years' days, 2011-2019", "one-year lead")$p_state >= 0.05,
  "two-hazard days with reading" = ct("Reading", "exactly_2")$p_state >= 0.05,
  "ozone with math" = all(checks("Math", "ozone", "ozone", sg("Math", "ozone"))) && one(nat$poverty[outcome_short == "Math" & model == "ozone"])[, low_estimate < 0 & high_estimate > 0],
  # the page says fewer absences go with storm days, but the model fails the placebo test, and nothing clear is left before the
  # pandemic
  "storms with absence" = sg(ab, "storm")[, q_bh < 0.05 & estimate < 0] && !checks(ab, "storm", "storm", sg(ab, "storm"))[["placebo"]] &&
    one(nat$placebo[outcome_short == ab & model == "storm" & exposure == "storm" & timing == "next year (placebo)"])$estimate < 0 &&
    nat$sensitivity[sample == "before the pandemic only" & model == "storm", .N == 1 && p >= 0.05] &&
    # September to May days alone: smaller, and not clear once errors are grouped by state
    nat$sensitivity[sample == "September-May days" & model == "storm", .N == 1 && estimate < 0 && abs(estimate) < abs(sg(ab, "storm")$estimate) && p_state >= 0.05],
  "ozone with absence" = !checks(ab, "ozone", "ozone", sg(ab, "ozone"))[["placebo"]] && one(nat$sensitivity[sample == "2021-22 and 2022-23 only" & model == "ozone"])[, p < 0.05 & estimate > 0],
  "smoke and ozone with absence" = !checks(ab, "smoke_ozone_adjusted", "smoke_ozone", cb(ab, "smoke_ozone"))[["states"]] && one(nat$sensitivity[sample == "before the pandemic only" & model == "smoke_ozone"])$p >= 0.05,
  "another hazard with absence" = all(nat$single[outcome_short == ab & spec == "main" & model == "one hazard per model" & exposure != "storm", q_bh] >= 0.05),
  "PM2.5 with absence" = all(pm1[product == "ushighpm25", p] >= 0.05) && all(pm1[product == "globalhighpm25", p_state] >= 0.05),
  "September to May PM2.5 with absence" = all(nat$pm25_sepmay[product == "ushighpm25" & states == "without California", p] >= 0.05),
  "Colorado single hazards" = all(co$models[spec == "main" & family %in% c("single", "joint", "count", "combination"), q_bh] >= 0.05),
  "Colorado PM2.5" = all(co$pm25[spec == "main" & family %in% c("pm25_single", "pm25_smoke_adj"), q_bh] >= 0.05),
  "Colorado building differences" = all(co$building_years$q_group_years >= 0.05)
)

out <- list(national = nat, colorado = co, built = Sys.time())
saveRDS(out, file.path(APP_DIR, "outcomes.rds"))
message(sprintf("Wrote %s (%.0f KB): national PM2.5 products %s; Colorado PM2.5 products %s",
                file.path(APP_DIR, "outcomes.rds"), file.size(file.path(APP_DIR, "outcomes.rds")) / 1024,
                paste(unique(nat$pm25$product), collapse = ", "), paste(unique(co$pm25$product), collapse = ", ")))
