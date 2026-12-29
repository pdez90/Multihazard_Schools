# ============================================================
# 15_colorado_10pct.R -- the Colorado school models with chronic absence restricted to years that use the 10%-of-days definition.
#
# hazards_outcomes_colorado R/02b and R/04 are run as they stand, read only, with the output folder and the chronic absence panel
# swapped. CMAS and CDE absence rates use the original panels and must not change.
#   old chronic absence panel  CRDC 2013-14, 2015-16 (15+ days) and 2017-18 (10%+)
#   new chronic absence panel  2017-18 (CRDC file from EDFacts), 2021-22 and 2022-23 (EDFacts school files, step 02), all over CCD
#                              enrollment; 2020-21 is added in a sensitivity analysis. Schools are linked to campuses as in R/03.
# PM2.5 products: USHighPM2.5 and GlobalHighPM2.5 only. MODE=reproduce checks the published table first.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(fst); library(fixest) }); options(width = 230); setFixest_nthreads(4)
MODE <- Sys.getenv("MODE", "new"); CO <- path.expand(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado")); HN_DER <- DERIVED_DIR
O <- file.path(OUT_DIR, "lea10", if (MODE == "new") "colorado" else "colorado_reproduction"); D <- file.path(DERIVED_DIR, "lea10", "colorado"); LG <- file.path(LOG_DIR, "lea10")
for (d in c(O, D, LG)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
PRODUCTS <- c("ushighpm25", "globalhighpm25")
run <- function(file, patch = identity, out = O, der = file.path(CO, "data", "derived"), extra = list()) {
  E <- new.env(parent = globalenv()); cfg <- parse(file.path(CO, "R", "00_config.R")); cfg <- cfg[!vapply(cfg, function(e) is.call(e) && identical(e[[1]], as.name("for")), TRUE)]
  for (e in cfg) eval(e, E); E$OUT_DIR <- out; E$LOG_DIR <- LG; E$DERIVED_DIR <- der; E$PM25_PRODUCTS <- PRODUCTS; list2env(extra, E)
  for (e in parse(text = patch(readLines(file.path(CO, "R", file), encoding = "UTF-8")))) if (!grepl("^(source\\(|suppressPackage)", paste(deparse(e), collapse = " "))) eval(e, E); invisible(E) }
# ---- school-year PM2.5 at the campuses (the original run's file is no longer on disk) ----
pmf <- file.path(D, "campus_schoolyear_pm25.csv"); if (!cache_ok(pmf)) run("02b_campus_schoolyear_pm25.R", out = D, der = D)
# ---- new chronic absence panel ----
newf <- file.path(D, "panel_chronic_10pct.csv")
if (MODE == "new") {
  pad4 <- function(x) { v <- suppressWarnings(as.integer(x)); ifelse(is.na(v), trimws(as.character(x)), formatC(v, width = 4, flag = "0")) }
  ccd <- rbindlist(lapply(list.files(file.path(CO, "data", "raw", "urban"), "^ccd_directory_co_\\d{4}\\.csv$", full.names = TRUE), fread, colClasses = list(character = c("ncessch", "seasch", "leaid", "state_leaid"))), fill = TRUE)
  ccd <- ccd[!is.na(seasch) & nzchar(seasch)]
  ccd[, `:=`(cde_dist = pad4(fifelse(grepl("-", seasch), sub("-.*", "", seasch), sub("^CO-", "", state_leaid))), cde_sch = pad4(sub(".*-", "", seasch)))]
  ccd <- ccd[order(-year)][, .SD[1], by = ncessch]
  links <- fread(file.path(CO, "data", "derived", "school_campus_links.csv"), colClasses = list(character = c("cde_dist", "cde_sch", "hazard_point")))
  x <- read_fst(file.path(HN_DER, "outcome_kept.fst"), as.data.table = TRUE)[st == "08" & sy %in% c(2018, 2021, 2022, 2023), .(ncessch, sy, chronic = n_abs, enrollment, chronic_pct = pct)]
  x <- merge(x, ccd[, .(ncessch, cde_dist, cde_sch)], by = "ncessch"); x <- merge(x, links[, .(cde_dist, cde_sch, school_id, campus_key, hazard_point)], by = c("cde_dist", "cde_sch"))
  old <- fread(file.path(CO, "data", "derived", "panel_crdc.csv"), colClasses = list(character = "ncessch")); k <- merge(old[sy == 2018], x[sy == 2018], by = "ncessch")
  cat("2017-18: original panel", old[sy == 2018, .N], "schools, new panel", x[sy == 2018, .N], ", both", nrow(k), ", same campus", mean(pad(k$hazard_point.x, 12) == pad(k$hazard_point.y, 12)), ", correlation of the rate", round(cor(k$chronic_pct.x, k$chronic_pct.y), 4), "\n")
  print(x[, .(schools = .N, mean_pct = round(mean(chronic_pct), 1)), by = sy][order(sy)]); fwrite(x, newf) }
patch <- function(t) {
  h <- grep('campus_schoolyear_pm25.csv', t, fixed = TRUE); stopifnot(length(h) == 1); t[h] <- sprintf('pm_file <- "%s"', pmf)
  if (MODE != "new") return(t)
  h <- grep('"panel_crdc.csv"', t, fixed = TRUE); stopifnot(length(h) == 1); t[h] <- sprintf('crdc <- fread("%s", colClasses = list(character = c("cde_dist", "cde_sch", "hazard_point", "ncessch")))', newf)
  stopifnot(sum(lengths(regmatches(t, gregexpr("crdc[sy <= 2018]", t, fixed = TRUE)))) == 4); t <- gsub("crdc[sy <= 2018]", "crdc[sy %in% c(2018, 2022, 2023)]", t, fixed = TRUE)
  gsub("Chronic absenteeism (% of students, CRDC)", "Chronic absenteeism (% of students)", t, fixed = TRUE) }
E <- run("04_models.R", patch)
# the published hazard models and the published PM2.5 table are separate files
a <- rbind(fread(file.path(CO, "output", "Table_CO_school_hazard_models_long.csv"))[!grepl("^pm25", family)], fread(file.path(CO, "output", "Table_CO_pm25_absenteeism.csv"))[product %in% PRODUCTS][, outcome := fifelse(grepl("Chronic", outcome_label), "chronic", "absence")], fill = TRUE)
b <- fread(file.path(O, "Table_CO_school_hazard_models_long.csv"))
if (MODE == "new") { a <- a[outcome != "chronic"]; b <- b[outcome != "chronic"] }
K <- c("outcome", "spec", "family", "exposure", "term", "modifier", "product"); for (z in list(a, b)) for (v in K) set(z, j = v, value = fifelse(is.na(z[[v]]), "", as.character(z[[v]])))
m <- merge(a, b, by = K, suffixes = c(".a", ".b")); dif <- sapply(c("estimate", "se", "p", "q_bh", "n_obs"), function(v) max(abs(m[[paste0(v, ".a")]] - m[[paste0(v, ".b")]]), na.rm = TRUE))
cat("\npublished rows", nrow(a), "refitted rows", nrow(b), "matched", nrow(m), if (MODE == "new") "(CMAS and CDE absence rates only)", "\nlargest differences\n"); print(signif(dif, 2))
stopifnot(nrow(a) == nrow(m), nrow(b) == nrow(m), all(dif < 1e-6)); cat("check passed\n")
if (MODE == "new") { r <- fread(file.path(O, "Table_CO_school_hazard_models_long.csv"))[outcome == "chronic"]
  print(r[family %in% c("single", "joint", "count", "combination") | grepl("^psi", term), .(spec, family, exposure, per_days, est = round(estimate, 3), lo = round(ci_low, 3), hi = round(ci_high, 3), p = signif(p, 2), q = signif(q_bh, 2), n_obs, n_schools, n_districts, years)], nrows = 200)
  print(r[grepl("modifier", family) & grepl("^diff", term), .(spec, family, product, modifier, exposure, est = round(estimate, 3), p = signif(p, 2), q = signif(q_bh, 2))][q < .1 | p < .05])
  print(r[grepl("^pm25_s", family), .(product, spec, family, exposure, est = round(estimate, 3), lo = round(ci_low, 3), hi = round(ci_high, 3), p = signif(p, 2), q = signif(q_bh, 2), n_obs, n_schools, years)]) }
