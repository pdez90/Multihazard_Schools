# Paths, settings and model helpers for the heat + smoke and test score analysis.
# Run from ~/Downloads/SchoolDistricts so that its renv library is used:
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_compound_scores/R/run_all.R
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest) })
# PRISM labels a day by the morning it ends (12 UTC), so the maximum temperature labelled D is the afternoon of D - 1.
# A 31 December whose next label is not in the files keeps its own label.
prism_calendar <- function(t, id) { s <- data.table::copy(t)[, date := date - 1L]; l <- t[format(date, "%m-%d") == "12-31"][!s, on = c(id, "date")]; rbind(s, l) }
DIR  <- normalizePath(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"))
MAIN <- normalizePath(Sys.getenv("MAIN_REPO", "~/Downloads/SchoolDistricts"))
HO   <- normalizePath(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"))
DER <- file.path(DIR, "data", "derived"); OUT <- file.path(DIR, "output"); FIG <- file.path(OUT, "figures")
for (p in c(DER, FIG)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
COEX <- file.path(MAIN, "data", "derived", "coexposure_outputs_liu")
DAILY <- file.path(COEX, "district_day_2010_2023_hazards_coexposures.fst")
PANEL <- file.path(COEX, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
threads_fst(6); setDTthreads(6); setFixest_nthreads(4); setFixest_notes(FALSE)
CONTROLS <- c("est_population_5_17_poverty_pct", "log_pop517")
YS <- c(reading = "cs_mn_avg_rla_ol", math = "cs_mn_avg_mth_ol")

# States that did not test in spring, with the first spring-testing year (label = spring of the
# school year). Gilraine and Zheng, NBER w30061, Table A.1, compiled by them from news articles, so
# approximate. Every earlier state-year is treated as not spring-testing.
NOT_SPRING <- data.table(
  state_fips = c("10", "19", "16", "23", "26", "33", "38", "41", "44", "50", "55"),
  state = c("DE", "IA", "ID", "ME", "MI", "NH", "ND", "OR", "RI", "VT", "WI"),
  season = c("year-round", "year-round", "year-round", "fall", "fall", "fall", "fall", "year-round", "fall", "fall", "fall"),
  first_spring = c(2015, 2015, 2015, 2015, 2015, 2015, 2015, 2014, 2016, 2015, 2015))

# Windows as school-year months. p_ = the July and August before the school year (part of the
# July-June year t), f_ = the July and August after it (part of year t + 1).
WINDOWS <- list(A = c(7:12, 1:6), B = c(9:12, 1:5), C = c(9:12, 1:2), D = c(9:12, 1:3),
                AprMay = 4:5, June = 6, H = 7:8)
WLAB <- c(A = "A Jul-Jun", B = "B Sep-May", C = "C Sep-Feb", D = "D Sep-Mar", AprMay = "Apr-May", June = "June",
          H = "H preceding Jul-Aug", I = "I following Jul-Aug")
stars <- function(x) signif(x, 2)
save_csv <- function(d, f) { fwrite(d, file.path(OUT, f)); invisible(d) }

# Fit a model and return estimates for named linear combinations of coefficients, with
# district-clustered and state-clustered (main) inference.
#   combos: named list; each element is a named numeric vector of coefficient weights
fit <- function(d, y, rhs, combos, fe = "leaid + state_sy", controls = CONTROLS, full = FALSE) {
  m <- feols(as.formula(paste(y, "~", paste(c(rhs, controls), collapse = " + "), "|", fe)), data = d, notes = FALSE, warn = FALSE)
  b <- coef(m)
  Vs <- vcov(m, cluster = ~state_fips); Vd <- vcov(m, cluster = ~leaid)
  Gs <- uniqueN(d$state_fips[obs(m)]); Gd <- uniqueN(d$leaid[obs(m)])
  r <- rbindlist(lapply(names(combos), function(k) {
    w <- combos[[k]]
    if (!all(names(w) %in% names(b))) return(data.table(term = k, estimate = NA_real_))
    e <- sum(w * b[names(w)]); ses <- sqrt(drop(t(w) %*% Vs[names(w), names(w)] %*% w)); sed <- sqrt(drop(t(w) %*% Vd[names(w), names(w)] %*% w))
    data.table(term = k, estimate = e, se_state = ses, ci_low = e - qt(.975, Gs - 1) * ses, ci_high = e + qt(.975, Gs - 1) * ses,
               p_state = 2 * pt(-abs(e / ses), Gs - 1), se_district = sed, ci_low_d = e - qt(.975, Gd - 1) * sed,
               ci_high_d = e + qt(.975, Gd - 1) * sed, p_district = 2 * pt(-abs(e / sed), Gd - 1))
  }), fill = TRUE)
  r[, `:=`(n = nobs(m), n_districts = Gd, n_states = Gs)]
  if (full) attr(r, "model") <- m
  r
}
# heat days, smoke days and same-day overlap of one window
hsx <- function(h = "H", s = "S", hs = "HS") {
  l <- list(heat = 1, smoke = 1, excess = 1, total = c(1, 1, 1))
  names(l$heat) <- h; names(l$smoke) <- s; names(l$excess) <- hs; names(l$total) <- c(h, s, hs); l
}
