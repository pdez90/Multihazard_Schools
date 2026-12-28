# ============================================================
# functions.R -- model helpers, shared by steps 07-10.
#   pct_it = b * exposure_it + school effect + state-by-year effect + e_it
# fixest::feols, weighted by enrollment, standard errors clustered by the district holding the school (and,
# always reported next to it, by state). No other covariates.
# Exposure names: <hazard>_<window>_<source>, e.g. smoke_sch_p (window sch / full / sepmay; source p = school point, d = district).
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(fixest); library(fst) })
setFixest_notes(FALSE); setFixest_nthreads(2); setDTthreads(4)
TEN <- c("heat", "smoke", "ozone", "exactly_1", "atleast_2", "any_hazard", "only_smoke", "only_heat", "only_ozone", "pm_gt15")
unit_of <- function(x) if (sub("^lead_", "", x) %in% TEN) 10 else 1
# the seven named main tests: exposure reported, and everything in its model
MAIN <- c(setNames(lapply(HAZ, function(h) h), HAZ), list(heat_smoke = c("heat_smoke", "heat", "smoke"), smoke_ozone = c("smoke_ozone", "smoke", "ozone")))
LAB <- c(HAZ_LAB, heat_smoke = "Heat + smoke on the same day (with heat, smoke)", smoke_ozone = "Smoke + ozone on the same day (with smoke, ozone)",
         exactly_1 = "Days with exactly 1 hazard", atleast_2 = "Days with 2+ hazards", any_hazard = "Days with any hazard")
FE0 <- "ncessch + state_sy"

fit <- function(d, xs, win = "sch", src = "p", report = xs[1], y = "pct", fe = FE0, wt = "enrollment", vv = NULL) {
  cols <- if (is.null(vv)) paste(xs, win, src, sep = "_") else vv
  keep <- complete.cases(d[, c(y, cols), with = FALSE]); dd <- d[keep, intersect(unique(c(y, cols, "ncessch", "geo", "leaid", "st", "sy", "state_sy", "def_state_sy", "geo_sy", "ncessch_def", wt)), names(d)), with = FALSE]; dd[, w_fit := if (is.null(wt)) 1 else get(wt)]
  sx <- paste0("x_", seq_along(xs)); for (i in seq_along(xs)) set(dd, j = sx[i], value = dd[[cols[i]]] / unit_of(xs[i]))
  blank <- function(why) data.table(exposure = report, per_days = vapply(report, unit_of, 1), estimate = NA_real_, note = why)
  if (!nrow(dd)) return(blank("no data"))
  f <- as.formula(paste(y, "~", paste(sx, collapse = "+"), "|", fe))
  m <- tryCatch(feols(f, dd, weights = ~w_fit, cluster = ~geo), error = function(e) conditionMessage(e))
  if (is.character(m)) return(blank(m))
  a <- coeftable(m); ci <- confint(m); b <- coeftable(m, cluster = ~st); cb <- confint(m, cluster = ~st); u <- dd[obs(m)]
  rbindlist(lapply(match(report, xs), function(i) { if (!sx[i] %in% rownames(a)) return(blank("not estimable: no variation left"))
    z <- u[[cols[i]]]
    data.table(exposure = xs[i], per_days = unit_of(xs[i]), estimate = a[sx[i], 1], ci_low = ci[sx[i], 1], ci_high = ci[sx[i], 2], se = a[sx[i], 2], p = a[sx[i], 4], ci_low_state = cb[sx[i], 1], ci_high_state = cb[sx[i], 2], p_state = b[sx[i], 4],
               n_obs = nobs(m), n_schools = uniqueN(u$ncessch), n_districts = uniqueN(u$geo), n_states = uniqueN(u$st), years = paste(sort(unique(u$sy)), collapse = " "), mean_days = mean(z), pct_exposed = 100 * mean(z > 0), schools_exposure_varies = uniqueN(u$ncessch[abs(z - ave(z, u$ncessch)) > 1e-9]), note = "") }), fill = TRUE)
}
run_main <- function(d, check, ...) rbindlist(lapply(names(MAIN), function(k) cbind(data.table(check = check, test = k), fit(d, MAIN[[k]], ...))), fill = TRUE)
fmt <- function(e, l, h, k = 3) sprintf(paste0("%.", k, "f (%.", k, "f, %.", k, "f)"), e, l, h)
load_panel <- function() { d <- read_fst(file.path(DERIVED_DIR, "analysis_panel.fst"), as.data.table = TRUE); d }
main_sample <- function(d) d[sy %in% SY_10 ]
SY_10 <- local({ f <- file.path(DERIVED_DIR, "main_years.csv"); if (file.exists(f)) fread(f)$sy else SY_10PCT })
