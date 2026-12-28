# ============================================================
# functions.R -- model helpers for steps 05-07.
# Main model, fitted with fixest::feols, weighted by enrollment:
#   absence rate_it = b * hazard_it + calendar_t + weather_it + school-by-school-year effect
#                     + month-by-school-year effect + day-of-week effect + e_it
#   calendar_t: day before / after a gap in the school calendar, first five school days, 17-30 June
#   weather_it: precipitation (mm), snowfall that day and the day before (mm), degrees below 0 C (tmin)
# Date model: the month, weekday and calendar terms are replaced by one effect per date.
# Standard errors: two-way by school and date (main); by school and calendar week (se_week).
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(fixest); library(fst) })
setFixest_notes(FALSE)
CALV <- c("pre_break", "post_break", "first_week", "late_june"); WX <- c("ppt", "snow", "snow_prev", "cold")
FE_MAIN <- "unit^sy + mon^sy + dow"; FE_DATE <- "unit^sy + date"
TYPES <- c("heat_only", "smoke_only", "ozone_only", "heat_ozone", "heat_smoke", "smoke_ozone", "heat_smoke_ozone", "storm")
load_panel <- function(level, place) {
  d <- read_fst(file.path(DERIVED_DIR, paste0("panel_", level, "_", tolower(place), ".fst")), as.data.table = TRUE)
  for (t in TYPES) set(d, j = paste0("t_", t), value = as.integer(d$type == t))
  d[]
}
main_sample <- function(d) d[main == TRUE & date >= MAIN_START & date <= MAIN_END]
# distinct dates with any exposed unit, and with at least 10% of units exposed
ndates <- function(d, x) { z <- d[get(x) > 0, .N, by = date]; a <- d[, .(n = .N), by = date][z, on = "date"]; c(any = nrow(z), ten = a[N / n >= 0.10, .N]) }
fit <- function(d, xs, fe = FE_MAIN, extra = NULL, report = xs, meta = list(), w = "enrolled", contrasts = NULL, continuous = FALSE) {
  ctl <- c(WX, if (fe == FE_MAIN) CALV, extra)
  d <- d[complete.cases(d[, c("rate", xs, ctl, w), with = FALSE])]
  use_x <- xs[vapply(xs, function(v) uniqueN(d[[v]]) > 1, TRUE)]
  if (!length(use_x)) return(NULL)
  f <- as.formula(paste("rate ~", paste(c(use_x, ctl), collapse = "+"), "|", fe))
  m <- tryCatch(feols(f, data = d, weights = d[[w]], cluster = ~unit + date), error = function(e) { message("model failed: ", conditionMessage(e)); NULL })
  if (is.null(m)) return(NULL)
  V <- vcov(m); Vw <- vcov(m, cluster = ~unit + week); b <- coef(m); base <- as.data.table(meta)
  cr <- if (nrow(base)) base else data.table(dummy = 1)
  df <- min(uniqueN(d$unit), uniqueN(d$date)) - 1; tq <- qt(0.975, df)
  one <- function(lab, L, dates) {
    est <- sum(L * b[names(L)]); s <- sqrt(as.numeric(t(L) %*% V[names(L), names(L)] %*% L)); sw <- sqrt(as.numeric(t(L) %*% Vw[names(L), names(L)] %*% L))
    cbind(cr, data.table(term = lab, estimate = est, se = s, ci_low = est - tq * s, ci_high = est + tq * s, p = 2 * pt(-abs(est / s), df), se_week = sw, p_week = 2 * pt(-abs(est / sw), df),
                         n_dates = dates[1], n_dates_10pct = dates[2], n_obs = nobs(m), n_units = uniqueN(d$unit), mean_rate = weighted.mean(d$rate, d[[w]])))
  }
  r <- list()
  for (x in intersect(report, use_x)) if (x %in% names(b)) r[[x]] <- one(x, setNames(1, x), if (continuous) c(uniqueN(d$date), uniqueN(d$date)) else ndates(d, x))
  for (k in names(contrasts)) { L <- contrasts[[k]]; if (all(names(L) %in% names(b))) { nd <- vapply(names(L), function(v) ndates(d, v), c(0, 0)); r[[k]] <- one(k, L, apply(nd, 1, min)) } }
  if (!length(r)) return(NULL)      # every reported term was dropped as collinear
  r <- rbindlist(r); if (nrow(r) && !nrow(base)) r[, dummy := NULL]
  r[, flag := fifelse(n_dates < MIN_DATES, "too few dates", "")][]
}
CONTR <- list(`additivity heat+ozone`  = c(t_heat_ozone = 1, t_heat_only = -1, t_ozone_only = -1),
              `additivity heat+smoke`  = c(t_heat_smoke = 1, t_heat_only = -1, t_smoke_only = -1),
              `additivity smoke+ozone` = c(t_smoke_ozone = 1, t_smoke_only = -1, t_ozone_only = -1))
cum <- function(h) setNames(list(setNames(rep(1, 4), c(h, paste0(h, "_l", 1:3)))), paste0(h, " cumulative lag 0-3"))
