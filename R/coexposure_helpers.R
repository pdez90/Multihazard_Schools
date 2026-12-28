# Helpers for the daily hazard flags and the yearly counts built from them (steps 08 and 15).
#
# A flag is 1 (hazard present), 0 (known to be absent) or NA (not known). NA is never read as 0:
#   - a day has all of a set of hazards if every flag is 1, does not if any flag is 0, and is NA otherwise
#   - a day has at least k hazards if k flags are 1, does not if fewer than k could be 1 even when every unknown
#     flag is counted, and is NA otherwise
#   - a day has exactly k hazards only when every flag is known

suppressPackageStartupMessages(library(data.table))

# A yearly count is reported only when at least this share of the year's days has a known value.
MIN_DAY_COVERAGE <- 0.95

flag_known_present <- function(d, vars) { n <- integer(nrow(d)); for (v in vars) { x <- d[[v]]; n <- n + (!is.na(x) & x == 1L) }; n }
flag_unknown       <- function(d, vars) { n <- integer(nrow(d)); for (v in vars) n <- n + is.na(d[[v]]); n }

all_present <- function(d, vars) {
  p <- flag_known_present(d, vars); m <- flag_unknown(d, vars)
  out <- rep(0L, length(p)); out[p + m == length(vars)] <- NA_integer_; out[p == length(vars)] <- 1L; out
}
any_present   <- function(p, m) at_least_k(p, m, 1L)
at_least_k    <- function(p, m, k) { out <- rep(0L, length(p)); out[p + m >= k] <- NA_integer_; out[p >= k] <- 1L; out }
exactly_k     <- function(p, m, k) { out <- as.integer(p == k); out[m > 0L] <- NA_integer_; out }

# Hazard present today or yesterday (two-day window). `yesterday` is NA when it is not known, 0 when there is no earlier day.
either_day <- function(today, yesterday) {
  out <- rep(0L, length(today)); out[is.na(today) | is.na(yesterday)] <- NA_integer_
  out[(!is.na(today) & today == 1L) | (!is.na(yesterday) & yesterday == 1L)] <- 1L; out
}

# Yearly count of a daily flag: missing when too few days are known.
count_known <- function(x, min_share = MIN_DAY_COVERAGE) {
  if (mean(!is.na(x)) < min_share) NA_integer_ else as.integer(sum(x, na.rm = TRUE))
}
# The same for many columns and groups at once (grouped sums, so it is fast on 67 million rows).
count_known_by <- function(dt, vars, by, min_share = MIN_DAY_COVERAGE) {
  n <- dt[, .(n__ = .N), by = by]
  s <- dt[, lapply(.SD, sum, na.rm = TRUE), by = by, .SDcols = vars]
  has_na <- vars[vapply(vars, function(v) anyNA(dt[[v]]), logical(1))]
  for (v in has_na) {
    u <- dt[is.na(get(v)), .(u__ = .N), by = by][n, on = by]
    stopifnot(nrow(u) == nrow(s))
    set(s, which(!is.na(u$u__) & 1 - u$u__ / u$n__ < min_share), v, NA_integer_)
  }
  s[]
}

# The step 15 scripts add the flags up over windows, so they need 0 or 1. This replaces NA by 0 only where that cannot
# hide missing data: every flag other than heat must be fully known, and heat may be missing only in district-years that
# the annual panel already reports as missing (`heat_known` lists the others) or on up to 5% of a district-year's days.
fill_flags_checked <- function(d, day_cols, heat_known = NULL, heat = "heat_eh_paper") {
  for (cc in setdiff(day_cols, heat)) if (anyNA(d[[cc]])) stop(cc, " is missing on ", sum(is.na(d[[cc]])), " district-days, so it cannot be counted as absent.", call. = FALSE)
  if (heat %in% day_cols && anyNA(d[[heat]])) {
    n <- d[, .(share = mean(is.na(.SD[[1]]))), by = .(join_id, year), .SDcols = heat][share > 1 - MIN_DAY_COVERAGE]
    if (!is.null(heat_known)) n <- n[paste(join_id, year) %in% heat_known]
    if (nrow(n)) stop("Heat is missing for ", nrow(n), " district-years that the annual panel reports as known.", call. = FALSE)
  }
  for (cc in day_cols) { x <- as.integer(d[[cc]]); x[is.na(x)] <- 0L; set(d, j = cc, value = x) }
  invisible(d)
}
