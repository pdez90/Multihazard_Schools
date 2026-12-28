# functions_followup.R -- helpers for the follow-up steps 09-12 (all specified after the main results were seen).
ALLD <- seq(DATE_MIN, DATE_MAX, by = 1L)
SYD  <- year(ALLD) + (month(ALLD) >= 7)
rd_pt <- function(p, label = FALSE) { x <- readRDS(file.path(DERIVED_DIR, "points", paste0(p, ".rds"))); if (!label) x <- prism_day(x, p); z <- matrix(NA_real_, nrow(x), length(ALLD)); z[, match(as.IDate(colnames(x)), ALLD)] <- x; z }
base_cols <- which(year(ALLD) %in% 2010:2014 & month(ALLD) %in% 5:9)
rowq <- function(m, q) apply(m, 1, quantile, q, na.rm = TRUE)
f2c <- function(f) (f - 32) / 1.8
c2f <- function(x) x * 1.8 + 32
calendar_term <- function(pl) {       # school days: at least half of the schools have usable data (as in 04_panels.R)
  cal <- fread(file.path(OUT_DIR, paste0("calendar_", tolower(pl), ".csv")))[, date := as.IDate(date)][date >= DATE_MIN & date <= DATE_MAX]
  cal[offday == 0 & usable > 0 & !wday(date) %in% c(1, 7), .(sy, date)][order(date)]
}
# 1 if x is 1 on the day or any of the previous k calendar days
roll_any <- function(x, k) { y <- x; for (l in seq_len(k)) y <- pmax(y, cbind(matrix(0L, nrow(x), l), x[, seq_len(ncol(x) - l)])); y }
NOTE <- "follow-up, specified after the main results were seen"
# ---- exposure matrices (rows = school location or district, columns = calendar days) and the matching analysis rows
SMP <- list(main = c(MAIN_START, MAIN_END), post = c(as.IDate("2021-08-15"), DATE_MAX))
load_fu <- function(level, pl, period) {
  d <- load_panel(level, pl)[main == TRUE & date >= SMP[[period]][1] & date <= SMP[[period]][2]]
  d[, c("k", "n") := NULL]   # panel columns named k or n would hide loop variables of the same name inside d[...]
  X <- list(tmax = c2f(rd_pt("tmax")), smoke = rd_pt("smoke"), o3 = rd_pt("ozone"))
  if (level == "school") { p <- sort(unique(d$pid)); X <- lapply(X, function(m) m[p, , drop = FALSE]); d[, r := match(pid, p)] }
  else { S <- load_panel("school", pl); if (pl == "NYC") S <- S[as.integer(district) <= 32]
    W <- S[use == TRUE, .(w = mean(enrolled)), by = .(district, sy, unit, pid)]; D <- sort(unique(d$district)); s <- sort(unique(SYD)); ls <- W[, .(a = min(sy), b = max(sy)), by = district]
    X <- lapply(X, function(m) { z <- matrix(NA_real_, length(D), length(ALLD)); for (i in seq_along(D)) for (y in s) { yy <- min(max(y, ls[district == D[i], a]), ls[district == D[i], b]); w <- W[district == D[i] & sy == yy]; if (!nrow(w)) next; cc <- which(SYD == y); z[i, cc] <- as.vector(crossprod(m[w$pid, cc, drop = FALSE], w$w)) / sum(w$w) }; z }); d[, r := match(district, D)] }
  d[, j := match(date, ALLD)]; list(d = d, X = X, term = calendar_term(pl))
}
at_ <- function(m, d) m[cbind(d$r, d$j)]
