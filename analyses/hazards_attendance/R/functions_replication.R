# functions_replication.R -- shared by steps 22-28 (replication of Lim et al. 2026)
suppressPackageStartupMessages({ library(splines); library(parallel) }); NC <- max(1L, min(12L, detectCores() - 4L)); setFixest_nthreads(1); setDTthreads(4); options(width = 200)
TV <- paste0("t", 1:4); HV <- paste0("h", 1:3); WXV <- c(TV, HV, "holiday")
rep_sample <- function() { d <- read_fst(file.path(DERIVED_DIR, "replication_sample.fst"), as.data.table = TRUE); d[, id := .GRP, by = .(unit, sy, mon, dow)]; d[, y := y_np]; d[, s := as.integer(s_tract > 0)]; d }
# Two readings of the paper's control rule. "stated": at least `minc` days WITHOUT smoke in the stratum, as the paper words it. "counts": at least `minc` days of any
# kind and one control, the reading that reproduces the paper's own counts (95.2% of school-days and 78 of 79 smoke dates kept).
# Strata with no smoke day stay in under both and inform the covariate terms.
RULES <- c("stated", "counts")
keep_strata <- function(d, minc = 3L, rule = "stated") { k <- d[, .(c0 = sum(s == 0), n = .N), by = id]; k <- if (rule == "stated") k[c0 >= minc, id] else k[n >= minc & c0 >= 1, id]; d[id %in% k] }
add_basis <- function(d) { a <- ns(d$temp, df = 4); b <- ns(d$rh, df = 3); for (j in 1:4) set(d, j = TV[j], value = a[, j]); for (j in 1:3) set(d, j = HV[j], value = b[, j]); d }
prep <- function(d, minc = 3L, rule = "stated") add_basis(keep_strata(copy(d), minc, rule))
rhs <- function(v) paste(v, collapse = " + ")
# conditional Poisson through a fixed effect for every stratum, offset log(enrollment)
pois <- function(d, x = "s", cov = WXV, fe = "id", coef_only = FALSE, se = "iid") { f <- as.formula(paste0("y ~ ", rhs(c(x, cov)), " | ", fe)); feglm(f, data = d, family = "poisson", offset = ~log(enrolled), only.coef = coef_only, notes = FALSE, warn = FALSE, glm.tol = 1e-9, fixef.tol = 1e-8, vcov = if (coef_only) NULL else se) }
bs <- function(d, x = "s", ...) unname(pois(d, x, ..., coef_only = TRUE)[x])
# parallel map. fixest very rarely crashes a worker process (segmentation fault in its compiled code), so refits that return nothing are run again, up to 3 times, and counted;
# 3% of the finished refits (at least 2) are computed a second time and must be identical.
pm <- function(X, f) { bad_ <- function(r) vapply(r, function(z) inherits(z, "try-error") || is.null(z), TRUE); go <- function(k) suppressWarnings(mclapply(X[k], f, mc.cores = NC, mc.preschedule = FALSE)); r <- go(seq_along(X)); length(r) <- length(X)
  for (a in 1:3) { b <- which(bad_(r)); if (!length(b)) break; message("pm: ", length(b), " of ", length(X), " refits crashed or failed, repeating (", a, ")"); r[b] <- go(b) }
  if (any(bad_(r))) stop("worker failed: ", r[[which(bad_(r))[1]]]); if (length(X) >= 10) { k <- unique(round(seq(1, length(X), length.out = max(2, ceiling(.03 * length(X)))))); if (!isTRUE(all.equal(go(k), r[k], tolerance = 1e-12))) stop("repeated refits differ") }; r }
jk_se <- function(b) { b <- b[is.finite(b)]; n <- length(b); sqrt((n - 1) / n * sum((b - mean(b))^2)) }
ci <- function(b, se) data.table(rr = exp(b), lo = exp(b - 1.96 * se), hi = exp(b + 1.96 * se), se_log = se, p = 2 * pnorm(-abs(b / se)))
smoke_dates <- function(d) sort(unique(d[s == 1, date]))
jack_smoke <- function(d, dates = smoke_dates(d), ...) unlist(pm(as.list(dates), function(k) bs(d[date != k], ...)))
# student-weighted percentage points: everybody exposed minus nobody exposed, over all rows and over smoke rows
points_ <- function(m, d, b) { mu <- predict(m, newdata = d, type = "response"); ok <- is.finite(mu); m0 <- mu / exp(b * d$s); e <- d$s == 1; r <- function(k) 100 * sum(m0[k]) / sum(d$enrolled[k]); c(all = (exp(b) - 1) * r(ok), exposed = (exp(b) - 1) * r(ok & e), base_all = r(ok), base_exposed = r(ok & e)) }
few <- function(n) fifelse(n < 5, "too few dates", "")
# ---- our main linear model beside the published one, and paired inference
MC <- c(WX, CALV); SY_ <- function(x) year(x) + (month(x) >= 7)
TERM <- fread(file.path(OUT_DIR, "calendar_nyc.csv"))[, date := as.IDate(date)][offday == 0 & usable > 0 & !wday(date) %in% c(1, 7), .(sy, date)][order(date)]
# instructional days left after / passed before any date, from the calendar and never from attendance
POS <- fread(file.path(DERIVED_DIR, "school_positions.csv"))[place == "NYC"][, date := as.IDate(date)]
cal_pos <- function(d) { u <- unique(d[, .(date)])[, sy := SY_(date)]; z <- rbindlist(lapply(unique(u$sy), function(y) { t <- as.integer(TERM[sy == y, date]); a <- u[sy == y]; k <- as.integer(a$date); a[, `:=`(rem = length(t) - findInterval(k, t), since = findInterval(k - 1L, t))] })); z[POS, `:=`(rem = i.days_rem, since = i.days_since), on = "date"]; d[z, `:=`(days_rem = i.rem, days_since = i.since), on = "date"]; d[] }
# first_week is rebuilt here from the calendar
# (columns k and n of the panel are dropped: inside d[...] they would hide loop variables of the same name)
main_data <- function() { d <- main_sample(load_panel("school", "NYC")); d[, intersect(c("k", "n"), names(d)) := NULL]; d[, s := as.integer(smoke > 0)]; d <- d[complete.cases(d[, c("rate", "s", MC, "enrolled"), with = FALSE])]; L <- fread(file.path(DERIVED_DIR, "strata_school.csv"))[place == "NYC", .(unit, level4)]; d[L, level := i.level4, on = "unit"]; d[is.na(level) | level == "", level := "other"]; d <- cal_pos(d); d[, first_week_old := first_week][, first_week := as.integer(days_since < 5)]; d[] }
mfit <- function(d, x = "s", cov = MC, fe = FE_MAIN, w = d$enrolled, coef_only = FALSE) feols(as.formula(paste("rate ~", rhs(c(x, cov)), "|", fe)), d, weights = w, notes = FALSE, warn = FALSE, only.coef = coef_only)
# influence of every date on one coefficient; sqrt(sum of squares) is the date-clustered standard error, and influences of two models subtract date by date
infl <- function(m, d, term = "s") { V <- if (m$method_type == "feglm") m$cov.iid else m$cov.iid / m$sigma2; z <- as.vector(m$scores %*% V[, term]); g <- d$date[obs(m)]; r <- rowsum(z, as.integer(g)); setNames(r[, 1] * sqrt((m$nobs - 1) / (m$nobs - m$nparams) * nrow(r) / (nrow(r) - 1)), rownames(r)) }
se_i <- function(a) sqrt(sum(a^2)); pair_i <- function(a, b) { k <- union(names(a), names(b)); f <- function(v) { u <- v[k]; u[is.na(u)] <- 0; u }; se_i(f(a) - f(b)) }
lin_rr <- function(d, b) { e <- d$s == 1; 1 + b / (weighted.mean(d$rate[e], d$enrolled[e]) - b) }
# HA_MODELS=main (for example) refits only that model and replaces only its rows in the output files
MODELS <- strsplit(Sys.getenv("HA_MODELS", "stated,counts,main"), ",")[[1]]; put_out <- function(x, f) { p <- file.path(OUT_DIR, f); if (length(MODELS) < 3 && file.exists(p)) { o <- fread(p); x <- rbind(o[!mod %in% MODELS], x, fill = TRUE) }; fwrite(x, p) }; MLAB <- c(stated = "published model, rule as stated", counts = "published model, rule matching the paper's counts", main = "our main model")
# ---- smoke yes/no on any calendar day for the row's place: tract file for the published model, 10 km cell for ours
smoke_lookup <- function(mod) {
  if (mod == "main") { m <- readRDS(file.path(DERIVED_DIR, "points", "smoke.rds")); cd <- as.IDate(colnames(m)); return(function(d, dt) { v <- as.integer(m[cbind(d$pid, match(dt, cd))] > 0); v[is.na(v)] <- 0L; v }) }
  q <- fread(file.path(DERIVED_DIR, "replication_tract_smoke_nyc.csv"), colClasses = c(GEOID = "character"))[, date := as.IDate(date)][smoke > 0]; key <- paste(q$GEOID, as.integer(q$date)); function(d, dt) as.integer(paste(d$GEOID, as.integer(dt)) %in% key)
}
