# ============================================================
# 10_followup_definitions.R -- FOLLOW-UP, specified after the main results were seen. Main model with looser definitions.
# Heat: strict rule; tmax >= 85 F; at or above the location's own 95th percentile of school days (main period). Smoke: > 0, and > 5 ug/m3.
# For each heat definition with smoke (> 0) on the same day, and with smoke on that day or the 3 calendar days before:
# heat alone, smoke alone, both, and the departure from additivity (both - heat alone - smoke alone).
# Also without 17-30 June, for every model. RI September 2021 - December 2023 is shown apart.
# Usage: Rscript 10_followup_definitions.R            -> output/followup_B_definitions.csv
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
source(file.path(HA_DIR, "R", "functions.R")); source(file.path(HA_DIR, "R", "functions_followup.R")); a <- commandArgs(TRUE); PD <- file.path(OUT_DIR, "parts_followup"); dir.create(PD, showWarnings = FALSE)
if (!length(a)) {
  J <- data.table(level = rep(c("school", "district"), each = 3), pl = c("NYC", "RI", "RI"), period = c("main", "main", "post"))
  st <- unlist(parallel::mclapply(seq_len(nrow(J)), function(i) { lg <- file.path(LOG_DIR, sprintf("10_%s_%s_%s.txt", J$level[i], J$pl[i], J$period[i])); system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HA_DIR, "R", "10_followup_definitions.R")), J$level[i], J$pl[i], J$period[i]), stdout = lg, stderr = lg) }, mc.cores = 6, mc.preschedule = FALSE))
  if (any(st != 0)) stop("a part failed; see logs/10_*.txt")
  r <- rbindlist(lapply(seq_len(nrow(J)), function(i) fread(file.path(PD, sprintf("B_%s_%s_%s.csv", J$level[i], J$pl[i], J$period[i])))), fill = TRUE); r[is.na(flag), flag := ""]
  r[, q := NA_real_]; r[flag == "" & check == "main", q := p.adjust(p, "BH"), by = .(place, level, period)]; r[, note := NOTE]
  fwrite(r, file.path(OUT_DIR, "followup_B_definitions.csv")); cat("rows", nrow(r), "\n"); quit(save = "no")
}
setFixest_nthreads(3); Z <- load_fu(a[1], a[2], a[3]); d <- Z$d; X <- Z$X
q95 <- rowq(load_fu(a[1], a[2], "main")$X$tmax[, ALLD %in% Z$term$date & ALLD <= MAIN_END, drop = FALSE], .95)
if (a[1] == "school" && a[3] == "post") { p0 <- sort(unique(d$pid)); q95 <- rowq(c2f(rd_pt("tmax"))[p0, ALLD %in% Z$term$date & ALLD <= MAIN_END], .95) } else if (a[3] == "post") q95 <- rowq(X$tmax[, ALLD %in% Z$term$date & ALLD <= MAIN_END, drop = FALSE], .95)
stopifnot(length(q95) == nrow(X$tmax)); s0 <- (X$smoke > 0) * 1L; s3 <- roll_any(s0, 3)
d[, `:=`(h_strict = heat, h_85 = as.integer(at_(X$tmax, d) >= 85), h_p95school = as.integer(at_(X$tmax, d) >= q95[r]), s_same = at_(s0, d), s_3d = at_(s3, d), smoke_5 = as.integer(at_(X$smoke, d) > 5))]
cat("same-day smoke equals the panel's flag on", round(100 * mean(d$s_same == d$smoke), 3), "% of rows\n"); res <- list()
LAB <- c(h_strict = "strict (90 F and own 95th pct)", h_85 = "85 F or hotter", h_p95school = "own 95th pct of school days"); SL <- c(s_same = "smoke the same day", s_3d = "smoke that day or 3 days before")
for (ck in c("main", "without 17-30 June")) { z <- if (ck == "main") d else d[late_june == 0]; mt <- function(h, s, m) list(place = a[2], level = a[1], period = a[3], check = ck, model = m, heat_definition = h, smoke_window = s)
  add <- function(r) if (!is.null(r) && nrow(r)) res[[length(res) + 1]] <<- r
  for (h in names(LAB)[-1]) add(fit(z, h, meta = mt(LAB[[h]], "", "heat alone in model"))); add(fit(z, "smoke_5", meta = mt("", "smoke > 5", "smoke alone in model")))
  for (h in names(LAB)) for (s in names(SL)) { z[, `:=`(heat_only = get(h) * (1L - get(s)), smoke_only = (1L - get(h)) * get(s), both = get(h) * get(s))]
    add(fit(z, c("heat_only", "smoke_only", "both"), meta = mt(LAB[[h]], SL[[s]], "heat x smoke"), contrasts = list(`departure from additivity` = c(both = 1, heat_only = -1, smoke_only = -1)))) } }
r <- rbindlist(res, fill = TRUE); fwrite(r, file.path(PD, sprintf("B_%s_%s_%s.csv", a[1], a[2], a[3]))); cat("finished", a, nrow(r), "\n")
