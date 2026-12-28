# 06_denver_ac.R -- did attendance change in Denver schools when they got air conditioning?
# Difference-in-differences within Denver Public Schools, 2021-22 to 2025-26. 11 buildings were cooled
# before 2023-24, 13 before 2024-25 and 2 before 2025-26. Comparison: the Denver schools still listed as
# uncooled (main), or all other Denver schools (second comparison). School and year fixed effects;
# SE clustered by school. Then: do warm days (>= 80 F) matter less once a school is cooled?
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R")); suppressMessages(library(fixest)); setFixest_notes(FALSE)
b <- fread(file.path(DER_DIR, "school_buildings.csv"), colClasses = list(character = c("ncessch", "cde_dist", "cde_sch")))[cde_dist == "0880" & !(virtual %in% c(1, 3))]
a <- fread(file.path(DER_DIR, "panel_attendance.csv"), colClasses = list(character = c("cde_dist", "cde_sch"))); ex <- fread(file.path(DER_DIR, "school_year_exposures.csv"), colClasses = list(character = "ncessch"))[window == "att" & days == "weekday"]
d <- merge(a, b[, .(school_id, ncessch, campus, dps_cooled_sy, dps_uncooled_2024, cool_psf)], by = "school_id"); d[, grp := fcase(!is.na(dps_cooled_sy), "cooled", dps_uncooled_2024 == 1, "still uncooled", default = "other")]
d[, cooled := as.integer(!is.na(dps_cooled_sy) & sy >= dps_cooled_sy)]; d[, first := fifelse(is.na(dps_cooled_sy), 10000L, dps_cooled_sy)]
tab <- d[, .(schools = uniqueN(school_id), absence = mean(absence), chronic = mean(chronic, na.rm = TRUE)), by = .(grp, first, sy)][order(grp, first, sy)]; fwrite(tab, file.path(OUT_DIR, "Table_denver_group_means.csv"))
est <- function(x, y, lab) { x <- x[!is.na(get(y))]; if (y == "chronic") x <- x[first > 2024]     # chronic absence starts in 2023-24: the first group has no "before"
  f <- feols(as.formula(paste(y, "~ cooled | school_id + sy")), x, cluster = ~school_id); ct <- confint(f)
  data.table(comparison = lab, outcome = y, est = coef(f)[[1]], lo = ct[1, 1], hi = ct[1, 2], p = pvalue(f)[[1]], n = nobs(f), treated = uniqueN(x[first < 9999, school_id]), comparison_schools = uniqueN(x[first > 9999, school_id])) }
r <- rbindlist(lapply(c("absence", "excused_pct", "unexcused_pct", "chronic"), function(y) rbind(est(d[grp != "other"], y, "Denver schools still uncooled"), est(d, y, "all other Denver schools"))))
# staggered timing: Sun and Abraham (2021) estimator, plus a pre-trend check
s <- feols(absence ~ sunab(first, sy) | school_id + sy, d[grp != "other"], cluster = ~school_id); es <- as.data.table(coeftable(s), keep.rownames = "term"); print(es)
ag <- summary(s, agg = "att"); r <- rbind(r, data.table(comparison = "Denver schools still uncooled (Sun-Abraham)", outcome = "absence", est = coef(ag)[["ATT"]], lo = confint(ag)["ATT", 1], hi = confint(ag)["ATT", 2], p = pvalue(ag)[["ATT"]], n = nobs(s), treated = uniqueN(d[grp == "cooled", school_id]), comparison_schools = uniqueN(d[grp == "still uncooled", school_id])))
fwrite(r, file.path(OUT_DIR, "Table4_denver_ac.csv")); fwrite(es, file.path(OUT_DIR, "Table4b_denver_event_study.csv")); print(r)
h <- merge(d[sy >= 2023 & grp != "other"], ex[, .(ncessch, sy, heat80, heat90)], by = c("ncessch", "sy")); print(h[, .(heat80 = mean(heat80), sd = sd(heat80), heat90 = mean(heat90)), by = sy][order(sy)])
