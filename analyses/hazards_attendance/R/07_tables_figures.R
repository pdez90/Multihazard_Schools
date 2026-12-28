# ============================================================
# 07_tables_figures.R -- combines the model parts, adds Benjamini-Hochberg q-values within each
# city, level, sample, specification and family (estimates with too few dates left out), marks which
# results pass the checks, and draws the two figures.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages(library(ggplot2))
rd <- function(k) { f <- file.path(OUT_DIR, "parts", paste0("models_", c("NYC", "RI"), "_", k, ".csv")); rbindlist(lapply(f[file.exists(f)], fread), fill = TRUE) }
r <- rbindlist(lapply(c("main", "lags", "datefe", "checks"), rd), fill = TRUE)
r[is.na(flag), flag := ""]  # an all-empty flag column is read as NA
r[, q := NA_real_]; r[flag == "", q := p.adjust(p, "BH"), by = .(place, level, sample, spec, family)]
fwrite(r, file.path(OUT_DIR, "all_estimates.csv"))
pm <- rbindlist(lapply(c("NYC", "RI"), function(p) fread(file.path(OUT_DIR, paste0("permutation_", p, ".csv")))))
lo <- rbindlist(lapply(c("NYC", "RI"), function(p) fread(file.path(OUT_DIR, paste0("leave_one_year_out_", p, ".csv")))), fill = TRUE)
base <- r[level == "school" & sample == "main" & spec == "main" & family %in% c("single", "day type", "count")]
pick <- function(s, sp, lv, col) { z <- r[level == lv & sample == s & spec == sp, .(place, family, term, v = get(col))]; z[base[, .(place, family, term)], on = .(place, family, term), v] }
chk <- base[, .(place, family, term, estimate, ci_low, ci_high, p, q, p_week, n_dates, n_dates_10pct, flag)]
chk[, `:=`(no_late_june = pick("without 17-30 June", "main", "school", "estimate"), p_no_late_june = pick("without 17-30 June", "main", "school", "p"),
           date_fe = pick("main", "date FE", "school", "estimate"), p_date_fe = pick("main", "date FE", "school", "p"), district = pick("main", "main", "district", "estimate"), p_district = pick("main", "main", "district", "p"))]
l <- lo[, .(loo_min = min(estimate), loo_max = max(estimate), loo_max_p = max(p)), by = .(place, family, term)]; chk <- merge(chk, l, by = c("place", "family", "term"), all.x = TRUE, sort = FALSE)
chk <- merge(chk, pm[, .(place, term = exposure, estimate_date_level, p_perm_year_swap, p_perm_week_shift)], by = c("place", "term"), all.x = TRUE, sort = FALSE)
pl <- r[level == "school" & sample == "main" & family == "placebo", .(place, term = sub("_f5_10", "", term), placebo_future = estimate, p_placebo = p)]; chk <- merge(chk, pl, by = c("place", "term"), all.x = TRUE, sort = FALSE)
fwrite(chk, file.path(OUT_DIR, "robustness_summary.csv"))

# ---- Smoke estimate as a ratio to the mean absence rate, to compare with Lim et al. 2026 (doi 10.1016/j.envint.2026.110299)
cmp <- r[level == "school" & sample == "main" & spec == "main" & family == "single" & term == "smoke", .(place, estimate, mean_rate, ratio = 1 + estimate / mean_rate, ratio_low = 1 + ci_low / mean_rate, ratio_high = 1 + ci_high / mean_rate, published_rr = 1.12, published_low = 1.02, published_high = 1.23)]
fwrite(cmp, file.path(OUT_DIR, "smoke_vs_published.csv"))

# ---- Figure 1: day types by city
INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e6e6e6"; BLUE <- "#257de0"; SURF <- "#ffffff"
th <- theme_minimal(base_size = 11) + theme(plot.background = element_rect(fill = SURF, colour = NA), panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = GRID, linewidth = 0.3),
  text = element_text(colour = INK), axis.text = element_text(colour = INK2), plot.subtitle = element_text(colour = INK2), plot.caption = element_text(colour = INK2, hjust = 0), plot.title.position = "plot", plot.caption.position = "plot", strip.text = element_text(face = "bold", hjust = 0))
lab <- c(t_heat_only = "Heat only", t_smoke_only = "Smoke only", t_ozone_only = "Ozone only", t_heat_ozone = "Heat + ozone", t_heat_smoke = "Heat + smoke", t_smoke_ozone = "Smoke + ozone", t_heat_smoke_ozone = "Heat + smoke + ozone", t_storm = "Tropical storm")
f <- CJ(place = c("NYC", "RI"), term = names(lab)); f <- merge(f, r[level == "school" & sample == "main" & spec == "main" & family == "day type"], by = c("place", "term"), all.x = TRUE)
f[, `:=`(ok = !is.na(estimate) & n_dates >= MIN_DATES, city = c(NYC = "New York City", RI = "Rhode Island")[place], row = factor(lab[term], levels = rev(lab)))]
f[, note := fifelse(is.na(estimate), "no such school days", fifelse(!ok, sprintf("too few dates (%d)", n_dates), sprintf("%d dates", n_dates)))]
hi <- max(f[ok == TRUE, ci_high], 0.5); lw <- min(f[ok == TRUE, ci_low], -0.5)
g <- ggplot(f, aes(y = row)) + geom_vline(xintercept = 0, colour = INK2, linewidth = 0.4) +
  geom_linerange(data = f[ok == TRUE], aes(xmin = ci_low, xmax = ci_high), colour = BLUE, linewidth = 0.6) + geom_point(data = f[ok == TRUE], aes(x = estimate), colour = BLUE, size = 1.9) +
  geom_text(aes(x = hi + 0.08 * (hi - lw), label = note), hjust = 0, size = 3, colour = INK2) + facet_wrap(~city) + scale_y_discrete(limits = rev(unname(lab))) + scale_x_continuous(breaks = c(-4, -2, 0, 2, 4, 6, 8), limits = c(lw, hi + 0.62 * (hi - lw))) +
  labs(title = "Student absence on hazard days compared with days without hazards", subtitle = "Difference in absence rate (percentage points) and 95% CI, by type of day, January 2010 to 13 March 2020", x = "Percentage points", y = NULL,
       caption = "Same school, school year and month; adjusted for weekday, calendar and weather. Number of distinct calendar dates at right.\nEstimates resting on fewer than 5 dates are not drawn.") + th + theme(panel.grid.major.y = element_blank())
ggsave(file.path(OUT_DIR, "figure1_day_types.png"), g, width = 10, height = 5.2, dpi = 300, bg = SURF)
# ---- Figure 2: RI reporting by district and school year (one hue, light to dark)
z <- fread(file.path(OUT_DIR, "ri_reporting_by_district_year.csv")); big <- z[, .(m = mean(pct_usable), s = max(schools)), by = lea_name][s >= 3]
z <- z[lea_name %in% big$lea_name]; z[, lea := factor(lea_name, levels = big[order(m), lea_name])]
g <- ggplot(z, aes(factor(sy, labels = paste0(sort(unique(sy)) - 1, "-", substr(sort(unique(sy)), 3, 4))), lea, fill = pct_usable)) + geom_tile(colour = SURF, linewidth = 0.7) +
  scale_fill_gradientn(colours = c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e"), limits = c(0, 100), name = "% of school-days\nwith usable data") +
  labs(title = "Rhode Island: how much daily attendance was reported", subtitle = "Share of listed school-days with usable data, districts with 3 or more schools", x = NULL, y = NULL) + th + theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))
ggsave(file.path(OUT_DIR, "figure2_ri_reporting.png"), g, width = 9, height = 7.5, dpi = 300, bg = SURF)
cat("estimates:", nrow(r), "\n")
