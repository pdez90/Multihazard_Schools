# 15n: persistent versus annual exposure in the finance models, and inference checks
#
# A. Finance, between and within districts (2010-2020, 2020 dollars per pupil)
#    between   district means of each finance outcome on district means of each hazard, with mean
#              log population density, modal NCES urbanicity and state fixed effects, errors clustered by state
#              (the years averaged can differ between districts; R/15y repeats this on common periods and balanced
#              panels, and compares the within estimate with district fixed effects)
#    mundlak   the main within-between model (Figure 6). Exposure, log density, urbanicity and the year indicators are all split
#              into district means and yearly values, with state and year fixed effects and errors clustered by state (NAT_CL).
#              The within term equals district fixed effects with the same controls, which this script checks.
#    district_fe_state_year  the within estimate with district and state-by-year fixed effects (3+ and 2+ days)
#    county_state_year  the main finance model with county and state-by-year fixed effects
# B. Inference checks for the headline models
#    finance (3+ and 2+ days, five outcomes) and disparity (race shares + log density | state-year)
#    models with errors clustered by district, by state (primary), two-way by state and year, and
#    Conley spatial errors (100 km and 500 km, district coordinates from the CCD directory).
#    BH q-values are recomputed within each family under each error type.
# C. Trends: district fixed effects trends with errors clustered by state (main), by district, two-way by
#    district and year (shared annual shocks) and by year, and trends from the 14 national annual
#    means (OLS, conventional and HC1 errors).
#
# Outputs in output/revision/finance_between_within/ and output/revision/inference_checks/
# Run from the repository root:  Rscript R/15n_finance_between_within_inference.R

source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest) })
setFixest_nthreads(2); setFixest_notes(FALSE)
out_f <- here::here("output", "revision", "finance_between_within"); dir.create(out_f, recursive = TRUE, showWarnings = FALSE)
out_i <- here::here("output", "revision", "inference_checks"); dir.create(out_i, recursive = TRUE, showWarnings = FALSE)

panel_fst <- file.path(DERIVED_DIR, COEXP_SUBDIR, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
outcomes <- c(rev_total_pp = "Total revenue", rev_local_prop_tax_pp = "Property tax revenue", rev_state_pp = "State revenue",
              outlay_capital_total_pp = "Capital outlay", debt_longterm_issued_pp = "Long-term debt issued")
hazards <- c(primary_days_atleast_3_hazards = "3+ hazards", primary_days_atleast_2_hazards = "2+ hazards",
             days_heat_eh_paper = "Heat", days_ozone_ge140_ugm3 = "Ozone", days_smoke_gt0 = "Smoke",
             days_tc_storm_or_hurricane = "Tropical storm", days_wildfire_burn_any = "Wildfire burn")
race <- c("pct_hispanic", "pct_black", "pct_asian", "pct_aian")
cols <- c("join_id", "year", "log_pop_density", "nces_locale_group4", "ccd_dir_county_code", "ccd_dir_latitude",
          "ccd_dir_longitude", names(outcomes), names(hazards), race)
d0 <- as.data.table(read_fst(panel_fst, columns = cols))
d0[, join_id := sprintf("%07d", as.integer(gsub("[^0-9]", "", as.character(join_id))))]
d0[, `:=`(year = as.integer(year), st = substr(join_id, 1, 2))]
d0 <- d0[!st %in% c("02", "15", "72") & year %in% ANALYSIS_YEARS]
d0[, urb := fcase(grepl("city", tolower(nces_locale_group4)), "City", grepl("suburb", tolower(nces_locale_group4)), "Suburb",
                  grepl("town", tolower(nces_locale_group4)), "Town", grepl("rural", tolower(nces_locale_group4)), "Rural")]
# The county code must be the national five-digit FIPS code. It is stored as a number, so states 01-09 lose their first zero.
d0[, county := fifelse(is.na(ccd_dir_county_code), NA_character_, sprintf("%05d", as.integer(ccd_dir_county_code)))]
stopifnot(d0[!is.na(county), all(nchar(county) == 5 & as.integer(county) >= 1001)], d0[!is.na(county), mean(substr(county, 1, 2) == st) > 0.999])
d0[, `:=`(lat = as.numeric(ccd_dir_latitude), lon = as.numeric(ccd_dir_longitude))]
for (v in names(outcomes)) d0[, (v) := as.numeric(get(v)) * to_2020_factor(year)]
for (v in c(names(hazards), "log_pop_density")) d0[, (v) := as.numeric(get(v))]
for (r in race) { x <- as.numeric(d0[[r]]); if (max(x, na.rm = TRUE) > 1.5) x <- x / 100; d0[, (r) := x] }
# district coordinates: the most recent non-missing CCD location
loc <- d0[!is.na(lat) & !is.na(lon)][order(-year)][, .SD[1], by = join_id, .SDcols = c("lat", "lon")]
d0[, c("lat", "lon") := NULL]; d0 <- merge(d0, loc, by = "join_id", all.x = TRUE)

tidy <- function(m, term) { ct <- coeftable(m); data.table(estimate = ct[term, 1], se = ct[term, 2], p = ct[term, 4], n_obs = nobs(m)) }

# ---------------- A. Finance, between and within ----------------
f <- d0[year %in% FINANCE_YEARS]
modal <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_character_ else names(sort(table(x), decreasing = TRUE))[1] }
A <- list()
for (h in names(hazards)) {
  for (y in names(outcomes)) {
    z <- f[is.finite(get(y)) & is.finite(get(h)) & !is.na(log_pop_density) & !is.na(urb)]
    # between: one row per district
    b <- z[, .(yb = mean(get(y)), hb = mean(get(h)), ld = mean(log_pop_density), urb = modal(urb), st = st[1], n_years = .N), by = join_id]
    mb <- feols(yb ~ hb + ld + i(urb) | st, data = b, cluster = NAT_CL)
    A[[length(A) + 1]] <- cbind(data.table(model = "between", outcome = y, hazard = h, term = "district mean"), tidy(mb, "hb"))
    # Mundlak
    z[, ld := log_pop_density]
    w <- within_between_data(z, h)
    mm <- feols(within_between_formula(w, y), data = w, cluster = NAT_CL)
    fe <- feols(as.formula(paste(y, "~", h, "+ ld + i(urb) | join_id + year")), data = z, cluster = NAT_CL)
    stopifnot(abs(coef(mm)[["hw"]] - coef(fe)[[h]]) < 0.05)
    A[[length(A) + 1]] <- cbind(data.table(model = "mundlak", outcome = y, hazard = h, term = "between (district mean)"), tidy(mm, "hm"))
    A[[length(A) + 1]] <- cbind(data.table(model = "mundlak", outcome = y, hazard = h, term = "within (deviation)"), tidy(mm, "hw"))
    if (h %in% names(hazards)[1:2]) {
      ms <- feols(as.formula(paste(y, "~", h, "+ ld + i(urb) | join_id + st^year")), data = z, cluster = NAT_CL)
      A[[length(A) + 1]] <- cbind(data.table(model = "district_fe_state_year", outcome = y, hazard = h, term = "within (deviation)"), tidy(ms, h))
      mc <- feols(as.formula(paste(y, "~", h, "+ log_pop_density + i(urb) | county + st^year")), data = z[!is.na(county)], cluster = NAT_CL)
      A[[length(A) + 1]] <- cbind(data.table(model = "county_state_year", outcome = y, hazard = h, term = "annual days"), tidy(mc, h))
    }
  }
  message("finance ", h)
}
A <- rbindlist(A)
A[, q := p.adjust(p, "BH"), by = .(model, term)]
A[, `:=`(outcome_label = outcomes[outcome], hazard_label = hazards[hazard])]
A[, `:=`(lo = estimate - ci_mult(estimate, se, p) * se, hi = estimate + ci_mult(estimate, se, p) * se)]   # 95% intervals
fwrite(A, file.path(out_f, "finance_between_within.csv"))

# ---------------- B. Inference checks ----------------
VC <- list(district = ~join_id, state = ~st, state_year_twoway = ~st + year,
           conley_100km = vcov_conley(lat = "lat", lon = "lon", cutoff = 100),
           conley_500km = vcov_conley(lat = "lat", lon = "lon", cutoff = 500))
B <- list()
fz <- f[!is.na(lat) & !is.na(log_pop_density) & !is.na(urb)]
for (h in names(hazards)[1:2]) for (y in names(outcomes)) {
  z <- fz[is.finite(get(y)) & is.finite(get(h))]
  m <- feols(as.formula(paste(y, "~", h, "+ log_pop_density + i(urb) | st + year")), data = z, cluster = NAT_CL)
  for (v in names(VC)) {
    B[[length(B) + 1]] <- cbind(data.table(family = "finance", vcov = v, outcome = y), tidy_or_record(m, h, vcov = VC[[v]]))
  }
}
message("finance inference done")
dz <- d0[!is.na(lat) & !is.na(log_pop_density)][, state_year := paste(st, year)]
for (y in names(hazards)[c(3, 4, 5, 2, 1)]) {
  z <- dz[is.finite(get(y)) & complete.cases(dz[, race, with = FALSE])]
  m <- feols(as.formula(paste(y, "~", paste(race, collapse = " + "), "+ log_pop_density | state_year")), data = z, cluster = NAT_CL)
  for (v in names(VC)) {
    B[[length(B) + 1]] <- cbind(data.table(family = "disparity", vcov = v, outcome = y), tidy_or_record(m, race, vcov = VC[[v]]))
  }
  message("disparity ", y)
}
B <- rbindlist(B)
# Each family has a fixed size. A model without a standard error keeps its row and counts toward that size.
B[, `:=`(n_tests = .N, n_failed = sum(is.na(p))), by = .(family, vcov)]
stopifnot(B[family == "finance", all(n_tests == 2 * length(outcomes))], B[family == "disparity", all(n_tests == 5 * length(race))])
B[, q := p.adjust(p, "BH", n = .N), by = .(family, vcov)]
if (B[is.na(p), .N]) { cat("Failed inference calculations:\n"); print(B[is.na(p), .(family, vcov, outcome, term, error)]) }
B[family == "disparity", `:=`(estimate_per10 = estimate / 10, se_per10 = se / 10)]
fwrite(B, file.path(out_i, "inference_checks.csv"))

# ---------------- C. Trends ----------------
C <- list()
for (y in names(hazards)) {
  z <- d0[is.finite(get(y))]
  m <- feols(as.formula(paste(y, "~ year | join_id")), data = z, cluster = NAT_CL)
  for (v in c("state", "district", "district_year_twoway", "year")) {
    vc <- switch(v, state = NAT_CL, district = ~join_id, district_year_twoway = ~join_id + year, year = ~year)
    C[[length(C) + 1]] <- cbind(data.table(method = "district FE", vcov = v, outcome = y), tidy(summary(m, vcov = vc), "year"))
  }
  nm <- z[, .(v = mean(get(y))), by = year]
  mn <- feols(v ~ year, data = nm)
  for (v in c("iid", "hetero")) C[[length(C) + 1]] <- cbind(data.table(method = "national annual means", vcov = v, outcome = y), tidy(summary(mn, vcov = v), "year"))
}
C <- rbindlist(C)[, outcome_label := hazards[outcome]]
fwrite(C, file.path(out_i, "trend_inference.csv"))

print(A[hazard %in% names(hazards)[1:2]][, .(model, outcome, hazard = hazards[hazard], term, est = round(estimate, 1), se = round(se, 1), q = signif(q, 2))])
print(B[, .(family, vcov, outcome, term, est = signif(estimate, 3), se = signif(se, 2), p = signif(p, 2), q = signif(q, 2))])
print(C[, .(method, vcov, outcome, est = signif(estimate, 3), se = signif(se, 2), p = signif(p, 2))])

# ---------------- D. Figure 6: persistent and annual exposure to three or more hazards ----------------
# Reads only the csv written in section A, so it can be redrawn on its own:
#   sed -n '/^# ---------------- D\. Figure 6/,$p' R/15n_finance_between_within_inference.R > /tmp/fig6.R
#   Rscript -e 'source(here::here("R", "00_config.R")); source("/tmp/fig6.R")'
suppressPackageStartupMessages({ library(data.table); library(ggplot2) })
out_f6 <- here::here("output", "revision", "finance_between_within")
f6 <- fread(file.path(out_f6, "finance_between_within.csv"))
f6 <- f6[model == "mundlak" & hazard == "primary_days_atleast_3_hazards" &
         outcome %in% c("outlay_capital_total_pp", "rev_state_pp", "rev_local_prop_tax_pp", "debt_longterm_issued_pp")]
f6[, comp := fifelse(grepl("^between", term), "Persistent exposure (between districts)",
                     "Unusually hazardous years (within districts)")]
f6[, comp := factor(comp, levels = c("Persistent exposure (between districts)", "Unusually hazardous years (within districts)"))]
f6[, lab := factor(outcome_label, levels = rev(c("Capital outlay", "State revenue", "Property tax revenue", "Long-term debt issued")),
                   labels = rev(c("Capital outlay", "State revenue", "Property tax revenue", "Long-term debt issued")))]
f6[, `:=`(lo = estimate - ci_mult(estimate, se, p) * se, hi = estimate + ci_mult(estimate, se, p) * se)]
fwrite(f6[, .(outcome_label, comp, estimate, se, lo, hi, p, q, n_obs)], file.path(out_f6, "Figure6_data.csv"))
pd <- position_dodge(width = 0.55, reverse = TRUE)
p6 <- ggplot(f6, aes(x = estimate, y = lab, colour = comp, shape = comp)) +
  geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.4) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, linewidth = 0.7, orientation = "y", position = pd) +
  geom_point(size = 2.6, position = pd) +
  scale_colour_manual(values = c("#257de0", "#f47230"), name = NULL) +
  scale_shape_manual(values = c(16, 17), name = NULL) +
  scale_x_continuous(labels = function(x) ifelse(x < 0, paste0("-$", formatC(abs(x), format = "d", big.mark = ",")), paste0("$", formatC(x, format = "d", big.mark = ",")))) +
  labs(x = "Difference in finance per pupil per additional day with three or more hazards (2020 dollars)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", legend.justification = "left", panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = "grey15", size = 12),
        axis.title.x = element_text(colour = "grey25", size = 10.5), plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_f6, "Figure6_finance_persistent_annual.png"), p6, width = 8.5, height = 4.2, dpi = 300, bg = "white")
ggsave(file.path(out_f6, "Figure6_finance_persistent_annual.pdf"), p6, width = 8.5, height = 4.2, bg = "white")
