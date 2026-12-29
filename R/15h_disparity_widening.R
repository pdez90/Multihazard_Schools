# ============================================================
# 15h_disparity_widening.R
# Did the gaps between districts serving different students widen, and how much of each gap
# survives within counties?
#
#   1. Share-by-year interaction models. The paper's original model (as in R/12) interacts each
#      enrollment share with a linear year term and uses state fixed effects. Here it sits beside
#      the same model with log population density added, and one with state-by-year fixed effects
#      and log density, as in the main disparity models, so year shocks that hit whole states cannot
#      drive the interaction. The last two have the same controls and differ only in fixed effects.
#   2. Year-by-year disparity coefficients: each share interacted with every year, with
#      state-by-year fixed effects and log density. A plot shows whether a widening gap grows
#      steadily or jumps in a few years.
#   3. Geographic attenuation: key disparity estimates in the main model and with county
#      fixed effects added (from R/15 section F), as a figure for the main text.
#
# Estimates are reported per 10-percentage-point increase in a share (the full-scale value,
# for a share of 1.0, is ten times larger). The reference is all remaining students, most of
# them non-Hispanic White.
#
# Outputs, in output/revision/disparity_widening/:
#   widening_models.csv            linear share x year interactions under the three specifications
#   year_by_year_coefficients.csv  share coefficients for each year
#   Figure_year_by_year_disparities.png
#   geographic_attenuation.csv     main and within-county estimates
#   Figure_geographic_attenuation.png
#   Figure3_race_disparities_per10.png main-text Figure 3 (main model and widening, per 10 points)
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
  library(ggplot2)
})
setDTthreads(4)
setFixest_notes(FALSE)
out_dir <- file.path(OUTPUT_DIR, "revision", "disparity_widening")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}
CONUS_FIPS <- c("01","04","05","06","08","09","10","11","12","13","16","17","18","19","20","21","22","23","24","25",
                "26","27","28","29","30","31","32","33","34","35","36","37","38","39","40","41","42","44","45","46",
                "47","48","49","50","51","53","54","55","56")
RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")
RACE_LAB <- c(race_hispanic = "Hispanic", race_black = "Black", race_asian = "Asian", race_aian = "AIAN")
OUT <- c("Heat" = "days_heat_eh_paper", "Ozone >=70 ppb" = "days_ozone_ge140_ugm3", "Smoke >0 ug/m3" = "days_smoke_gt0",
         "Tropical storm" = "days_tc_storm_or_hurricane", "Wildfire burn" = "days_wildfire_burn_any",
         "At least 2 hazards" = "primary_days_atleast_2_hazards", "At least 3 hazards" = "primary_days_atleast_3_hazards")

d <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
  columns = c("join_id", "year", unname(OUT), "log_pop_density", paste0("pct_", c("hispanic", "black", "asian", "aian")))))
d[, join_id := std_join_id(join_id)]
d <- d[year %in% ANALYSIS_YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS]
d[, `:=`(st = substr(join_id, 1, 2), log_pop_density_plus1 = as.numeric(log_pop_density), year_centered = year - ANALYSIS_START)]
d[, state_year := paste0(st, "_", year)]
for (r in c("hispanic", "black", "asian", "aian")) {
  v <- as.numeric(d[[paste0("pct_", r)]]); if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
  d[, (paste0("race_", r)) := v]
}

tidy <- function(m, pat) {
  if (is.null(m)) return(NULL)
  ct <- as.data.table(coeftable(m), keep.rownames = "term"); setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[grepl(pat, term)][, n_obs := nobs(m)][]
}
fit <- function(f) tryCatch(feols(f, data = d, cluster = NAT_CL, warn = FALSE), error = model_failed)

# ---------------- 1. Linear widening, three specifications ----------------
wid <- rbindlist(lapply(names(OUT), function(lbl) {
  y <- OUT[[lbl]]
  a <- tidy(fit(as.formula(paste0(y, " ~ ", paste(paste0(RACE, " * year_centered"), collapse = " + "), " | st"))), "race_[a-z]+:year_centered|year_centered:race_")
  b <- tidy(fit(as.formula(paste0(y, " ~ ", paste(c(RACE, paste0(RACE, ":year_centered"), "log_pop_density_plus1"), collapse = " + "),
                                  " | state_year"))), "race_[a-z]+:year_centered|year_centered:race_")
  s <- tidy(fit(as.formula(paste0(y, " ~ ", paste(c(paste0(RACE, " * year_centered"), "log_pop_density_plus1"), collapse = " + "), " | st"))),
            "race_[a-z]+:year_centered|year_centered:race_")
  rbind(if (!is.null(s)) s[, spec := "State FE + log density"], if (!is.null(a)) a[, spec := "State FE (original)"], if (!is.null(b)) b[, spec := "State-by-year FE + log density"])[, outcome := lbl]
}))
wid[, race := RACE_LAB[sub(".*(race_[a-z]+).*", "\\1", term)]]
wid[, q_bh := p.adjust(p, "BH"), by = spec]
wid[, `:=`(estimate_per10 = estimate / 10, se_per10 = se / 10)]
fwrite(wid, file.path(out_dir, "widening_models.csv"))

# ---------------- 2. Year-by-year coefficients ----------------
yby <- rbindlist(lapply(names(OUT), function(lbl) {
  y <- OUT[[lbl]]
  f <- as.formula(paste0(y, " ~ ", paste(paste0("i(year, ", RACE, ")"), collapse = " + "), " + log_pop_density_plus1 | state_year"))
  t <- tidy(fit(f), "^year::")
  if (is.null(t)) return(NULL)
  t[, `:=`(outcome = lbl, year = as.integer(sub("^year::([0-9]+):.*", "\\1", term)), race = RACE_LAB[sub("^year::[0-9]+:", "", term)])]
  t
}))
yby[, `:=`(estimate_per10 = estimate / 10, se_per10 = se / 10)]
fwrite(yby, file.path(out_dir, "year_by_year_coefficients.csv"))
# Linear trend through the yearly coefficients and the share of the 2010-to-end change that the
# two largest single-year jumps account for, as a rough check on whether widening is gradual
steps <- yby[order(outcome, race, year), .(year = year[-1], step = diff(estimate_per10)), by = .(outcome, race)]
steps_sum <- steps[, .(total_change = sum(step), largest_two_steps = sum(sort(abs(step), decreasing = TRUE)[1:2]),
                       years_of_largest = paste(year[order(-abs(step))][1:2], collapse = ", ")), by = .(outcome, race)]
fwrite(steps_sum, file.path(out_dir, "year_by_year_steps.csv"))

show <- rbind(
  data.table(outcome = "Heat", race = "Hispanic"), data.table(outcome = "Ozone >=70 ppb", race = "Hispanic"),
  data.table(outcome = "Smoke >0 ug/m3", race = "Black"), data.table(outcome = "At least 2 hazards", race = "Hispanic"),
  data.table(outcome = "At least 2 hazards", race = "Black"), data.table(outcome = "At least 3 hazards", race = "Hispanic"))
pd <- merge(yby, show, by = c("outcome", "race"))
pd[, panel := paste0(race, " share: ", sub(" >=70 ppb", " days", sub(" >0 ug/m3", " days", sub("^Heat$", "Heat days", outcome))))]
pd[, panel := factor(panel, levels = unique(pd[order(match(paste(outcome, race), paste(show$outcome, show$race)))]$panel))]
p <- ggplot(pd, aes(year, estimate_per10)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_errorbar(aes(ymin = estimate_per10 - ci_mult(estimate, se, p) * se_per10, ymax = estimate_per10 + ci_mult(estimate, se, p) * se_per10), width = 0, colour = "grey40") +
  geom_point(size = 1.6, colour = "#1f4e79") + geom_line(colour = "#1f4e79", linewidth = 0.4) +
  facet_wrap(~panel, scales = "free_y", ncol = 3) +
  scale_x_continuous(breaks = seq(2010, 2023, 2)) +
  labs(x = NULL, y = "Additional days per year per 10-point higher share") +
  theme_bw(base_size = 10) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"))
ggsave(file.path(out_dir, "Figure_year_by_year_disparities.png"), p, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---------------- 3. Geographic attenuation (main vs within county) ----------------
efg <- fread(file.path(OUTPUT_DIR, "revision", "EFG_race_model_robustness_long.csv"))
ga <- efg[spec %in% c("Main: state-year FE + log(pop density)", "F: county FE + state-year FE") & term %in% c("race_hispanic", "race_black")]
ga[, `:=`(race = RACE_LAB[term], estimate_per10 = estimate / 10, se_per10 = se / 10,
          model = fifelse(grepl("^Main", spec), "Main model (state-by-year FE)", "Within county (adds county FE)"))]
key <- rbind(data.table(outcome = c("Heat", "Ozone >=70 ppb", "At least 2 hazards", "At least 3 hazards", "Smoke >0 ug/m3"), race = "Hispanic"),
             data.table(outcome = c("Heat", "Ozone >=70 ppb", "At least 2 hazards", "At least 3 hazards", "Smoke >0 ug/m3"), race = "Black"))
ga <- merge(ga, key, by = c("outcome", "race"))
fwrite(ga[, .(outcome, race, model, estimate, se, p, estimate_per10, se_per10, n_obs)][order(race, outcome, model)],
       file.path(out_dir, "geographic_attenuation.csv"))
lab_out <- c("Heat" = "Heat days", "Ozone >=70 ppb" = "Ozone days", "Smoke >0 ug/m3" = "Smoke days",
             "At least 2 hazards" = "Days with 2+ hazards", "At least 3 hazards" = "Days with 3+ hazards")
ga[, row := factor(paste0(race, " share, ", lab_out[outcome]),
                   levels = rev(paste0(key$race, " share, ", lab_out[key$outcome])))]
p2 <- ggplot(ga, aes(estimate_per10, row, colour = model, shape = model)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_errorbar(aes(xmin = estimate_per10 - ci_mult(estimate, se, p) * se_per10, xmax = estimate_per10 + ci_mult(estimate, se, p) * se_per10), width = 0, orientation = "y",
                 position = position_dodge(width = 0.6)) +
  geom_point(size = 2.2, position = position_dodge(width = 0.6)) +
  scale_colour_manual(values = c("#1f4e79", "#c55a11")) +
  labs(x = "Additional days per year per 10-point higher share", y = NULL, colour = NULL, shape = NULL) +
  theme_bw(base_size = 10) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave(file.path(out_dir, "Figure_geographic_attenuation.png"), p2, width = 7, height = 4.6, dpi = 300, bg = "white")


# ---------------- 4. Main-text Figure 3, per 10 percentage points ----------------
# Panel A: main disparity model (from R/12). Panel B: widening with state-by-year FE (section 1).
race_file <- file.path(RESULTS_DIR, paste0("race_disparity_outputs_", WINDOW_TAG, "_CONUS_DC_UPDATED"), "tables",
                       "race_disparity_regression_results_all_models.csv")
main <- fread(race_file)[model_name == "state_year_fe_popdens" & term %in% RACE, .(outcome, term, estimate, se = std_error, p = p_value)]
f3_out <- c("Heat", "Ozone >=70 ppb", "Smoke >0 ug/m3", "At least 2 hazards", "At least 3 hazards")
f3_lab <- c("Heat days", "Ozone days", "Smoke days", "Days with 2+ hazards", "Days with 3+ hazards")
pa <- main[outcome %in% f3_out][, `:=`(panel = "A", est = estimate / 10, s = se / 10)]
pb <- wid[spec == "State-by-year FE + log density" & outcome %in% f3_out,
          .(outcome, term = sub(".*(race_[a-z]+).*", "\\1", term), est = estimate / 10, s = se / 10, p)][, panel := "B"]
f3 <- rbind(pa[, .(panel, outcome, term, est, s, p)], pb[, .(panel, outcome, term, est, s, p)])
f3[, `:=`(outcome = factor(f3_lab[match(outcome, f3_out)], levels = f3_lab),
          group = factor(RACE_LAB[term], levels = rev(c("Hispanic", "Black", "Asian", "AIAN"))))]
mkp <- function(pn, xl) ggplot(f3[panel == pn], aes(est, group)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = est - ci_mult(est, s, p) * s, xmax = est + ci_mult(est, s, p) * s), width = 0, orientation = "y") +
  geom_point(size = 1.8) + facet_wrap(~outcome, scales = "free_x", nrow = 1) +
  labs(x = xl, y = NULL) + theme_bw(base_size = 9) +
  theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"))
fa <- mkp("A", "Difference in annual days per 10-point higher share") + ggtitle("A. Disparities in annual exposure")
fb <- mkp("B", "Change in the difference per year, per 10-point higher share") + ggtitle("B. Change in disparities over time")
ggsave(file.path(out_dir, "Figure3_race_disparities_per10.png"), patchwork::wrap_plots(fa, fb, ncol = 1),
       width = 10, height = 5.6, dpi = 300, bg = "white")
fwrite(f3, file.path(out_dir, "Figure3_data.csv"))
# Panel B on its own, for the Supporting Information
ggsave(file.path(out_dir, "Figure_SI_change_in_disparities.png"), fb + ggtitle(NULL), width = 10, height = 2.8, dpi = 300, bg = "white")

options(width = 200)
print(dcast(wid[race %in% c("Hispanic", "Black")], outcome + race ~ spec, value.var = c("estimate_per10", "q_bh")), digits = 3)
print(steps_sum[race %in% c("Hispanic", "Black")], digits = 3)
print(ga[, .(outcome, race, model, estimate_per10 = round(estimate_per10, 3), p = signif(p, 2))])
message("15h_disparity_widening.R done. Outputs in ", out_dir)
