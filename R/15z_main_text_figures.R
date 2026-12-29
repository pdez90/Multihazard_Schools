# 15z: main-text Figures 2, 3 and 4, combined from the results of other steps. Nothing is estimated here.
#
# Figure 2  A. Mean annual days with 2+ and 3+ hazards, by year (step 11).
#           B. Mean hazard days per district-year over the calendar year, August-June and September-May (15q, 15t).
# Figure 3  Hispanic and Black disparities per 10 percentage points of enrollment share, main model and with county fixed effects (15h).
# SI figure  Disparities for all four groups, main model (step 12, 15h).
# Figure 4  A. Disparities per 10 percentage points by school calendar window (15q, 15t).
#           B. The same disparities as a percentage of the window's mean days (15q, 15t).
# All model intervals are 95% intervals from the t distribution behind the p value (ci_mult in R/00_config.R), except
# Figure 4B, which uses the state cluster bootstrap.
#
# Outputs in output/revision/main_text_figures/, as png and pdf.
# Run after R/11, R/15h and R/15t:  Rscript R/15z_main_text_figures.R

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
rev_dir <- file.path(OUTPUT_DIR, "revision")
out_dir <- file.path(rev_dir, "main_text_figures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
desc_dir <- file.path(RESULTS_FINAL_DIR, "updated_results_exposure_trends")

WIN <- c("Calendar year" = "#1f4e79", "August-June" = "#7f9fbf", "September-May" = "#c55a11")
HAZ <- c("Heat", "Ozone", "Smoke", "2+ hazards")
th <- theme_bw(base_size = 9) +
  theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"), plot.title = element_text(face = "bold", size = 10))
zero <- geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50")
save_fig <- function(p, name, width, height) for (e in c("png", "pdf"))
  ggsave(file.path(out_dir, paste0(name, ".", e)), p, width = width, height = height, dpi = 300, bg = "white")

# ---------------- Figure 2 ----------------
by_year <- fread(file.path(desc_dir, "Figure_2_panel_b_data.csv"))
by_year[, hazards := factor(sub("At least ([23]) hazards", "\\1+ hazards", exposure), levels = c("2+ hazards", "3+ hazards"))]
stopifnot(!anyNA(by_year$hazards), by_year[, .N, by = hazards]$N == length(ANALYSIS_YEARS))
cal <- fread(file.path(rev_dir, "calendar_windows", "Figure5_school_calendar_data.csv"))
cal[, window := factor(window, levels = names(WIN))]
means <- cal[panel == "A"][, hazard := factor(hazard, levels = HAZ)]
f2a <- ggplot(by_year, aes(year, mean_district_days, colour = hazards, shape = hazards)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.8) +
  scale_colour_manual(values = c("2+ hazards" = "black", "3+ hazards" = "#cc0000"), name = NULL) +
  scale_shape_manual(values = c("2+ hazards" = 16, "3+ hazards" = 17), name = NULL) +
  scale_x_continuous(breaks = seq(min(ANALYSIS_YEARS), max(ANALYSIS_YEARS), 2)) + expand_limits(y = 0) +
  labs(x = NULL, y = "Mean days per district-year", title = "A. Days with overlapping hazards") + th + theme(legend.position = "bottom")
f2b <- ggplot(means, aes(window, value, fill = window)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = ifelse(value >= 10, sprintf("%.1f", value), sprintf("%.2f", value))), vjust = -0.3, size = 2.5) +
  facet_wrap(~hazard, scales = "free_y", nrow = 2) +
  scale_fill_manual(values = WIN, name = NULL) + scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = NULL, y = "Mean days per district-year", title = "B. Hazard days by school calendar window") +
  th + theme(panel.grid.major.x = element_blank(), axis.text.x = element_blank(), axis.ticks.x = element_blank(), legend.position = "bottom")
save_fig(f2a + f2b, "Figure2_burden_and_timing", 8.5, 4.4)

# ---------------- Figure 3 ----------------
d3 <- fread(file.path(rev_dir, "disparity_widening", "Figure3_data.csv"))[panel == "A"]
out_lab <- c("Heat days", "Ozone days", "Smoke days", "Days with 2+ hazards", "Days with 3+ hazards")
grp <- c("Hispanic", "Black", "Asian", "AIAN")
d3[, `:=`(outcome = factor(outcome, levels = out_lab), group = factor(group, levels = rev(grp)), k = ci_mult(est, s, p))]
att <- fread(file.path(rev_dir, "disparity_widening", "geographic_attenuation.csv"))
from <- c("Heat", "Ozone >=70 ppb", "Smoke >0 ug/m3", "At least 2 hazards", "At least 3 hazards")
att[, `:=`(outcome = factor(out_lab[match(outcome, from)], levels = rev(out_lab)), k = ci_mult(estimate, se, p),
           race = factor(paste(race, "share"), levels = c("Hispanic share", "Black share")),
           model = factor(fifelse(grepl("^Within", model), "With county fixed effects", "Main model"), levels = c("Main model", "With county fixed effects")))]
stopifnot(!anyNA(d3$outcome), !anyNA(d3$group), !anyNA(att$outcome), !anyNA(att$race), att[, .N, by = model]$N == 10)
p_all <- ggplot(d3, aes(est, group)) + zero +
  geom_errorbar(aes(xmin = est - k * s, xmax = est + k * s), width = 0, orientation = "y") + geom_point(size = 1.6) +
  facet_wrap(~outcome, scales = "free_x", nrow = 1) +
  labs(x = "Difference in annual days per 10-point higher share", y = NULL) + th
p_cty <- ggplot(att, aes(estimate_per10, outcome, colour = model, shape = model)) + zero +
  geom_errorbar(aes(xmin = estimate_per10 - k * se_per10, xmax = estimate_per10 + k * se_per10), width = 0, orientation = "y",
                position = position_dodge(width = 0.6, reverse = TRUE)) +
  geom_point(size = 1.8, position = position_dodge(width = 0.6, reverse = TRUE)) +
  facet_wrap(~race, nrow = 1, scales = "free_y") +
  scale_colour_manual(values = c("#1f4e79", "#c55a11"), name = NULL) + scale_shape_manual(values = c(16, 17), name = NULL) +
  labs(x = "Difference in annual days per 10-point higher share", y = NULL) +
  th + theme(legend.position = "bottom")
save_fig(p_cty, "Figure3_unequal_exposure", 8, 3.6)
save_fig(p_all, "Figure_SI_disparities_all_groups", 10, 2.8)

# ---------------- Figure 4 ----------------
b <- cal[panel == "B"][, `:=`(hazard = factor(hazard, levels = HAZ), group = factor(group, levels = c("Black share", "Hispanic share")))]
r <- cal[panel == "C"][, group := factor(group, levels = rev(c("Hispanic share, heat", "Hispanic share, 2+ hazards", "Black share, smoke")))]
stopifnot(!anyNA(b$group), !anyNA(r$group), !anyNA(cal$window))
pts <- function(p) p + zero +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, orientation = "y", position = position_dodge(width = 0.6, reverse = TRUE)) +
  geom_point(size = 1.6, position = position_dodge(width = 0.6, reverse = TRUE)) + scale_colour_manual(values = WIN, name = NULL) + th
f4a <- pts(ggplot(b, aes(value, group, colour = window))) + facet_wrap(~hazard, scales = "free_x", nrow = 1) +
  labs(x = "Additional days per 10-point higher share", y = NULL, title = "A. Absolute disparities")
f4b <- pts(ggplot(r, aes(value, group, colour = window))) +
  labs(x = "Disparity as a percentage of the window's mean days, per 10-point higher share", y = NULL, title = "B. Disparities relative to mean exposure")
save_fig(f4a / f4b + plot_layout(heights = c(1, 1), guides = "collect") & theme(legend.position = "bottom"),
         "Figure4_school_calendar_disparities", 7.5, 5)
message("15z done. Figures in ", out_dir)
