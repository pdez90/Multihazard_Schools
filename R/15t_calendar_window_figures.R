# 15t: school calendar figures, from the outputs of R/15q
#
# Figure 5 (main text)
#   A. Mean hazard days per district-year over the calendar year, August-June and September-May.
#   B. Disparities per 10 percentage points of Hispanic and Black enrollment share in the same windows
#      (state-by-year fixed effects and log population density, 95% intervals from state-clustered errors).
#   C. The same disparities relative to mean exposure (percent of the window's mean days per 10 points),
#      for Hispanic heat, Hispanic multi-hazard and Black smoke days, with state cluster bootstrap intervals.
# Figure S21 (Supporting Information)
#   Share of the calendar-year disparity and of the calendar-year mean days that each window and each
#   summer month keeps, for the same three disparities, with state cluster bootstrap intervals.
#
# Outputs in output/revision/calendar_windows/: Figure5_school_calendar.png, FigureS21_calendar_windows.png
# and the data behind each figure.
# Run from the repository root:  Rscript R/15t_calendar_window_figures.R

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
dir_w <- file.path(OUTPUT_DIR, "revision", "calendar_windows")
win3 <- c(calendar = "Calendar year", aug_jun = "August-June", sep_may = "September-May")
cols <- c("Calendar year" = "#1f4e79", "August-June" = "#7f9fbf", "September-May" = "#c55a11")
haz <- c(days_heat = "Heat", days_ozone = "Ozone", days_smoke = "Smoke", days_2plus = "2+ hazards")
haz_race <- c("Heat" = "Heat", "Ozone >=70 ppb" = "Ozone", "Smoke >0 ug/m3" = "Smoke", "At least 2 hazards" = "2+ hazards")
key_lab <- c("Heat|race_hispanic" = "Hispanic share, heat", "At least 2 hazards|race_hispanic" = "Hispanic share, 2+ hazards",
             "Smoke >0 ug/m3|race_black" = "Black share, smoke")
th <- theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"))

# ---------------- Figure 5 ----------------
m <- fread(file.path(dir_w, "cw_means.csv"))[window %in% names(win3)]
a <- melt(m, id.vars = "window", measure.vars = names(haz), variable.name = "hazard", value.name = "days")
a[, `:=`(hazard = factor(haz[as.character(hazard)], levels = haz), window = factor(win3[window], levels = win3))]
r <- fread(file.path(dir_w, "cw_race.csv"))[window %in% names(win3) & outcome %in% names(haz_race) & term %in% c("race_hispanic", "race_black")]
r[, `:=`(hazard = factor(haz_race[outcome], levels = haz), window = factor(win3[window], levels = win3),
         group = factor(fifelse(term == "race_hispanic", "Hispanic share", "Black share"), levels = c("Black share", "Hispanic share")))]
b <- fread(file.path(dir_w, "cw_boot.csv"))[window %in% names(win3)]
b[, `:=`(key = factor(key_lab[paste(outcome, term, sep = "|")], levels = rev(key_lab)), window = factor(win3[window], levels = win3))]

pa <- ggplot(a, aes(window, days, fill = window)) +
  geom_col(width = 0.75) +
  geom_text(aes(label = ifelse(days >= 10, sprintf("%.1f", days), sprintf("%.2f", days))), vjust = -0.3, size = 2.6) +
  facet_wrap(~hazard, scales = "free_y", nrow = 1) +
  scale_fill_manual(values = cols, name = NULL) + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Days per district-year", title = "A. Average hazard days") +
  th + theme(panel.grid.major.x = element_blank(), axis.text.x = element_blank(), axis.ticks.x = element_blank(), legend.position = "bottom")
pb <- ggplot(r, aes(estimate_per10, group, colour = window)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = lo_per10, xmax = hi_per10), width = 0, orientation = "y", position = position_dodge(width = 0.6)) +
  geom_point(size = 1.6, position = position_dodge(width = 0.6)) +
  facet_wrap(~hazard, scales = "free_x", nrow = 1) +
  scale_colour_manual(values = cols, name = NULL) +
  labs(x = "Additional days per 10 percentage points of enrollment share", y = NULL,
       title = "B. Absolute disparities") + th + theme(legend.position = "none")
pc <- ggplot(b, aes(100 * rel10, key, colour = window)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = 100 * rel_lo, xmax = 100 * rel_hi), width = 0, orientation = "y", position = position_dodge(width = 0.6)) +
  geom_point(size = 1.6, position = position_dodge(width = 0.6)) +
  scale_colour_manual(values = cols, name = NULL) +
  labs(x = "Disparity as a percentage of the window's mean days, per 10 percentage points", y = NULL,
       title = "C. Disparities relative to mean exposure") + th + theme(legend.position = "none")
ggsave(file.path(dir_w, "Figure5_school_calendar.png"), pa / pb / pc + plot_layout(heights = c(1, 1, 0.8)),
       width = 7.5, height = 8, dpi = 300, bg = "white")
fwrite(rbind(a[, .(panel = "A", hazard, window, group = NA_character_, value = days, lo = NA_real_, hi = NA_real_)],
             r[, .(panel = "B", hazard, window, group, value = estimate_per10, lo = lo_per10, hi = hi_per10)],
             b[, .(panel = "C", hazard = NA_character_, window, group = key, value = 100 * rel10, lo = 100 * rel_lo, hi = 100 * rel_hi)]),
       file.path(dir_w, "Figure5_school_calendar_data.csv"))

# ---------------- Figure S21 ----------------
wl <- c(calendar = "Calendar year", aug_jun = "Aug-Jun", aug15_jun15 = "Aug 15-Jun 15", aug_may = "Aug-May", sep_jun = "Sep-Jun",
        aug15_may31 = "Aug 15-May 31", sep1_jun15 = "Sep-Jun 15", sep_may = "Sep-May", jun = "June", jul = "July", aug = "August")
s <- fread(file.path(dir_w, "cw_boot.csv"))[window %in% names(wl) & window != "calendar"]
s[, `:=`(key = factor(key_lab[paste(outcome, term, sep = "|")], levels = key_lab), window = factor(wl[window], levels = rev(wl)))]
s2 <- rbind(s[, .(key, window, what = "Disparity", v = kept, lo = kept_lo, hi = kept_hi)],
            s[, .(key, window, what = "Mean days", v = mean_kept, lo = mean_kept_lo, hi = mean_kept_hi)])
ps <- ggplot(s2, aes(100 * v, window, colour = what)) +
  geom_vline(xintercept = c(0, 100), linetype = "dashed", colour = "grey60") +
  geom_errorbar(aes(xmin = 100 * lo, xmax = 100 * hi), width = 0, orientation = "y", position = position_dodge(width = 0.6)) +
  geom_point(size = 1.5, position = position_dodge(width = 0.6)) +
  facet_wrap(~key, nrow = 1) + coord_cartesian(xlim = c(-60, 200)) +
  scale_colour_manual(values = c("Disparity" = "#1f4e79", "Mean days" = "#c55a11"), name = NULL) +
  labs(x = "Percentage of the calendar-year value", y = NULL) + th + theme(legend.position = "bottom")
ggsave(file.path(dir_w, "FigureS21_calendar_windows.png"), ps, width = 7.5, height = 4.2, dpi = 300, bg = "white")
fwrite(s2, file.path(dir_w, "FigureS21_calendar_windows_data.csv"))
message("15t done")
