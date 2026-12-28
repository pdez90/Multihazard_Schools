# 15m: school calendar figure for the main text
#
# Panel A: average hazard days per district-year over the calendar year and over September-May.
# Panel B: disparities per 10 percentage points of Hispanic and Black enrollment (state-by-year
# fixed effects and log population density, 95% intervals from district-clustered errors) over
# the same two windows. Reads the outputs of R/15g.
#
# Output: output/revision/school_year_windows/Figure_school_calendar.png and Figure_school_calendar_data.csv
# Run from the repository root:  Rscript R/15m_school_calendar_figure.R

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })
dir_w <- file.path(OUTPUT_DIR, "revision", "school_year_windows")
win_lab <- c(calendar = "Calendar year", sep_may = "September-May")
haz <- c(days_heat = "Heat", days_ozone = "Ozone", days_smoke = "Smoke", days_2plus = "2+ hazards")
haz_race <- c("Heat" = "Heat", "Ozone >=70 ppb" = "Ozone", "Smoke >0 ug/m3" = "Smoke", "At least 2 hazards" = "2+ hazards")

m <- fread(file.path(dir_w, "window_means.csv"))[window %in% names(win_lab)]
a <- melt(m, id.vars = "window", measure.vars = names(haz), variable.name = "hazard", value.name = "days")
a[, `:=`(hazard = factor(haz[as.character(hazard)], levels = haz), window = factor(win_lab[window], levels = win_lab))]

r <- fread(file.path(dir_w, "window_race.csv"))
r <- unique(r[window %in% names(win_lab) & outcome %in% names(haz_race) & term %in% c("race_hispanic", "race_black")])
r[, `:=`(hazard = factor(haz_race[outcome], levels = haz), window = factor(win_lab[window], levels = win_lab),
         group = factor(fifelse(term == "race_hispanic", "Hispanic share", "Black share"), levels = c("Hispanic share", "Black share")))]

cols <- c("Calendar year" = "#1f4e79", "September-May" = "#c55a11")
pa <- ggplot(a, aes(hazard, days, fill = window)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = ifelse(days >= 10, sprintf("%.1f", days), sprintf("%.2f", days))),
            position = position_dodge(width = 0.75), vjust = -0.3, size = 2.7) +
  facet_wrap(~hazard, scales = "free", nrow = 1) +
  scale_fill_manual(values = cols, name = NULL) + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = NULL, y = "Days per district-year", title = "A. Average hazard days") +
  theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
                                  axis.text.x = element_blank(), axis.ticks.x = element_blank(),
                                  strip.background = element_rect(fill = "grey95"), legend.position = "bottom")
pb <- ggplot(r, aes(estimate_per10, group, colour = window)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = estimate_per10 - ci_mult(estimate_per10, se_per10, p) * se_per10, xmax = estimate_per10 + ci_mult(estimate_per10, se_per10, p) * se_per10),
                width = 0, orientation = "y", position = position_dodge(width = 0.5)) +
  geom_point(size = 1.8, position = position_dodge(width = 0.5)) +
  facet_wrap(~hazard, scales = "free_x", nrow = 1) +
  scale_colour_manual(values = cols, name = NULL) +
  labs(x = "Additional days per 10 percentage points of enrollment share", y = NULL,
       title = "B. Disparities by Hispanic and Black enrollment share") +
  theme_bw(base_size = 9) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "grey95"),
                                  legend.position = "none")
ggsave(file.path(dir_w, "Figure_school_calendar.png"), pa / pb + plot_layout(heights = c(1, 1)),
       width = 7.5, height = 6, dpi = 300, bg = "white")
fwrite(rbind(a[, .(panel = "A", hazard, window, group = NA_character_, value = days, se = NA_real_)],
             r[, .(panel = "B", hazard, window, group, value = estimate_per10, se = se_per10)]),
       file.path(dir_w, "Figure_school_calendar_data.csv"))
message("Wrote Figure_school_calendar.png")
