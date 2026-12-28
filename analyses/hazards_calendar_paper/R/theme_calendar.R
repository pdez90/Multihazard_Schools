# Shared look for every figure of the calendar paper: size, fonts, hazard colours, calendar shading, and the two
# panel functions of figure 1, so that the New York City and Rhode Island half can be drawn with the same code.
#   source("R/theme_calendar.R")
#   plot_months(d)   d: hazard, month (1-12), share (0-1)
#   plot_periods(d)  d: hazard, period (levels of PERIODS), share (0-1)
WIDTH_MM <- 180; DPI <- 400; FONT <- "Helvetica"; PT <- 7                     # body text 7 pt, panel letters 9 pt
pt <- function(x) x / .pt                                                      # points to ggplot text size
INK <- "#1A1A1A"; INK2 <- "#4D4D4D"
# Colour-blind check (Machado et al. 2009, OKLab distance x 100): smallest pair 12.7 normal, 10.1 protan, 10.7 deutan, 13.6 tritan.
HAZARD_COLOURS <- c("Extreme heat" = "#D9480F", "Wildfire smoke" = "#9A9A9A", "Heat with smoke" = "#7A1F5C",
                    "High ozone" = "#56B4E9", "Tropical storm" = "#1B8A5A", "Wildfire burn zone" = "#E0A800")
TIMING_COLOURS <- c("Whole school year" = "#1A1A1A", "Before spring tests" = "#0072B2", "After spring tests" = "#D55E00")
SUBJECT_SHAPES <- c(Reading = 21, Math = 23)
MONTHS <- c(7:12, 1:6); MONTH_LETTERS <- substr(month.name[MONTHS], 1, 1)      # school-year order, July to June
PERIODS <- c(before = "Before testing\nSeptember to March", testing = "Main testing months\nApril to May", june = "June", summer = "Summer\nJuly to August")
period_of <- function(m) factor(PERIODS[ifelse(m %in% 7:8, "summer", ifelse(m == 6, "june", ifelse(m %in% 4:5, "testing", "before")))], PERIODS)
# light shading: x positions are places in MONTHS
SHADE <- data.frame(from = c(.5, 2.5, 9.5), to = c(2.5, 9.5, 11.5), what = c("Summer", "Instruction before testing", "Main testing months"), fill = c("#F3EFE6", "#EAF1F7", "#FBE7DC"))
PERIOD_SHADE <- setNames(c("#EAF1F7", "#FBE7DC", "#FFFFFF", "#F3EFE6"), PERIODS)

theme_calendar <- function() theme_minimal(base_size = PT, base_family = FONT) + theme(
  text = element_text(colour = INK, size = PT), axis.text = element_text(colour = INK2, size = PT), axis.title = element_text(colour = INK, size = PT),
  strip.text = element_text(colour = INK, size = PT, face = "bold", hjust = 0, margin = margin(2, 0, 3, 0)), legend.text = element_text(size = PT), legend.title = element_text(size = PT),
  panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#E3E3E3", linewidth = .2),
  axis.ticks = element_blank(), plot.tag = element_text(size = 9, face = "bold", colour = INK), plot.margin = margin(2, 3, 2, 2), legend.key.height = unit(3, "mm"))

plot_months <- function(d, ymax = .42, hazards = names(HAZARD_COLOURS), ncol = 3) {
  d <- as.data.frame(d); d$hazard <- factor(d$hazard, hazards); d$x <- match(d$month, MONTHS)
  ggplot(d) + geom_rect(data = SHADE, aes(xmin = from, xmax = to, ymin = 0, ymax = Inf, fill = what), inherit.aes = FALSE) +
    geom_hline(yintercept = seq(0, .4, .1), colour = "#D9D9D9", linewidth = .2) +
    geom_col(aes(x, share, fill = hazard), width = .78, show.legend = FALSE) +
    facet_wrap(~hazard, ncol = ncol, axes = "all_x", axis.labels = "all_x") + scale_fill_manual(values = c(HAZARD_COLOURS, setNames(SHADE$fill, SHADE$what)), breaks = SHADE$what, name = NULL,
      guide = guide_legend(override.aes = list(colour = "#A6A6A6", linewidth = .2))) +
    scale_x_continuous(breaks = 1:12, labels = MONTH_LETTERS, limits = c(.5, 12.5), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, ymax), breaks = seq(0, .4, .1), labels = function(x) paste0(round(100 * x), "%"), expand = c(0, 0)) +
    labs(x = "Month, July to June", y = "Share of the hazard's yearly days") + theme_calendar() + theme(panel.grid = element_blank(), panel.spacing.x = unit(4, "mm"), panel.spacing.y = unit(2, "mm"),
      legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0), legend.key.width = unit(5, "mm"))
}
plot_periods <- function(d, xmax = .82, hazards = names(HAZARD_COLOURS)) {
  d <- as.data.frame(d); d$hazard <- factor(d$hazard, rev(hazards)); d$period <- factor(d$period, PERIODS); bg <- data.frame(period = factor(PERIODS, PERIODS))
  ggplot(d) + geom_rect(data = bg, aes(xmin = 0, xmax = Inf, ymin = -Inf, ymax = Inf), fill = PERIOD_SHADE[as.character(bg$period)], inherit.aes = FALSE) +
    geom_col(aes(share, hazard, fill = hazard), width = .68) + geom_vline(xintercept = 0, colour = INK2, linewidth = .25) +
    geom_text(aes(share + .02, hazard, label = sprintf("%.0f%%", 100 * share)), hjust = 0, size = pt(PT), colour = INK, family = FONT) +
    facet_wrap(~period, nrow = 1) + scale_fill_manual(values = HAZARD_COLOURS, guide = "none") + scale_x_continuous(limits = c(0, xmax), breaks = NULL, expand = c(0, 0)) +
    labs(x = "Share of the hazard's yearly days", y = NULL) + theme_calendar() + theme(panel.grid = element_blank(), axis.text.y = element_text(colour = INK), strip.text = element_text(vjust = 1), panel.spacing.x = unit(3, "mm"))
}
# PNG at 400 dpi, PDF with embedded fonts, and the ggplot object, all under one name
save_figure <- function(p, name, height_mm) {
  f <- function(e) file.path(FIG, paste0(name, ".", e))
  ggsave(f("png"), p, width = WIDTH_MM, height = height_mm, units = "mm", dpi = DPI, bg = "white", device = ragg::agg_png)
  ggsave(f("pdf"), p, width = WIDTH_MM, height = height_mm, units = "mm", bg = "white", device = cairo_pdf); saveRDS(p, f("rds"))
}
