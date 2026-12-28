# 07_figure.R -- hazards and absence in schools with and without adequate cooling
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R")); suppressMessages(library(ggplot2))
t <- fread(file.path(OUT_DIR, "Table2_by_cooling_and_ducted_air.csv"))[modifier == "nocool" & term != "difference" & hazard %in% c("heat90", "pm15", "smoke5", "oz70")]
t[, out := factor(fifelse(grepl("^Absence", outcome), "Absence rate", fifelse(grepl("^Chronic", outcome), "Chronic absenteeism", "Test scores")), c("Absence rate", "Chronic absenteeism", "Test scores"))]
t <- t[out != "Test scores"]
t[, haz := factor(hazard, c("oz70", "smoke5", "pm15", "heat90"), c("Ozone 70+ ppb\n(per day)", "Wildfire smoke 5+ µg/m³\n(per 5 days)", "PM2.5 above 15 µg/m³\n(per 5 days)", "Heat 90+ °F\n(per 5 days)"))]
t[, grp := factor(term, c("feature present", "feature absent"), c("Little or no cooling", "Cooled"))]
# Shows: Hazard days and absence by school cooling: dot-and-interval plot, change in percentage points across, four hazards down, cooled schools and schools with little or no cooling. Every interval includes zero.
# Methods:
# 1. Colorado schools, 2023-24 to 2025-26, each compared with itself across years.
# 2. Linear models with school and year fixed effects, one hazard at a time, each hazard interacted with cooling.
# 3. Little or no cooling means under $2 of cooling equipment per square foot, or on Denver's published no-AC list.
# 4. Points are estimates and bars are 95% confidence intervals clustered by district.
g <- ggplot(t, aes(est, haz, colour = grp, shape = grp)) + geom_vline(xintercept = 0, colour = "grey60", linewidth = .4) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0, linewidth = .7, position = position_dodge(width = .5)) + geom_point(size = 2.4, position = position_dodge(width = .5)) +
  facet_wrap(~out, scales = "free_x") + scale_colour_manual(values = c("#B5471B", "#1F5A8A"), breaks = c("Cooled", "Little or no cooling"), limits = c("Little or no cooling", "Cooled")) + scale_shape_manual(values = c(17, 16), breaks = c("Cooled", "Little or no cooling"), limits = c("Little or no cooling", "Cooled")) +
  scale_x_continuous(n.breaks = 6, expand = expansion(.06)) + labs(x = "Change in the outcome, percentage points (95% CI)", y = NULL, colour = NULL, shape = NULL) +
  theme_classic(base_size = 10) + theme(legend.position = "bottom", strip.background = element_blank(), strip.text = element_text(hjust = 0, size = 10), axis.text = element_text(colour = "black", size = 9), axis.ticks.y = element_blank(), panel.spacing = unit(18, "pt"), panel.grid.major.x = element_line(colour = "grey92"))
ggsave(file.path(OUT_DIR, "Figure_hazards_by_cooling.png"), g, width = 7.2, height = 3.9, dpi = 300, bg = "white")
