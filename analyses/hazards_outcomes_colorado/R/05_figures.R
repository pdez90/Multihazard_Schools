# ============================================================
# 05_figures.R -- figure of the cooling effect-modification results (main specification).
#
# For each outcome and hazard: the estimated change in the outcome per reporting unit of
# hazard days (10 days, or 1 day for rare hazards) at schools with little or no cooling and at
# the other (cooled) schools, with 95% confidence intervals. Colour and marker shape
# both mark the group, so the figure reads in greyscale. The numbers are in
# output/Table_CO_cooling_modification.csv.
# ============================================================
source(file.path(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"), "R", "00_config.R"))
suppressPackageStartupMessages(library(ggplot2))

res <- fread(file.path(OUT_DIR, "Table_CO_school_hazard_models_long.csv"))
d <- res[spec == "main" & family == "modifier" & modifier == "Little or no cooling" & term != "difference (with - without)"]
d[, group := fifelse(term == "with feature", "Little or no cooling", "Cooled")]
d[, exposure_label := fifelse(grepl("^mixture", exposure), "All hazards up one quartile (mixture)",
                              paste0(HAZARD_LABELS[exposure], fifelse(PER_DAYS[exposure] == 1, " (per day)", paste0(" (per ", PER_DAYS[exposure], " days)"))))]
d[, exposure_label := factor(exposure_label, levels = rev(unique(exposure_label)))]
d[, outcome_label := factor(outcome_label, levels = unique(outcome_label))]

p <- ggplot(d, aes(x = estimate, y = exposure_label, colour = group, shape = group)) +
  geom_vline(xintercept = 0, colour = "#9c9c9c", linewidth = 0.4) +
  geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = 0, orientation = "y", linewidth = 0.6, position = position_dodge(width = 0.6)) +
  geom_point(size = 2.6, position = position_dodge(width = 0.6)) +
  facet_wrap(~outcome_label, scales = "free_x") +
  scale_colour_manual(values = c("Cooled" = "#257de0", "Little or no cooling" = "#f47230"), name = NULL) +
  scale_shape_manual(values = c("Cooled" = 16, "Little or no cooling" = 17), name = NULL) +
  labs(x = "Change in outcome (95% CI)", y = NULL,
       title = "Hazard days and school outcomes in Colorado, by campus cooling",
       subtitle = "School and year fixed effects; standard errors clustered by district") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        strip.text = element_text(face = "bold"), plot.title.position = "plot")
ggsave(file.path(OUT_DIR, "Figure_CO_cooling_modification.png"), p, width = 10, height = 5.5, dpi = 300, bg = "white")
cat("wrote", file.path(OUT_DIR, "Figure_CO_cooling_modification.png"), "\n")
