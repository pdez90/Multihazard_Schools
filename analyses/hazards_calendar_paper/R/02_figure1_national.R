# Figure 1, national half. The saved .rds is a patchwork object: see README.md for adding the New York City and Rhode Island half.
source(file.path(Sys.getenv("HCP_DIR", "~/Downloads/hazards_calendar_paper"), "R", "00_config.R")); source(file.path(DIR, "R", "theme_calendar.R"))
a <- fread(file.path(DAT, "figure1_national_a_months.csv")); b <- fread(file.path(DAT, "figure1_national_b_periods.csv"))[, period := sub(", ", "\n", period)]
p <- free(plot_months(a), side = "l") / free(plot_periods(b), side = "l") + plot_layout(heights = c(2, 1)) + plot_annotation(tag_levels = "a")
save_figure(p, "figure1_national", 118)
