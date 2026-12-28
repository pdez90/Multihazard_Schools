# Description only: when hazard days fall in the July-June school year, in spring-testing state-years (2010-11 to 2022-23).
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R")); suppressPackageStartupMessages(library(ggplot2))
d <- read_fst(file.path(DER, "district_day.fst"), columns = c("leaid", "date", "state_fips", "h", "s", "o", "tc", "bz"), as.data.table = TRUE)
d[, `:=`(m = month(date), sy = year(date) + (month(date) >= 7L), wd = !(wday(date) %in% c(1, 7)))]; d <- d[sy %in% 2011:2023]
d[NOT_SPRING, fs := i.first_spring, on = "state_fips"]; d <- d[is.na(fs) | sy >= fs]; d[, hs := h * s]
d[, part := fcase(m %in% 7:8, "Jul-Aug", m %in% c(9:12, 1:2), "Sep-Feb", m == 3L, "March", m %in% 4:5, "Apr-May", m == 6L, "June")]
HZ <- c(h = "Extreme heat", s = "Wildfire smoke", o = "High ozone", tc = "Tropical storm", bz = "Wildfire burn zone", hs = "Heat and smoke, same day")
a <- d[, lapply(.SD, sum, na.rm = TRUE), by = .(leaid, sy, part, wd), .SDcols = names(HZ)]; ky <- d[, uniqueN(date), by = .(leaid, sy)]
full <- ky[V1 >= 365]; cat("district-years", nrow(ky), "with all days", nrow(full), "\n"); a <- a[full[, .(leaid, sy)], on = c("leaid", "sy"), nomatch = NULL]
e <- read_fst(PANEL, columns = c("join_id", "year", "enrollment"), as.data.table = TRUE)[enrollment > 0, .(leaid = join_id, sy = as.integer(year) + 1L, enrollment)]; e <- unique(e, by = c("leaid", "sy")); a[e, w := i.enrollment, on = c("leaid", "sy")]
a[e[, .(w2 = mean(enrollment)), by = leaid], w2 := i.w2, on = "leaid"]; a[is.na(w), w := w2]; cat("district-years without enrollment", uniqueN(a[is.na(w), .(leaid, sy)]), "of", nrow(full), "\n")
l <- melt(a, id.vars = c("leaid", "sy", "part", "wd", "w"), measure.vars = names(HZ), variable.name = "hz", value.name = "days")[days > 0]
sh <- function(l, W, lab) { l <- l[!is.na(get(W))]; l[, v := days * get(W)]; T <- l[, .(all = sum(v), days = sum(days)), by = hz]
  x <- rbind(l[, .(v = sum(v)), by = .(hz, period = part)], l[wd == TRUE, .(period = "weekdays, any month", v = sum(v)), by = hz], l[part %in% c("Sep-Feb", "March"), .(period = "before testing, Sep-Mar", v = sum(v)), by = hz], l[wd == TRUE & part %in% c("Sep-Feb", "March"), .(period = "before testing, Sep-Mar, weekdays", v = sum(v)), by = hz])
  x <- x[CJ(hz = unique(hz), period = unique(period)), on = c("hz", "period")]; x[is.na(v), v := 0]
  x[T, `:=`(share = v / all, hazard_district_days = days), on = "hz"]; x[, .(hazard = HZ[as.character(hz)], weighting = lab, period, share, hazard_district_days)] }
l[, u := 1]; r <- rbind(sh(l, "u", "unweighted"), sh(l, "w", "enrollment-weighted")); save_csv(r, "final_summer_calendar_shares.csv")
print(dcast(r, weighting + hazard + hazard_district_days ~ period, value.var = "share")[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)])
pl <- c("Jul-Aug", "Sep-Feb", "March", "Apr-May", "June"); g <- r[period %in% pl]; g[, `:=`(period = factor(period, rev(pl)), hazard = factor(hazard, rev(HZ)), weighting = factor(weighting, c("enrollment-weighted", "unweighted"), c("Weighted by enrollment", "Each district equal")))]
ggsave(file.path(FIG, "final_summer_calendar.png"), ggplot(g, aes(share, hazard, fill = period)) + geom_col(width = .7, colour = "white", linewidth = .4) + geom_text(aes(label = ifelse(share >= .05, sprintf("%.0f%%", 100 * share), "")), position = position_stack(vjust = .5), size = 3.2, colour = ifelse(g$period %in% c("Jul-Aug", "June"), "#222222", "white")) +
  facet_wrap(~weighting) + scale_fill_manual(values = c("Jul-Aug" = "#cfcfcf", "Sep-Feb" = "#1f5f8b", "March" = "#2f8f83", "Apr-May" = "#b8501a", "June" = "#e6e0d0"), breaks = pl, name = NULL) + scale_x_continuous(labels = function(x) paste0(100 * x, "%"), expand = c(0, 0)) +
  labs(title = "When hazard days fall in the July to June school year", subtitle = "Share of each hazard's annual days, spring-testing states and years, 2010-11 to 2022-23", x = NULL, y = NULL, caption = "Tests mostly fall in April and May, and from March in some states. Shares below 5% are not labelled.") +
  theme_minimal(base_size = 12) + theme(legend.position = "top", legend.justification = "left", panel.grid = element_blank(), plot.title.position = "plot", plot.caption.position = "plot", plot.caption = element_text(hjust = 0, colour = "#555555"), strip.text = element_text(face = "bold", hjust = 0), panel.spacing = grid::unit(2, "lines"), plot.margin = margin(6, 24, 6, 6)), width = 11, height = 4.8, dpi = 300, bg = "white")
