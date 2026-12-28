# Figure 2: reading and math scores against heat with smoke before and after the spring tests. No model is fitted here: estimates are read from
# hazards_compound_scores/output (step1_windows, final_summer_estimates, step4_models_*_A). Units: thousandths of an SD per day; 95% CI clustered by state.
source(file.path(Sys.getenv("HCP_DIR", "~/Downloads/hazards_calendar_paper"), "R", "00_config.R")); source(file.path(DIR, "R", "theme_calendar.R"))
O <- file.path(HCS, "output"); SM <- "spring-testing"; TM <- names(TIMING_COLOURS)
pick <- function(d) d[, .(panel, subject = factor(c(reading = "Reading", math = "Math")[outcome], names(SUBJECT_SHAPES)), label, timing = factor(timing, TM), estimate = 1000 * estimate, ci_low = 1000 * ci_low, ci_high = 1000 * ci_high, p_state, district_years = n, districts = n_districts, states_incl_dc = n_states)]
W <- data.table(window = c("A Jul-Jun", "H preceding Jul-Aug", "D Sep-Mar", "June", "I following Jul-Aug"), label = c("Full year,\nJuly to June", "Preceding\nJuly to August", "September\nto March", "June", "Following\nJuly to August"), timing = TM[c(1, 2, 2, 3, 3)])
S <- data.table(term = paste("excess", c("t-2: summer a year earlier", "t-1: preceding summer", "t: summer just after testing", "t+1: one year later", "t+2: two years later")),
  label = c("Two summers before\n(2013)", "Preceding summer\n(2014)", "Summer just after\n(2015)", "One year later\n(2016)", "Two years later\n(2017)"), timing = TM[c(2, 2, 3, 3, 3)])
M <- data.table(model = c("M1 current model", "M2 + district trends", "M4 county-by-year"), label = c("Current\nmodel", "District\ntrends", "County-\nby-year"), timing = TM[1])
a <- pick(merge(fread(file.path(O, "step1_windows.csv"))[sample == SM & term == "excess"], W, by = "window")[, panel := "a"])
b <- pick(merge(fread(file.path(O, "final_summer_estimates.csv"))[sample == SM & model == "with district trends"], S, by = "term")[, panel := "b"])
m <- pick(merge(rbindlist(lapply(c("reading", "math"), function(o) fread(file.path(O, sprintf("step4_models_%s_A.csv", o)))))[sample == SM & common_sample == "L1" & exposures == "this year" & term == "this year"], M, by = "model")[, panel := "c"])
stopifnot(nrow(a) == 10, nrow(b) == 10, nrow(m) == 6); out <- rbind(a[order(match(label, W$label), subject)], b[order(match(label, S$label), subject)], m[order(match(label, M$label), subject)])
fwrite(copy(out)[, label := gsub("-\n", "-", label)][, label := gsub("\n", " ", label)], file.path(DAT, "figure2_estimates.csv")); print(out)
YL <- c(-9, 10.2); stopifnot(out[, min(ci_low)] > YL[1], out[, max(ci_high)] < YL[2]); big <- function(x) formatC(x, big.mark = ",", format = "d")
ns <- function(d) { u <- unique(d[, .(subject, district_years, states_incl_dc)]); paste(u[order(subject), sprintf("%s: %s district-years, %d states", subject, big(district_years), states_incl_dc)], collapse = "\n") }
pan <- function(d, lev, xlab = NULL, test = NULL, n = ns(d)) {
  d <- copy(d)[, x := match(label, lev)]; d[, xx := x + fifelse(subject == "Reading", -.14, .14)]; L <- length(lev)
  g <- ggplot(d, aes(xx, estimate, colour = timing)) + geom_hline(yintercept = 0, colour = INK2, linewidth = .35)
  if (!is.null(test)) g <- g + geom_vline(xintercept = test, colour = INK, linewidth = .35, linetype = "22") + annotate("text", x = test + .05, y = YL[2] - .1, label = "Spring tests", hjust = 0, vjust = 1, size = pt(PT), colour = INK, family = FONT)
  g <- g + geom_linerange(aes(ymin = ci_low, ymax = ci_high), linewidth = .55, show.legend = FALSE) + geom_point(aes(shape = subject, fill = interaction(timing, subject)), size = 1.9, stroke = .6, show.legend = c(colour = TRUE, shape = TRUE, fill = FALSE))
  FL <- c(setNames(TIMING_COLOURS, paste0(TM, ".Reading")), setNames(rep("white", 3), paste0(TM, ".Math")))
  g <- g + annotate("text", x = .55, y = YL[1] + .35, label = n, hjust = 0, vjust = 0, size = pt(PT), lineheight = .95, colour = INK2, family = FONT)
  g + scale_colour_manual(values = TIMING_COLOURS, limits = TM, name = NULL) + scale_shape_manual(values = SUBJECT_SHAPES, name = NULL) + scale_fill_manual(values = FL, guide = "none") +
    scale_x_continuous(breaks = seq_len(L), labels = lev, limits = c(.5, L + .5), expand = c(0, 0)) + scale_y_continuous(limits = YL, breaks = seq(-6, 8, 2), labels = function(v) sub("-", "\u2212", v), expand = c(0, 0)) +
    guides(colour = guide_legend(order = 1, override.aes = list(shape = 15, size = 2.4, linetype = 0)), shape = guide_legend(order = 2, override.aes = list(colour = INK, fill = c(INK, "white")))) +
    labs(x = xlab, y = NULL) + theme_calendar() + theme(axis.text.x = element_text(colour = INK, lineheight = .95))
}
yl <- "Score difference,\nthousandths of an SD per day"
pa <- pan(a, W$label, "Exposure window, one model for each", 3.5) + labs(y = yl)
pb <- pan(b, S$label, "July and August of five summers, all in one model with district trends (years in brackets are for tests in spring 2015)", 2.5) + labs(y = yl)
nc <- m[, .(l = sprintf("%s: %s (county-by-year %s)", subject, big(district_years[label == M$label[1]]), big(district_years[label == M$label[3]]))), by = subject][order(subject), paste(unique(l), collapse = "\n")]
pc <- pan(m, M$label, "Full-year exposure (numbers are district-years)", n = nc)
p <- pa + pb + pc + plot_layout(design = "AAAAACCC\nBBBBBBBB", guides = "collect") + plot_annotation(tag_levels = "a") & theme(legend.position = "bottom", legend.justification = "center", legend.margin = margin(2, 0, 0, 0), legend.box = "horizontal")
save_figure(p, "figure2_scores", 142)
