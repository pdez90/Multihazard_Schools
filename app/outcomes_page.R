# "Scores and absence" page: hazard days against test scores and chronic absenteeism,
# for US school districts and for Colorado schools. Sourced by app.R.
# Reads data/outcomes.rds, built by R/20_build_outcomes_app_data.R. The page is left out
# when that file is missing.

has_outcomes <- file.exists(dd("outcomes.rds"))
if (has_outcomes) {
  oc <- readRDS(dd("outcomes.rds"))
  ocn <- oc$national
  occ <- oc$colorado
}

oc_outcomes <- c("Math", "Reading", "Chronic absence")
oc_units <- c("Math" = "Math score, SD", "Reading" = "Reading score, SD", "Chronic absence" = "Chronic absence, percentage points")
oc_cols <- c("#1f5f8b", "#d95f02", "#1b9e77", "#7570b3", "#e6ab02", "#a6761d")
oc_per <- function(per) ifelse(per == 1, "per day", paste("per", per, "days"))
# row label: the exposure and its scale, except for means, whose label already gives the unit
oc_row <- function(label, per) ifelse(grepl("mean", label, ignore.case = TRUE), label, paste0(label, ", ", oc_per(per)))
oc_qlab <- function(q) fifelse(is.na(q), "", fifelse(q < 0.001, "q<0.001", sprintf("q=%.2g", q)))

# One dot-and-whisker chart, faceted by outcome, as on the ozone, smoke and PM2.5 pages.
# d needs: row (y label), facet, group (colour), estimate, ci_low, ci_high, q_bh
oc_coef_plot <- function(d, ncol = 3, colours = NULL, legend = TRUE, grid = FALSE) {
  d <- copy(d)
  d[, row := factor(row, levels = rev(unique(row)))]
  d[, facet := factor(facet, levels = unique(facet))]
  d[, group := factor(group, levels = unique(group))]
  d[, dodge := factor(group, levels = rev(levels(group)))]   # so the first group sits on top
  d[, qlab := oc_qlab(q_bh)]
  pad <- d[, .(x = max(ci_high, 0) + 0.3 * (max(ci_high, 0) - min(ci_low, 0)), row = row[1], group = group[1]), by = facet]
  pd <- position_dodge(width = 0.6)
  if (is.null(colours)) colours <- setNames(oc_cols[seq_along(levels(d$group))], levels(d$group))
  ggplot(d, aes(x = estimate, y = row, colour = group, group = dodge)) +
    geom_vline(xintercept = 0, colour = "#bbbbbb") +
    geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = 0.25, orientation = "y", position = pd) +
    geom_point(size = 2.8, position = pd) +
    geom_text(aes(x = ci_high, label = qlab), hjust = -0.15, size = 3, colour = "#555555", position = pd, show.legend = FALSE) +
    geom_blank(data = pad, aes(x = x, y = row), inherit.aes = FALSE) +
    (if (grid) facet_grid(group ~ facet, scales = "free", space = "free_y", labeller = label_wrap_gen(22))
     else facet_wrap(~ facet, ncol = ncol, scales = "free_x", labeller = function(l) label_wrap_gen(22)(lapply(l, nice_units)))) +
    scale_x_continuous(n.breaks = 4) + scale_y_discrete(labels = nice_units) +
    scale_colour_manual(values = colours, name = NULL, guide = if (legend) "legend" else "none") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 13) +
    theme(strip.text = element_text(face = "bold", hjust = 0), strip.text.y = element_text(angle = 0), panel.grid.minor = element_blank(),
          legend.position = "top", legend.justification = "left",
          panel.spacing.x = unit(1.4, "lines"), panel.spacing.y = unit(1.4, "lines"), plot.margin = margin(5, 20, 5, 5))
}

# national tables carry outcome_short, label, per_days
oc_nat_rows <- function(d, group) {
  d <- d[outcome_short %in% oc_outcomes]
  d[, `:=`(row = oc_row(label, per_days), facet = oc_units[outcome_short], group = group)]
  d[order(match(outcome_short, oc_outcomes))]
}

oc_spec_labels <- c(
  "main" = "Main: whole school year, July to June",
  "September-May days" = "September to May days only",
  "cluster by state" = "Standard errors clustered by state",
  "weighted by tests taken" = "Weighted by tests taken (scores)",
  "2011-2019 only" = "Before the pandemic, 2011-2019 (scores)",
  "before the pandemic only (2016-17 to 2018-19)" = "Before the pandemic, 2016-17 to 2018-19 (absence)",
  "2021-22 and 2022-23 only" = "2021-22 and 2022-23 only (absence)",
  "without 2016-17" = "Without 2016-17 (absence)",
  "adds 2020-21" = "Adds 2020-21 (absence)",
  "without flagged states" = "Without states with reported data problems (absence)",
  "without flagged and other doubtful states" = "Also without Arkansas, Idaho and Wyoming (absence)",
  "2017-18 from the EDFacts district file" = "2017-18 from the EDFacts district file (absence)",
  "smoke above 5 ug/m3" = "Smoke days above 5 µg/m³ instead of any smoke"
)

oc_mix_labels <- c("main: five hazards" = "Main: all five hazards", "cluster by state" = "Standard errors clustered by state",
                   "September-May days" = "September to May days only", "without ozone" = "Four hazards, without ozone",
                   "heat, smoke and ozone only" = "Heat, smoke and ozone only")
oc_lab <- function(x, labs) ifelse(x %in% names(labs), labs[x], x)

oc_co_outcomes <- c(cmas = "CMAS score, points", absence = "Absence rate, percentage points", chronic = "Chronic absence, percentage points")

# ------------------------------------------------------------
# Text
# ------------------------------------------------------------
# Numbers in the text come from the results file. R/20 checks that the results still support the wording.
oc_num <- function(x, digits = 2) gsub("^-", "\u2212", formatC(x, format = "f", digits = digits))
oc_ci <- function(r, digits = 2) paste0("95% CI ", oc_num(r$ci_low, digits), " to ", oc_num(r$ci_high, digits))
if (has_outcomes) {
  oc_main <- function(tab, o, x, m) ocn[[tab]][spec == "main" & outcome_short == o & exposure == x & model == m]
  oc_single <- function(o, x) oc_main("single", o, x, "one hazard per model")
  oc_pair <- function(o, x) oc_main("combos", o, x, "adjusted for components")
  oc_pm <- function(prod, x) ocn$pm25[product == prod & spec == "main" & model == "one PM2.5 measure per model" & outcome_short == "Chronic absence" & exposure == x]
  oc_sens <- function(s, m) ocn$sensitivity[sample == s & model == m]
  oc_placebo_next <- ocn$placebo[spec == "with next-year days" & timing == "next year (placebo)"]
  oc_placebo_hits <- c(hits = oc_placebo_next[, sum(p < 0.05)], tests = nrow(oc_placebo_next))
  oc_pm_next <- ocn$pm25_placebo[timing == "next year (placebo)", .(hits = sum(p < 0.05), tests = .N), by = .(product, outcome_short)]

  # days with both heat and smoke against reading: timing, district trends and later years' days
  oc_hs <- function(ch, tm = "this year") ocn$heat_smoke_checks[outcome_short == "Reading" & check == ch & term == tm]
  oc_hs_summer <- 100 * ocn$heat_smoke_months[month %in% 7:8, sum(share)]
  oc_hs_exposed <- 100 * ocn$heat_smoke_support[outcome_short == "Reading", share_exposed]

  # local(), because app.R shares this environment and uses short names such as oz itself
  oc_found_text <- local({
    hs <- oc_pair("Reading", "heat_smoke"); so <- oc_pair("Chronic absence", "smoke_ozone"); st <- oc_single("Chronic absence", "storm")
    oz <- oc_single("Chronic absence", "ozone"); us <- oc_pm("ushighpm25", "pm_mean"); gh <- oc_pm("globalhighpm25", "pm_mean")
    oz2 <- oc_sens("2021-22 and 2022-23 only", "ozone"); oz_next <- oc_placebo_next[outcome_short == "Chronic absence" & model == "ozone"]
    hs_diff <- ocn$poverty[outcome_short == "Reading" & model == "heat_smoke_adjusted", difference_p]
    sm <- oc_hs("D Sep-Mar"); tr <- oc_hs("M2 + district trends, 2011-2019 and 2022")
    c(
      sprintf("Days when heat and wildfire smoke occurred together were associated with lower reading scores, by %s standard deviations per 10 such days (95%% CI %s to %s). This association holds after correcting for multiple tests, when we leave out any one state and when we cluster errors by state, and it passes the main placebo test, which uses next year's days. The estimate is larger in higher-poverty districts, although the difference between the two groups is uncertain (p = %s).",
              oc_num(-10 * hs$estimate, 3), oc_num(-10 * hs$ci_high, 3), oc_num(-10 * hs$ci_low, 3), oc_num(hs_diff)),
      sprintf("Closer checks change how we read this result. About %.0f%% of these days fall in July and August, and only %.0f%% of district-years have any from September to March. In states and years with spring tests, we detect no association between reading scores and days from September to March (%s standard deviations per 10 days, %s), but these days are too rare to rule out an effect. In those states, over the score years 2011 to 2019 and 2022, the full-year estimate weakens from %s to %s (%s) when we let each district follow its own trend. In 2011 to 2019 alone, days one and two years later also go with lower reading scores, although later days cannot affect earlier tests. We therefore do not read this result as evidence that heat and smoke during the school year lower scores.",
              oc_hs_summer, oc_hs_exposed, oc_num(10 * sm$estimate, 3), oc_ci(sm[, .(ci_low = 10 * ci_low, ci_high = 10 * ci_high)], 3),
              oc_num(10 * oc_hs("M1 current model, 2011-2019 and 2022")$estimate, 3), oc_num(10 * tr$estimate, 3), oc_ci(tr[, .(ci_low = 10 * ci_low, ci_high = 10 * ci_high)], 3)),
      "Days with exactly two hazards were also associated with lower reading scores, but that association weakens without California and when we cluster errors by state, so we do not treat it as a finding.",
      sprintf("Each day with a tropical storm or hurricane was associated with %s percentage points less chronic absence (%s). This association passes the same checks, but it shrinks to %s before the pandemic (2016-17 to 2018-19), where it no longer differs clearly from zero, and to %s when we count only September to May days. Storms can also close schools, and students are generally not marked absent on days when schools are closed. We therefore do not read this as a benefit of storms.",
              oc_num(-st$estimate), sprintf("95%% CI %s to %s", oc_num(-st$ci_high), oc_num(-st$ci_low)), oc_num(-oc_sens("before the pandemic only", "storm")$estimate), oc_num(-oc_sens("September-May days", "storm")$estimate)),
      sprintf("Ozone days show no consistent association with chronic absence. Across all five school years, the estimate is %s percentage points per 10 ozone days (%s). In 2021-22 and 2022-23 alone, ozone days went with more absence, by %s points per 10 days (%s, p %s). The association also fails the placebo test, which covers every year except 2022-23, because next year's ozone days predict this year's absence (p = %s). We therefore do not read the ozone association as an effect of ozone.",
              oc_num(oz$estimate), oc_ci(oz), oc_num(oz2$estimate), oc_ci(oz2), if (oz2$p < 0.001) "< 0.001" else paste("=", oc_num(oz2$p, 3)), oc_num(oz_next$p)),
      sprintf("Each day with both smoke and high ozone was associated with %s percentage points more chronic absence, beyond each hazard's own days (%s). This association holds after correcting for multiple tests, but the estimate falls to %s without California and to %s before the pandemic, and neither differs clearly from zero. We therefore do not treat it as a finding. In the main models, heat, smoke and burn zone days show no clear association with chronic absence on their own.",
              oc_num(so$estimate), oc_ci(so), oc_num(oc_sens("without California", "smoke_ozone")$estimate), oc_num(oc_sens("before the pandemic only", "smoke_ozone")$estimate)),
      sprintf("Daily PM\u2082.\u2085 shows no consistent association with chronic absence. Under USHighPM2.5, each 1 \u00b5g/m\u00b3 higher school-year mean was associated with a change of %s percentage points (%s) over 2016-17 to 2018-19. GlobalHighPM2.5, which adds 2021-22, gives %s (%s), and none of its main estimates with one PM\u2082.\u2085 measure per model hold once errors are clustered by state. When we count only September to May days, the USHighPM2.5 estimate rises to %s, but it falls to %s without California and no longer differs clearly from zero.",
              oc_num(us$estimate), oc_ci(us), oc_num(gh$estimate), oc_ci(gh),
              oc_num(ocn$pm25_sepmay[product == "ushighpm25" & exposure == "pm_mean" & states == "all states", estimate]), oc_num(ocn$pm25_sepmay[product == "ushighpm25" & exposure == "pm_mean" & states == "without California", estimate])),
      "Ozone days were associated with higher math scores. That association passes the statistical checks, but it changes sign between lower- and higher-poverty districts, so we do not interpret it as an effect of ozone.",
      "In Colorado, where we can measure hazards at each school and link them to its building records, no hazard shows a clear association with test scores, absence or chronic absence, and we find no consistent sign that schools without central cooling fare worse."
    )
  })

  oc_co_text <- local({
    co_oz <- occ$models[spec == "main" & outcome == "chronic" & family == "single" & exposure == "ozone"]
    co_hv <- occ$models[spec == "main" & outcome == "chronic" & family == "modifier" & modifier == "HVAC condition index above median (worse)" & term == "difference (with - without)"]
    co_wk <- occ$models[spec == "weekdays only" & outcome == "chronic" & family == "modifier" & modifier == "No central cooling" & term == "difference (with - without)" & exposure == "heat"]
    tagList(
      "Colorado lets us look below the district. We counted hazard days at each school's own location during the school year (15 August to 31 May for attendance, and to 15 April for the spring CMAS tests) and compared each school with itself across years. The models cover CMAS math and reading scores for grades 3 to 8 (2015-2019 and 2021-2023), CDE absence rates (2019-20 to 2022-23) and chronic absence, the percentage of students who missed at least 10% of school days (2017-18, 2021-22 and 2022-23).",
      tags$br(), tags$br(),
      sprintf("No hazard shows an association that holds after correcting for multiple tests. Each ozone day was associated with %s percentage points more chronic absence (%s, adjusted p = %s). Daily PM\u2082.\u2085 under GlobalHighPM2.5 shows no association with chronic absence or absence rates either.", oc_num(co_oz$estimate), oc_ci(co_oz), oc_num(co_oz$q_bh)),
      tags$br(), tags$br(),
      sprintf("We also asked whether hazards matter more in buildings without central cooling, with worse HVAC or facility condition, or built before 1970, using the state's facility assessment and HVAC inventory. In the models below, smoke and ozone days go with more chronic absence in schools with worse HVAC systems than in schools with better ones (%s points more per 10 smoke days and %s per ozone day). Chronic absence rose more after the pandemic in those schools, and smoke and ozone days also became more common, so the comparison mixes the two. When we let absence in each group of schools change separately from year to year, no difference between buildings passes the correction for multiple tests.",
              oc_num(co_hv[exposure == "smoke", estimate], 1), oc_num(co_hv[exposure == "ozone", estimate], 1)),
      tags$br(), tags$br(),
      sprintf("On weekdays only, heat days go with more chronic absence in schools without central cooling than in cooled schools (%s points more per day, adjusted p = %s), but this too fails the correction once absence in each group can change separately from year to year. Before the pandemic (CMAS 2015-2019), schools without central cooling scored higher than cooled schools on hotter, ozone and multi-hazard days, by about 1.3 points per 10 days at or above 90 F, 1.9 points per ozone day and 1.3 points per day with two or more hazards (adjusted p of 0.02 or less). The main CMAS models show no such difference, and the HVAC inventory was recorded after these years, so we do not read it as a benefit of going without cooling. In-session heat is rare in Colorado, the attendance years include the pandemic and chronic absence covers only three school years, so these checks have limited power.",
              oc_num(co_wk$estimate, 1), oc_num(co_wk$q_bh))
    )
  })
}

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
# which outcomes next year's PM2.5 predicts, for the note above the PM2.5 placebo table
oc_pm_placebo_text <- if (has_outcomes) local({
  k <- function(prod, o) oc_pm_next[product == prod & outcome_short == o]
  sprintf("Next year's PM\u2082.\u2085 predicts this year's reading scores in %d of %d tests under USHighPM2.5 and %d of %d under GlobalHighPM2.5, so we do not interpret the PM\u2082.\u2085 associations with reading. It predicts chronic absence in %d of %d tests across the two products, over 2016-17 to 2018-19.",
          k("ushighpm25", "Reading")$hits, k("ushighpm25", "Reading")$tests, k("globalhighpm25", "Reading")$hits, k("globalhighpm25", "Reading")$tests,
          oc_pm_next[outcome_short == "Chronic absence", sum(hits)], oc_pm_next[outcome_short == "Chronic absence", sum(tests)])
})

oc_panel <- function() {
  if (!has_outcomes) return(NULL)
  single_specs <- intersect(names(oc_spec_labels), unique(ocn$single$spec))
  pm_products <- intersect(c("ushighpm25", "globalhighpm25"), unique(ocn$pm25$product))
  pm_prod_names <- c(ushighpm25 = "USHighPM2.5 (main)", globalhighpm25 = "GlobalHighPM2.5")
  nav_panel(
    "Test scores and absenteeism", value = "outcomes",
    page_intro("Are climate hazards associated with lower test scores and higher absenteeism?", label = "Exploratory analysis",
      p("We examined whether students performed differently in years when their school districts experienced more environmental hazards. We compared changes within each district over time while accounting for statewide changes in the same year."),
      p("Most associations were small or did not hold up under further checks. Days when extreme heat and wildfire smoke occurred together went with lower reading scores, but most of these days fall in summer, and we detect no association with days from September to March, when they are rare. We do not read this as evidence that heat and smoke during the school year lower scores. We found no consistent evidence that hazard days or daily PM\u2082.\u2085 were associated with more chronic absence. Some associations appear in certain years or states but not in others.")),
    caveat_box(strong("Correction, 24 December 2026. "), "An earlier version of this page combined two definitions of chronic absence. Its data for 2013-14 and 2015-16 counted students who missed 15 or more days, while later years counted students who missed at least 10% of school days. The page now uses only school years with the 10% definition. With one definition, daily PM\u2082.\u2085 is no longer associated with more chronic absence, and the association between ozone days and chronic absence is no longer distinguishable from zero across all five years. In Colorado, the estimate for ozone days falls from 1.1 to 0.06 percentage points of chronic absence per day. We also no longer describe the association between days with exactly two hazards and reading scores as consistent, because it weakens when errors are clustered by state. New timing checks also led us to withdraw our description of the association between same-day heat and smoke and lower reading scores as one of our more consistent findings. The test score estimates themselves did not change, although some adjusted p-values moved because we correct for scores and absence together. None of them crossed 0.05."),
    caveat_box(strong("Exploratory analysis. "), "These results go beyond the main study and are not among its central findings. They describe associations and cannot show that hazards cause changes in learning or attendance."),
    section_head("How reliable are these associations?"),
    div(class = "page-lede", style = "max-width: 62rem;",
        p(sprintf("As a check, we examined whether hazards occurring in the following year predicted current educational outcomes. They did so in %d of %d comparisons, where about %.0f would be expected by chance.", oc_placebo_hits[["hits"]], oc_placebo_hits[["tests"]], 0.05 * oc_placebo_hits[["tests"]]), "This suggests that other changes occurring alongside environmental hazards may explain some of the observed associations. The Reliability checks tab below shows each comparison.")),
    section_head("What did we find?"),
    div(class = "page-lede", style = "max-width: 62rem;", lapply(oc_found_text, p)),
    note("Test scores come from the Stanford Education Data Archive (2011-2023). Chronic absence is the percentage of students who missed at least 10% of school days, from EDFacts and the 2017-18 Civil Rights Data Collection (2016-17 to 2018-19, 2021-22 and 2022-23). ", calendar_note),
    section_head("Explore the estimates"),
    navset_card_tab(
      nav_panel(
        "Each hazard",
        layout_sidebar(
          sidebar = sidebar(
            width = 320,
            selectInput("oc_single_spec", "Specification", setNames(single_specs, oc_spec_labels[single_specs]), "main"),
            radioButtons("oc_single_model", "Model", c("One hazard per model" = "one hazard per model", "All five hazards in one model" = "five hazards in one model")),
            note("Each estimate shows how a district's outcome changes in a school year with more hazard days than usual for that district. Models include district fixed effects and state-by-year fixed effects, so each district is compared with itself, relative to other districts in its state that year. Standard errors are clustered by district unless stated otherwise."),
            note("Scores are SEDA 2025.2 district averages across grades 3 to 8 on its cohort-standardized scale, in standard deviations of the national distribution of student scores. Chronic absence is the percentage of students who missed at least 10% of school days, from EDFacts (2016-17, 2018-19, 2021-22 and 2022-23) and the 2017-18 Civil Rights Data Collection, whose counts come from EDFacts. We leave out 2019-20, because schools closed that spring, and add 2020-21 only as a check."),
            note("The 2016-17 and 2018-19 files give counts of absent students, which we divide by enrollment from the Common Core of Data. A student who was chronically absent at two schools counts twice. For 2016-17, Illinois, Maine, Oklahoma, Pennsylvania and Texas have no data, and we leave out New Hampshire because its file covers about half of its students. States with reported data problems are Colorado, Michigan, Missouri, Nevada, New Hampshire, Ohio, Puerto Rico, South Dakota, Tennessee and Texas."),
            bh_note
          ),
          plotOutput("oc_single_plot", height = "520px"),
          note("Dots show estimates and lines show 95% confidence intervals. Rare hazards (tropical storms and wildfire burn zones) are scaled per day, and common ones per 10 days. The q-value beside each line is the Benjamini-Hochberg adjusted p-value."),
          downloadLink("dl_page_oc_single", "Download these results (CSV)")
        )
      ),
      nav_panel(
        "Combinations and counts",
        layout_sidebar(
          sidebar = sidebar(
            width = 320,
            radioButtons("oc_combo_type", "Show", c("Hazards on the same day" = "combos", "Days by number of hazards" = "counts", "Mutually exclusive day types" = "day_types")),
            uiOutput("oc_combo_model_ui"),
            selectInput("oc_combo_spec", "Specification", c("Main: whole school year" = "main", "September to May days only" = "September-May days", "Standard errors clustered by state" = "cluster by state")),
            note("Hazards on the same day: each combination's days on their own, or adjusted for each of its hazards' own days, so the estimate shows what the overlap adds. Days by number of hazards: days with exactly one hazard, exactly two, two or more, or three or more. Day types: every day falls into exactly one type, such as heat only or heat and smoke only, all in one model."),
            bh_note
          ),
          plotOutput("oc_combo_plot", height = "640px"),
          downloadLink("dl_page_oc_combo", "Download these results (CSV)")
        )
      ),
      nav_panel(
        "Mixture",
        layout_sidebar(
          sidebar = sidebar(
            width = 320,
            note("Quantile g-computation (Keil et al. 2020) scores each hazard by quartile of its school-year days and puts all of them in one fixed-effects model. The joint effect, psi, is the change in the outcome when every hazard rises by one quartile at once. The weights show each hazard's share of the positive or negative part of that effect.")
          ),
          plotOutput("oc_mix_plot", height = "330px"),
          note("Dots show the joint effect and lines its 95% confidence interval."),
          selectInput("oc_mix_spec", "Weights for", NULL, width = "360px"),
          DTOutput("oc_mix_weights"),
          downloadLink("dl_page_oc_mix", "Download these results (CSV)")
        )
      ),
      nav_panel(
        "Reliability checks",
        card(card_header("Placebo test: does next year's hazard exposure predict this year's outcome?"),
             note("Each model enters this year's hazard days and next year's together. Next year's days cannot affect this year's students, so a clear estimate for them means the model picks up something else that moves with hazards over time. ", sprintf("Next year's days predict this year's outcomes in %d of %d tests, where about %.0f would be expected by chance. ", oc_placebo_hits[["hits"]], oc_placebo_hits[["tests"]], 0.05 * oc_placebo_hits[["tests"]]), "The q-value beside each pair belongs to next year's days. Scores cover 2011-2022 and chronic absence covers 2016-17 to 2018-19 and 2021-22, because the test needs a complete following year. ",
                  sprintf("Days with both heat and smoke pass this test for reading, but a further check weakens that result. In spring-testing states over 2011 to 2019 alone, days one year later (p = %s) and two years later (p = %s) both go with lower reading scores when we test each year's days on their own, with errors clustered by state.",
                          oc_num(oc_hs("later years' days, 2011-2019", "one-year lead")$p_state), oc_num(oc_hs("later years' days, 2011-2019", "two-year lead")$p_state, 3))),
             plotOutput("oc_placebo_plot", height = "760px")),
        card(card_header("Leaving out one state at a time, and splitting by child poverty"),
             note("For the score associations that looked strongest in the main models, and for every hazard's association with chronic absence, we re-ran each model leaving out one state (or DC or Puerto Rico) each time, and then compared districts below and above the median child poverty rate. The table also gives the p-value with errors clustered by state. One model estimates both poverty groups, so their difference can be precise even when each group's own estimate is uncertain."),
             DTOutput("oc_robust_table", fill = FALSE),
             downloadLink("dl_page_oc_robust", "Download these results (CSV)"))
      ),
      nav_panel(
        "Daily PM₂.₅",
        layout_sidebar(
          sidebar = sidebar(
            width = 320,
            selectInput("oc_pm_product", "PM₂.₅ product", setNames(pm_products, pm_prod_names[pm_products])),
            selectInput("oc_pm_spec", "Specification", NULL),
            note("Daily total PM\u2082.\u2085, averaged over each district, from two products by the same team on a 1 km grid. USHighPM2.5 (Wei et al. 2023, The Lancet Planetary Health) ends in 2020, which leaves test scores for 2011-2019 and chronic absence for 2016-17 to 2018-19. GlobalHighPM2.5 (Wei et al. 2023, Nature Communications) reaches 2022 and adds 2022 scores and 2021-22 chronic absence. Its days run on UTC. The same-years specification limits it to USHighPM2.5's school years, so the two products can be compared on one sample."),
            note("We count days above 35 µg/m³, the EPA 24-hour standard, and above 15 µg/m³, the WHO 2021 24-hour guideline, and take the school-year mean. Because total PM₂.₅ includes wildfire smoke, we model it on its own and then adjust for smoke days, rather than adding it to the hazard counts."),
            bh_note
          ),
          plotOutput("oc_pm_plot", height = "460px"),
          card(card_header("Placebo test: does next year's PM\u2082.\u2085 predict this year's outcome?"),
               note("Each model enters this year's and next year's PM\u2082.\u2085 together. ", oc_pm_placebo_text),
               DTOutput("oc_pm_placebo_table")),
          downloadLink("dl_page_oc_pm", "Download these results (CSV)")
        )
      ),
      nav_panel(
        "Colorado schools",
        summary_box(oc_co_text),
        layout_sidebar(
          sidebar = sidebar(
            width = 320,
            selectInput("oc_co_spec", "Specification", NULL),
            selectInput("oc_co_modifier", "Building feature", c("No central cooling", "No refrigerated cooling", "HVAC condition index above median (worse)",
                                                                  "Facility condition index above median (worse)", "Built before 1970")),
            note("Hazards are measured at each campus point: extreme heat days (the campus's own 95th percentile and at least 90 F), days at or above 90 F, smoke days, days with eight-hour ozone at or above 70 ppb and wildfire burn zones within 1 km. Models include school and year fixed effects (school by subject by grade for CMAS) with standard errors clustered by district. Burn zones are too rare near schools to model."),
            note("Building features come from the Colorado Department of Education's statewide facility assessment and HVAC inventory, which date from about 2020 to 2024. Cooling added during the study years is not dated, which would push the cooling difference toward zero.")
          ),
          card(card_header("Hazard days and school outcomes"), plotOutput("oc_co_plot", height = "720px"),
               note("Single hazards enter one model each. Hazards together enter one model. Combinations show what days with both hazards add beyond each hazard's own days.")),
          card(card_header("Does the link differ by building?"), plotOutput("oc_co_mod_plot", height = "500px"),
               note("Each hazard is interacted with the building feature. The q-value labels the difference between buildings with and without the feature. The chronic absence differences by HVAC and facility condition disappear when absence in each group of schools can change separately from year to year, as described above.")),
          card(card_header("Daily PM₂.₅ and absence"), plotOutput("oc_co_pm_plot", height = "330px"),
               note(sprintf("PM\u2082.\u2085 is taken at each campus point from GlobalHighPM2.5. Chronic absence covers 2017-18 and 2021-22 (%s schools) and CDE absence rates cover 2019-20 to 2021-22 (%s schools), which include the pandemic. USHighPM2.5 ends in 2020 and covers only one of the chronic absence years, so we cannot use it here.",
                            format(occ$pm25[spec == "main" & family == "pm25_single" & grepl("Chronic", outcome_label), max(n_schools)], big.mark = ","), format(occ$pm25[spec == "main" & family == "pm25_single" & !grepl("Chronic", outcome_label), max(n_schools)], big.mark = ",")))),
          downloadLink("dl_page_oc_co", "Download these results (CSV)")
        )
      )
    )
  )
}

# result tables for the download page
oc_result_tables <- if (has_outcomes) list(
  "Scores and absence: each hazard" = function() ocn$single,
  "Scores and absence: hazards on the same day" = function() ocn$combos,
  "Scores and absence: days by number of hazards" = function() ocn$counts,
  "Scores and absence: mutually exclusive day types" = function() ocn$day_types,
  "Scores and absence: mixture joint effects" = function() ocn$mixture,
  "Scores and absence: mixture weights" = function() ocn$weights,
  "Scores and absence: placebo test with next-year hazard days" = function() ocn$placebo,
  "Scores and absence: leave one state out" = function() ocn$loso,
  "Scores and absence: lower- and higher-poverty districts" = function() ocn$poverty,
  "Scores and absence: daily PM₂.₅" = function() ocn$pm25,
  "Scores and absence: placebo test with next-year PM₂.₅" = function() ocn$pm25_placebo,
  "Scores and absence: daily PM₂.₅, leave one state out" = function() ocn$pm25_loso,
  "Scores and absence: September to May PM₂.₅ and chronic absence" = function() ocn$pm25_sepmay,
  "Scores and absence: chronic absence in other samples" = function() ocn$sensitivity,
  "Scores and absence: districts with chronic absence data, by year" = function() ocn$coverage,
  "Scores and absence: Colorado school models" = function() occ$models,
  "Scores and absence: Colorado daily PM₂.₅" = function() occ$pm25,
  "Scores and absence: Colorado building differences with separate year effects" = function() occ$building_years,
  "Scores and absence: Colorado samples" = function() occ$sample
) else list()

# ------------------------------------------------------------
# Server
# ------------------------------------------------------------
oc_server <- function(input, output, session, page_download) {
  if (!has_outcomes) return(invisible())

  output$oc_single_plot <- renderPlot({
    req(input$oc_single_spec, input$oc_single_model)
    d <- ocn$single[spec == input$oc_single_spec & model == input$oc_single_model]
    validate(need(nrow(d) > 0, "This model was not run for this specification."))
    oc_coef_plot(oc_nat_rows(d, "estimate"), legend = FALSE)
  }, res = 96)
  output$dl_page_oc_single <- page_download("Scores and absence: each hazard")

  output$oc_combo_model_ui <- renderUI({
    ch <- switch(if (is.null(input$oc_combo_type)) "combos" else input$oc_combo_type,
                 combos = c("Adjusted for each hazard's own days" = "adjusted for components", "Combination on its own" = "combination alone"),
                 counts = c("One count per model" = "one count per model", "Counts together in one model" = "counts in one model"),
                 day_types = c("All day types in one model" = "all day types in one model"))
    radioButtons("oc_combo_model", "Model", ch)
  })
  output$oc_combo_plot <- renderPlot({
    req(input$oc_combo_type, input$oc_combo_model, input$oc_combo_spec)
    d <- ocn[[input$oc_combo_type]]
    d <- d[spec == input$oc_combo_spec & model == input$oc_combo_model]
    validate(need(nrow(d) > 0, "This model was not run for this specification."))
    oc_coef_plot(oc_nat_rows(d, "estimate"), legend = FALSE)
  }, res = 96)
  output$dl_page_oc_combo <- page_download(c("Scores and absence: hazards on the same day", "Scores and absence: days by number of hazards",
                                             "Scores and absence: mutually exclusive day types"))

  mix_specs <- unique(ocn$mixture$spec)
  updateSelectInput(session, "oc_mix_spec", choices = setNames(mix_specs, oc_lab(mix_specs, oc_mix_labels)), selected = mix_specs[1])
  output$oc_mix_plot <- renderPlot({
    d <- copy(ocn$mixture)[, `:=`(row = oc_lab(spec, oc_mix_labels), facet = oc_units[outcome_short], group = "psi", estimate = psi, q_bh = NA_real_)]
    d[, p_lab := fifelse(p < 0.001, "p<0.001", sprintf("p=%.2g", p))]
    oc_coef_plot(d[order(match(outcome_short, oc_outcomes))], legend = FALSE) +
      geom_text(aes(x = ci_high, label = p_lab), hjust = -0.15, size = 3, colour = "#555555") + labs(caption = "Labels give the p-value of the joint effect.")
  }, res = 96)
  output$oc_mix_weights <- renderDT({
    req(input$oc_mix_spec)
    d <- ocn$weights[spec == input$oc_mix_spec, .(Outcome = outcome_short, Hazard = label, Coefficient = signif(coefficient, 3),
                                                  `p-value` = signif(p, 2), Direction = direction, Weight = round(weight, 2),
                                                  `Mean days by score` = mean_days_by_score)]
    datatable(d, rownames = FALSE, class = "compact stripe", options = list(dom = "t", pageLength = 30, scrollX = TRUE))
  })
  output$dl_page_oc_mix <- page_download(c("Scores and absence: mixture joint effects", "Scores and absence: mixture weights"))

  output$oc_placebo_plot <- renderPlot({
    validate(need(nrow(ocn$placebo) > 0, "The placebo results are not available."))
    model_names <- c(heat = "", smoke = "", ozone = "", storm = "", burn = "", counts = "", heat_smoke_adjusted = " (heat + smoke model)",
                     smoke_ozone_adjusted = " (smoke + ozone model)")
    d <- ocn$placebo[spec == "with next-year days" & outcome_short %in% oc_outcomes]
    d[, `:=`(row = paste0(label, model_names[model]), facet = oc_units[outcome_short],
             group = fifelse(timing == "this year", "This year's days", "Next year's days (placebo)"))]
    oc_coef_plot(d[order(match(outcome_short, oc_outcomes))], colours = c("This year's days" = "#1f5f8b", "Next year's days (placebo)" = "#d95f02"))
  }, res = 96)
  output$oc_robust_table <- renderDT({
    validate(need(nrow(ocn$loso) > 0 && nrow(ocn$poverty) > 0, "The robustness results are not available."))
    l <- ocn$loso[, .(outcome_short, exposure, model, label, per_days, full_estimate, p_state, n_states, same_sign, p_below_05, min_estimate, max_estimate)]
    v <- ocn$poverty[, .(outcome_short, exposure, model, low_estimate, low_p, high_estimate, high_p, difference_p)]
    d <- merge(l, v, by = c("outcome_short", "exposure", "model"), all = TRUE)
    d <- d[, .(Outcome = outcome_short, Exposure = paste0(label, ", ", oc_per(per_days)),
               `All districts` = signif(full_estimate, 2), `p, clustered by state` = signif(p_state, 2),
               `Range leaving out one state` = sprintf("%.2g to %.2g", min_estimate, max_estimate),
               `Same sign` = sprintf("%d of %d", same_sign, n_states), `p < 0.05` = sprintf("%d of %d", p_below_05, n_states),
               `Lower poverty` = sprintf("%.2g (p=%.2g)", low_estimate, low_p), `Higher poverty` = sprintf("%.2g (p=%.2g)", high_estimate, high_p),
               `Difference p` = fifelse(difference_p < 0.001, "<0.001", as.character(signif(difference_p, 2))))]
    datatable(d[order(match(Outcome, oc_outcomes))], rownames = FALSE, class = "compact stripe", options = list(dom = "t", pageLength = 30, scrollX = TRUE))
  })
  output$dl_page_oc_robust <- page_download(c("Scores and absence: placebo test with next-year hazard days", "Scores and absence: leave one state out",
                                              "Scores and absence: lower- and higher-poverty districts"))

  output$oc_pm_plot <- renderPlot({
    req(input$oc_pm_product, input$oc_pm_spec)
    d <- ocn$pm25[product == input$oc_pm_product & spec == input$oc_pm_spec & model %in% c("one PM2.5 measure per model", "adjusted for smoke days")]
    validate(need(nrow(d) > 0, "This model was not run for this specification."))
    d <- oc_nat_rows(d, "")
    d[, group := fifelse(model == "adjusted for smoke days", "Adjusted for smoke days", "PM₂.₅ alone")]
    d[, group := factor(group, levels = c("PM₂.₅ alone", "Adjusted for smoke days"))]
    setorder(d, group)
    oc_coef_plot(d[order(match(outcome_short, oc_outcomes))], colours = c("PM₂.₅ alone" = "#1f5f8b", "Adjusted for smoke days" = "#7fb2d5"))
  }, res = 96)
  pm_spec_labels <- c("main" = "Main: whole school year", "September-May days" = "September to May days only",
                      "cluster by state" = "Standard errors clustered by state",
                      "without 2016-17" = "Without 2016-17 (absence)", "adds 2020-21" = "Adds 2020-21 (absence)",
                      "without flagged states" = "Without states with reported data problems (absence)",
                      "without flagged and other doubtful states" = "Also without Arkansas, Idaho and Wyoming (absence)",
                      "2017-18 from the EDFacts district file" = "2017-18 from the EDFacts district file (absence)",
                      "same school years as USHighPM2.5" = "Same school years as USHighPM2.5",
                      "same school years as USHighPM2.5, cluster by state" = "Same school years as USHighPM2.5, clustered by state")
  observeEvent(input$oc_pm_product, {
    sp <- unique(ocn$pm25[product == input$oc_pm_product, spec])
    sp <- c(intersect(names(pm_spec_labels), sp), setdiff(sp, names(pm_spec_labels)))
    sel <- if (!is.null(input$oc_pm_spec) && input$oc_pm_spec %in% sp) input$oc_pm_spec else "main"
    updateSelectInput(session, "oc_pm_spec", choices = setNames(sp, oc_lab(sp, pm_spec_labels)), selected = sel)
  })
  output$oc_pm_placebo_table <- renderDT({
    req(input$oc_pm_product)
    d <- ocn$pm25_placebo[product == input$oc_pm_product & spec == "with next-year PM2.5"]
    d <- dcast(d, outcome_short + label + per_days ~ fifelse(timing == "this year", "this", "next"), value.var = c("estimate", "p", "q_bh"))
    d <- d[order(match(outcome_short, oc_outcomes)), .(Outcome = outcome_short, Measure = nice_units(oc_row(label, per_days)),
      `This year` = sprintf("%.2g (p=%.2g)", estimate_this, p_this), `Next year (placebo)` = sprintf("%.2g (p=%.2g)", estimate_next, p_next), `Next year, adjusted p` = signif(q_bh_next, 2))]
    datatable(d, rownames = FALSE, class = "compact stripe", options = list(dom = "t", pageLength = 30, scrollX = TRUE))
  })
  output$dl_page_oc_pm <- page_download(c("Scores and absence: daily PM₂.₅", "Scores and absence: placebo test with next-year PM₂.₅", "Scores and absence: daily PM₂.₅, leave one state out"))

  co_specs <- unique(occ$models$spec)
  co_spec_labels <- c(main = "Main", "weekdays only" = "Weekdays only", "whole school year (Jul-Jun)" = "Whole school year, July to June",
                      "without 2019-20 and 2020-21 (pandemic)" = "Absence without 2019-20 and 2020-21", "adds 2020-21" = "Chronic absence adds 2020-21",
                      "pre-pandemic (2015-2019)" = "CMAS before the pandemic, 2015-2019", unweighted = "CMAS unweighted",
                      "without 2021 (reduced testing)" = "CMAS without 2021 (reduced testing)")
  updateSelectInput(session, "oc_co_spec", choices = setNames(co_specs, oc_lab(co_specs, co_spec_labels)), selected = "main")
  co_rows <- function(d) {
    d[, `:=`(row = oc_row(exposure_label, per_days), facet = oc_co_outcomes[outcome])]
    d[order(match(outcome, names(oc_co_outcomes)))]
  }
  output$oc_co_plot <- renderPlot({
    req(input$oc_co_spec)
    fam <- c(single = "Single hazard", joint = "Hazards together", count = "Days by number of hazards", combination = "Combination beyond each hazard")
    d <- occ$models[spec == input$oc_co_spec & family %in% names(fam) & !is.na(per_days)]
    validate(need(nrow(d) > 0, "No results for this specification."))
    d <- co_rows(d)[, group := factor(fam[family], levels = fam)]
    setorder(d, group)
    oc_coef_plot(d, colours = setNames(oc_cols[1:4], fam), legend = FALSE, grid = TRUE)
  }, res = 96)
  output$oc_co_mod_plot <- renderPlot({
    req(input$oc_co_modifier)
    d <- occ$models[spec == "main" & family == "modifier" & modifier == input$oc_co_modifier & term != "difference (with - without)" & !is.na(per_days)]
    validate(need(nrow(d) > 0, "No results for this building feature."))
    qd <- occ$models[spec == "main" & family == "modifier" & modifier == input$oc_co_modifier & term == "difference (with - without)", .(outcome, exposure, qd = q_bh)]
    d <- merge(d[, !"q_bh"], qd, by = c("outcome", "exposure"), all.x = TRUE)
    d[, q_bh := fifelse(term == "with feature", qd, NA_real_)]
    d <- co_rows(d)[, group := fifelse(term == "with feature", paste("With:", tolower(input$oc_co_modifier)), "Without")]
    d[, group := factor(group, levels = c("Without", paste("With:", tolower(input$oc_co_modifier))))]
    setorder(d, group)
    oc_coef_plot(d, colours = setNames(c("#7fb2d5", "#d95f02"), levels(d$group)))
  }, res = 96)
  output$oc_co_pm_plot <- renderPlot({
    validate(need(nrow(occ$pm25) > 0, "The Colorado PM₂.₅ results are not available yet."))
    d <- occ$pm25[spec == "main" & family %in% c("pm25_single", "pm25_smoke_adj")]
    co_pm_outcome <- c("Chronic absenteeism (% of students)" = "Chronic absence", "Absence rate (% of possible days)" = "Absence rate (CDE)")
    d <- d[order(match(product, c("ushighpm25", "globalhighpm25")), -grepl("Chronic", outcome_label))]
    d[, `:=`(row = oc_row(exposure_label, per_days), facet = paste0(oc_lab(outcome_label, co_pm_outcome), ", ", c(ushighpm25 = "USHighPM2.5", globalhighpm25 = "GlobalHighPM2.5")[product], ", percentage points"),
             group = fifelse(family == "pm25_smoke_adj", "Adjusted for smoke days", "PM₂.₅ alone"))]
    d[, group := factor(group, levels = c("PM₂.₅ alone", "Adjusted for smoke days"))]
    setorder(d, group)
    oc_coef_plot(d, ncol = 3, colours = c("PM₂.₅ alone" = "#1f5f8b", "Adjusted for smoke days" = "#7fb2d5"))
  }, res = 96)
  output$dl_page_oc_co <- page_download(c("Scores and absence: Colorado school models", "Scores and absence: Colorado daily PM₂.₅", "Scores and absence: Colorado building differences with separate year effects"))
}
