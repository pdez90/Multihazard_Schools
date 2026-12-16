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
    (if (grid) facet_grid(group ~ facet, scales = "free", space = "free_y", labeller = label_wrap_gen(30))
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
  "CRDC years only (2013-14, 2015-16, 2017-18)" = "CRDC years only (absence)",
  "EDFacts years only (2021-22, 2022-23)" = "EDFacts years only (absence)",
  "adds 2020-21" = "Adds 2020-21 (absence)",
  "smoke above 5 µg/m³" = "Smoke days above 5 µg/m³ instead of any smoke"
)

oc_mix_labels <- c("main: five hazards" = "Main: all five hazards", "cluster by state" = "Standard errors clustered by state",
                   "September-May days" = "September to May days only", "without ozone" = "Four hazards, without ozone",
                   "heat, smoke and ozone only" = "Heat, smoke and ozone only")
oc_lab <- function(x, labs) ifelse(x %in% names(labs), labs[x], x)

oc_co_outcomes <- c(cmas = "CMAS score, points", absence = "Absence rate, percentage points", chronic = "Chronic absence (CRDC), percentage points")

# ------------------------------------------------------------
# Text
# ------------------------------------------------------------
oc_found_text <- c(
  "Days when heat and wildfire smoke occurred together were associated with lower reading scores, especially in higher-poverty districts. Days with exactly two hazards were also associated with lower reading scores, although that association appears only in lower-poverty districts and weakens without California. Both pass the placebo test and hold when we leave out any one state.",
  "Ozone days were associated with higher math scores and more chronic absence. The absence association fails the placebo test, and both associations change sign between lower- and higher-poverty districts, so we do not interpret them as effects of ozone.",
  "Daily PM₂.₅ gives the clearest absence result. Under USHighPM2.5, each 1 µg/m³ higher school-year mean was associated with 0.41 percentage points more chronic absence. GlobalHighPM2.5 gives a similar 0.44 over the same school years, and that estimate still holds with errors clustered by state. When GlobalHighPM2.5 adds 2021-22, the estimate falls to 0.24, and none of its absence estimates over 2014-2022 hold once errors are clustered by state. PM₂.₅ has not yet faced the placebo test.",
  "In Colorado, where we can measure hazards at each school and link them to its building records, no hazard shows a clear association with test scores, absence or chronic absence, and schools without central cooling fare no worse."
)

oc_co_text <- "Colorado lets us look below the district. We counted hazard days at each school's own location during the school year (15 August to 31 May for attendance, and to 15 April for the spring CMAS tests) and compared each school with itself across years. The models cover CMAS math and reading scores for grades 3 to 8 (2015-2019 and 2021-2023), CDE absence rates (2019-20 to 2022-23) and CRDC chronic absenteeism (2013-14, 2015-16 and 2017-18). No hazard shows a link that holds after correcting for multiple tests. Ozone days come closest, with about 1.1 percentage points more chronic absence per day (95% CI 0.15 to 2.0, adjusted p = 0.16). We also asked whether hazards hit harder in buildings without central cooling, with worse HVAC or facility condition, or built before 1970, using the state's facility assessment and HVAC inventory. None of these features made the hazard links clearly stronger, and in the main models no difference between buildings holds after correcting for multiple tests. One check runs against expectation. Before the pandemic (CMAS 2015-2019), schools without central cooling scored higher than cooled schools on hotter, ozone and multi-hazard days, by about 1.3 points per 10 days at or above 90 F, 1.9 points per ozone day and 1.3 points per day with two or more hazards (adjusted p of 0.02 or less). The main models and the other checks show no such difference, and the HVAC inventory was recorded after these years, so we do not read it as a benefit of going without cooling. Daily PM₂.₅ shows no link with chronic absence or absence rates either, under USHighPM2.5 or GlobalHighPM2.5. In-session heat is rare in Colorado and the attendance years include the pandemic, so these checks have limited power."

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
oc_panel <- function() {
  if (!has_outcomes) return(NULL)
  single_specs <- intersect(names(oc_spec_labels), unique(ocn$single$spec))
  pm_products <- intersect(c("ushighpm25", "globalhighpm25"), unique(ocn$pm25$product))
  pm_prod_names <- c(ushighpm25 = "USHighPM2.5 (main)", globalhighpm25 = "GlobalHighPM2.5")
  nav_panel(
    "Test scores and absenteeism", value = "outcomes",
    page_intro("Are climate hazards associated with lower test scores and higher absenteeism?", label = "Exploratory analysis",
      p("We examined whether students performed differently in years when their school districts experienced more environmental hazards. We compared changes within each district over time while accounting for statewide changes in the same year."),
      p("Most associations were small or sensitive to additional statistical checks. Two findings were more consistent across the analyses, including an association between simultaneous heat and wildfire smoke exposure and lower reading scores.")),
    caveat_box(strong("Exploratory analysis. "), "These results go beyond the main study and are not among its central findings. They describe associations and cannot show that hazards cause changes in learning or attendance."),
    section_head("How reliable are these associations?"),
    div(class = "page-lede", style = "max-width: 62rem;",
        p("As a check, we examined whether hazards occurring in the following year predicted current educational outcomes. They did so in 12 of 42 comparisons, where about 2 would be expected by chance. This suggests that other changes occurring alongside environmental hazards may explain some of the observed associations. The Reliability checks tab below shows each comparison.")),
    section_head("What did we find?"),
    div(class = "page-lede", style = "max-width: 62rem;", lapply(oc_found_text, p)),
    note("Test scores come from the Stanford Education Data Archive (2011-2023). Chronic absenteeism comes from the Civil Rights Data Collection and EDFacts (2013-14 to 2022-23). ", calendar_note),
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
            note("Scores are SEDA 2025.2 district averages across grades 3 to 8 on its cohort-standardized scale, in standard deviations of the national distribution of student scores. Chronic absence is the percentage of students who missed at least 10% of school days, from CRDC (2013-14, 2015-16, 2017-18) and EDFacts (2021-22, 2022-23)."),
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
             note("Each model enters this year's hazard days and next year's together. Next year's days cannot affect this year's students, so a clear estimate for them means the model picks up something else that moves with hazards over time. Next year's days predict this year's outcomes in 12 of 42 tests, where about 2 would be expected by chance. The q-value beside each pair belongs to next year's days."),
             plotOutput("oc_placebo_plot", height = "760px")),
        card(card_header("Leaving out one state at a time, and splitting by child poverty"),
             note("For the findings that looked strongest in the main models, we re-ran each model 51 times, leaving out one state each time, and then separately for districts below and above the median child poverty rate."),
             DTOutput("oc_robust_table"),
             downloadLink("dl_page_oc_robust", "Download these results (CSV)"))
      ),
      nav_panel(
        "Daily PM₂.₅",
        layout_sidebar(
          sidebar = sidebar(
            width = 320,
            selectInput("oc_pm_product", "PM₂.₅ product", setNames(pm_products, pm_prod_names[pm_products])),
            selectInput("oc_pm_spec", "Specification", NULL),
            note("Daily total PM₂.₅, averaged over each district, from two products by the same team on a 1 km grid. USHighPM2.5 (Wei et al. 2023, The Lancet Planetary Health) ends in 2020, which leaves test scores for 2011-2019 and the three CRDC years for chronic absence. GlobalHighPM2.5 (Wei et al. 2023, Nature Communications) reaches 2022 and adds 2022 scores and the 2021-22 EDFacts absence year. Its days run on UTC. The same-years specification limits it to USHighPM2.5's school years, so the two products can be compared on one sample."),
            note("We count days above 35 µg/m³, the EPA 24-hour standard, and above 15 µg/m³, the WHO 2021 24-hour guideline, and take the school-year mean. Because total PM₂.₅ includes wildfire smoke, we model it on its own and then adjust for smoke days, rather than adding it to the hazard counts. PM₂.₅ has not yet faced the placebo test on the Reliability checks tab."),
            bh_note
          ),
          plotOutput("oc_pm_plot", height = "460px"),
          note("NACR, the third PM₂.₅ product on the PM₂.₅ data page, is left out here because its provider limits it to research use."),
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
            note("Hazards are measured at each campus point: extreme heat days (the campus's own 95th percentile and at least 90 F), days at or above 90 F, smoke days, days with eight-hour ozone at or above 70 ppb and wildfire burn zones within 1 km. Models include school and year fixed effects (school by subject by grade for CMAS) with standard errors clustered by district. Burn zones are too rare near schools to model except for chronic absence."),
            note("Building features come from the Colorado Department of Education's statewide facility assessment and HVAC inventory, which date from about 2020 to 2024. Cooling added during the study years is not dated, which would push the cooling difference toward zero.")
          ),
          card(card_header("Hazard days and school outcomes"), plotOutput("oc_co_plot", height = "720px"),
               note("Single hazards enter one model each. Hazards together enter one model. Combinations show what days with both hazards add beyond each hazard's own days.")),
          card(card_header("Does the link differ by building?"), plotOutput("oc_co_mod_plot", height = "500px"),
               note("Each hazard is interacted with the building feature. The q-value labels the difference between buildings with and without the feature.")),
          card(card_header("Daily PM₂.₅ and absence"), plotOutput("oc_co_pm_plot", height = "330px"),
               note("PM₂.₅ is taken at each campus point. CRDC chronic absence covers 2013-14, 2015-16 and 2017-18 at 1,416 schools under both products. CDE absence rates (2019-20 to 2021-22, 1,433 schools) appear under GlobalHighPM2.5 only, because USHighPM2.5 ends in 2020. Those absence years include the pandemic.")),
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
  "Scores and absence: Colorado school models" = function() occ$models,
  "Scores and absence: Colorado daily PM₂.₅" = function() occ$pm25,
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
    l <- ocn$loso[, .(outcome_short, exposure, model, label, per_days, full_estimate, n_states, same_sign, p_below_05, min_estimate, max_estimate)]
    v <- ocn$poverty[, .(outcome_short, exposure, model, low_estimate, low_p, high_estimate, high_p, difference_p)]
    d <- merge(l, v, by = c("outcome_short", "exposure", "model"), all = TRUE)
    d <- d[, .(Outcome = outcome_short, Exposure = paste0(label, ", ", oc_per(per_days)),
               `All districts` = signif(full_estimate, 2),
               `Range leaving out one state` = sprintf("%.2g to %.2g", min_estimate, max_estimate),
               `Same sign` = sprintf("%d of %d", same_sign, n_states), `p < 0.05` = sprintf("%d of %d", p_below_05, n_states),
               `Lower poverty` = sprintf("%.2g (p=%.2g)", low_estimate, low_p), `Higher poverty` = sprintf("%.2g (p=%.2g)", high_estimate, high_p),
               `Difference p` = signif(difference_p, 2))]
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
                      "same school years as USHighPM2.5" = "Same school years as USHighPM2.5",
                      "same school years as USHighPM2.5, cluster by state" = "Same school years as USHighPM2.5, clustered by state")
  observeEvent(input$oc_pm_product, {
    sp <- unique(ocn$pm25[product == input$oc_pm_product, spec])
    sp <- c(intersect(names(pm_spec_labels), sp), setdiff(sp, names(pm_spec_labels)))
    sel <- if (!is.null(input$oc_pm_spec) && input$oc_pm_spec %in% sp) input$oc_pm_spec else "main"
    updateSelectInput(session, "oc_pm_spec", choices = setNames(sp, oc_lab(sp, pm_spec_labels)), selected = sel)
  })
  output$dl_page_oc_pm <- page_download("Scores and absence: daily PM₂.₅")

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
    co_pm_outcome <- c("Chronic absenteeism (% of students, CRDC)" = "Chronic absence (CRDC)", "Absence rate (% of possible days)" = "Absence rate (CDE)")
    d <- d[order(match(product, c("ushighpm25", "globalhighpm25")), -grepl("Chronic", outcome_label))]
    d[, `:=`(row = oc_row(exposure_label, per_days), facet = paste0(oc_lab(outcome_label, co_pm_outcome), ", ", c(ushighpm25 = "USHighPM2.5", globalhighpm25 = "GlobalHighPM2.5")[product], ", percentage points"),
             group = fifelse(family == "pm25_smoke_adj", "Adjusted for smoke days", "PM₂.₅ alone"))]
    d[, group := factor(group, levels = c("PM₂.₅ alone", "Adjusted for smoke days"))]
    setorder(d, group)
    oc_coef_plot(d, ncol = 3, colours = c("PM₂.₅ alone" = "#1f5f8b", "Adjusted for smoke days" = "#7fb2d5"))
  }, res = 96)
  output$dl_page_oc_co <- page_download(c("Scores and absence: Colorado school models", "Scores and absence: Colorado daily PM₂.₅"))
}
