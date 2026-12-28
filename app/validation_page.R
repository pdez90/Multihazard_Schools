# "EPA standards" page: how the pollution datasets compare with each other and with EPA's
# regulatory data (design values, nonattainment areas and exceptional events). Sourced by app.R.
# Reads data/validation.rds, built by R/22_build_validation_app_data.R. That script drops NACR
# and the Anenberg NO2 data, so neither appears here. The page is left out when the file is missing.

has_validation <- file.exists(dd("validation.rds"))
if (has_validation) va <- readRDS(dd("validation.rds"))

va_prod <- c(ushighpm25 = "USHighPM2.5", globalhighpm25 = "GlobalHighPM2.5", sedac_di = "SEDAC PM₂.₅",
             ozone_liu = "Liu et al. ozone", sedac_no2 = "SEDAC NO₂", ait = "AiT NO₂", sedac = "SEDAC NO₂",
             "EPA county design value" = "EPA county design value")
va_place <- c(monitor_cell = "Grid cell at the monitor", district_mean = "District average",
              district_highest_cell = "District's highest cell")
va_place_cols <- c("Grid cell at the monitor" = "#1f5f8b", "District average" = "#d95f02", "District's highest cell" = "#1b9e77")
va_std <- c("PM₂.₅ 24-hour standard, 35 µg/m³" = "pm25_daily|35",
            "PM₂.₅ annual standard, 9 µg/m³ (2024)" = "pm25_annual|9",
            "PM₂.₅ annual standard, 12 µg/m³ (2012)" = "pm25_annual|12",
            "PM₂.₅ annual standard, 15 µg/m³ (1997)" = "pm25_annual|15",
            "Ozone 8-hour standard, 70 ppb (2015)" = "o3|70",
            "Ozone 8-hour standard, 75 ppb (2008)" = "o3|75")
va_split <- function(s) { p <- strsplit(s, "|", fixed = TRUE)[[1]]; list(std = p[1], limit = as.numeric(p[2])) }
va_unit <- function(std) if (grepl("^o3", std)) "ppb" else "µg/m³"
va_class_lab <- c(both_above = "Both above the standard", both_below = "Both at or below the standard",
                  product_only = "Dataset above, EPA not", epa_only = "EPA above, dataset not")
va_class_cols <- c("Both above the standard" = "#1b7837", "Both at or below the standard" = "#762a83",
                   "Dataset above, EPA not" = "#a6dba0", "EPA above, dataset not" = "#f1b6da")
va_na_std <- c(pm25_2006 = "PM₂.₅ 24-hour<br>35 µg/m³ (2006)", pm25_1997 = "PM₂.₅ annual<br>15 µg/m³ (1997)",
               pm25_2012 = "PM₂.₅ annual<br>12 µg/m³ (2012)", o3_2008 = "Ozone<br>75 ppb (2008)", o3_2015 = "Ozone<br>70 ppb (2015)")
va_pct <- function(x) sprintf("%.0f%%", 100 * x)

if (has_validation) {
  va_site_get <- function(std_, lim, prod, place_, col) va$site[std == std_ & limit == lim & product == prod & place == place_][[col]][1]
  va_cls <- function(std_, lim, prod, place_) va$county_class[std == std_ & limit == lim & product == prod & place == place_]
  va_auc <- function(stdn, prod, place_ = "mean_v") va$nonattainment[standard == stdn & product == prod & place == place_]$auc[1]
  # numbers quoted in the text
  va_k <- function(p, s = "pm25_daily", l = 35) sprintf("%.2f", va_site_get(s, l, p, "monitor_cell", "kappa"))
  va_r <- function(p, s = "pm25_daily", l = 35) sprintf("%.2f", va_site_get(s, l, p, "monitor_cell", "r"))
  va_sens <- function(p, place_, s = "pm25_daily", l = 35) va_pct(va_site_get(s, l, p, place_, "sensitivity"))
  c9 <- va_cls("pm25_annual", 9, "ushighpm25", "district_mean")
  o70m <- va_cls("o3", 70, "ozone_liu", "district_mean"); o70x <- va_cls("o3", 70, "ozone_liu", "district_highest_cell")
  ev <- va$events_flagged; evh <- va$events_high; evd <- va$events_concurred
  ev_share <- function(par_, grp, col = "main smoke > 0") ev[par == par_ & group == grp][[col]][1]
  evh_get <- function(par_, col) evh[par == par_][[col]][1]
  evd_get <- function(pol, col) evd[event_name == "ALL" & pollutant == pol][[col]][1]
  pm_pair <- function(a_, b_, col, tab = va$pm_pairs) { r <- tab[(a == a_ & b == b_) | (a == b_ & b == a_)]; r[[col]][1] }
  pm_kap <- function(a_, b_, cut_) { r <- va$pm_days[((a == a_ & b == b_) | (a == b_ & b == a_)) & cut == cut_]; r$kappa[1] }
}

va_panel <- function() {
  if (!has_validation) return(NULL)
  nav_panel(
    "EPA standards and nonattainment", value = "cmp_epa",
    page_intro("How do the datasets compare with EPA's own air quality data?",
      p(sprintf("EPA judges whether a place meets a health-based air quality standard by its design value, a statistic built from several years of readings at the worst monitor in an area. At the grid cell that holds each monitor, our main PM₂.₅ dataset reproduces those design values closely, with a kappa of %s for exceedances of the 24-hour standard, and Liu et al. ozone correlates with them at %s.",
                va_k("ushighpm25"), va_r("ozone_liu", "o3", 70))),
      p(sprintf("The part of a district we compare matters as much as the dataset. A district's average finds only %s of the PM₂.₅ exceedances that a monitor inside it records, while its highest grid cell finds %s. The highest cell overshoots, however, and %s of the exceedances it flags are not in EPA's values. This follows the pattern Holloway et al. (2026) report for counties, where a high percentile of grid cells matched EPA best.",
                va_sens("ushighpm25", "district_mean"), va_sens("ushighpm25", "district_highest_cell"), va_pct(1 - va_site_get("pm25_daily", 35, "ushighpm25", "district_highest_cell", "ppv")))),
      p(sprintf("USHighPM2.5 and Liu et al. ozone separate districts inside EPA nonattainment areas from the rest about as well as EPA's own county design values do, although that benchmark covers only districts in counties with monitors. SEDAC PM₂.₅ does less well. Our main smoke data finds smoke on %s of the days that states flagged for wildfire at PM₂.₅ monitors.",
                va_pct(ev_share(88101, "wildfire code (any)"))))),

    section_head("How did we compare them?"),
    layout_columns(
      col_widths = c(7, 5),
      card(tags$dl(class = "small mb-0",
        tags$dt("Design values"),
        tags$dd("EPA publishes a design value for each monitor and county. For PM₂.₅ the 24-hour value is the 98th percentile of daily readings and the annual value is the annual mean, each averaged over three years. For ozone it is the fourth-highest daily maximum 8-hour average, also averaged over three years. We built the same statistics from each gridded dataset and compared them with EPA's values for 2012 to 2023."),
        tags$dt("Three places to read a dataset"),
        tags$dd("We read each dataset at the grid cell that holds the monitor, at the average of the district that holds the monitor, and at that district's highest cell. The first tests the dataset itself. The other two test the district values we use in the analysis."),
        tags$dt("Counties"),
        tags$dd("EPA assigns a county the design value of its worst monitor. We gave each county the value of its highest district and sorted every county-year into four groups, as Acker et al. (2026) did: both above the standard, both at or below it, the dataset above while EPA is not, and EPA above while the dataset is not."),
        tags$dt("Nonattainment areas"),
        tags$dd("We marked a district as nonattainment in a year when part of it lay inside an EPA nonattainment area. The area under the ROC curve (AUC) then measures how well a dataset's three-year value ranks those districts above the rest. An AUC of 1 separates them perfectly and 0.5 does no better than chance."),
        tags$dt("Exceptional events"),
        tags$dd("States can flag monitor days affected by wildfire and ask EPA to leave them out of design values. We checked how often our smoke data finds smoke on those days, and on the days EPA formally agreed to exclude."))),
      caveat_box(
        h5("Read these comparisons with care"),
        tags$ul(class = "small mb-0",
          tags$li("These are not independent tests. Most of the datasets were trained on the same EPA monitors, so they agree with them best where the monitors are."),
          tags$li("EPA's design values leave out days it accepted as exceptional events, which are often smoke days. The datasets keep them."),
          tags$li("Design values average three years, so neighboring years share data and the county-years are not independent."),
          tags$li("Agreement on a standard depends on how many places sit near it. A small error flips a county that sits close to the line."),
          tags$li("We show national summaries and county design values, and no district values. Results for NACR, a model limited to research use, stay out of this page.")))),

    section_head("Do the datasets reproduce EPA design values?",
                 "Each bar compares a dataset with EPA's monitor design values for every monitor-year. Kappa measures agreement on which monitor-years exceed the standard, beyond what chance would give."),
    card(layout_columns(col_widths = c(6, 6),
           selectInput("va_std", "Standard", va_std, "pm25_daily|35"),
           selectInput("va_metric", "Measure", c("Agreement on exceedances (kappa)" = "kappa", "Share of EPA exceedances the dataset finds (sensitivity)" = "sensitivity",
                                                  "Share of other monitor-years the dataset also clears (specificity)" = "specificity", "Correlation with the design value (r)" = "r"), "kappa")),
         plotlyOutput("va_site", height = "340px"),
         note("Hover over a bar for the correlation, the average difference from EPA and the number of monitor-years. SEDAC PM₂.₅ covers 2010-2016 and USHighPM2.5 ends in 2020, so the datasets cover different years.")),
    layout_columns(col_widths = c(6, 6),
      div(class = "pt-2", p(sprintf("At the monitor's own grid cell, USHighPM2.5 agrees with EPA on exceedances of the 24-hour standard with a kappa of %s, SEDAC with %s and GlobalHighPM2.5 with %s. Liu et al. ozone correlates almost perfectly with ozone design values but runs about 2 ppb low, so it finds %s of the monitor-years above 70 ppb.",
                                    va_k("ushighpm25"), va_k("sedac_di"), va_k("globalhighpm25"), va_sens("ozone_liu", "monitor_cell", "o3", 70)))),
      div(class = "pt-2", p(sprintf("A district average smooths away the worst spot, which is where EPA places its monitors. Moving from the district average to the district's highest cell raises the share of ozone exceedances found from %s to %s. For GlobalHighPM2.5 the highest cell overshoots, because a single noisy cell can sit far above its neighbors.",
                                    va_sens("ozone_liu", "district_mean", "o3", 70), va_sens("ozone_liu", "district_highest_cell", "o3", 70))))),

    section_head("Do the datasets and EPA agree on which counties exceed a standard?",
                 "Each point is a county in one year. The county's EPA design value sits on the horizontal axis and the dataset's value for the county's highest district sits on the vertical axis."),
    card(layout_columns(col_widths = c(4, 4, 4),
           selectInput("va_cstd", "Standard", va_std, "pm25_annual|9"),
           selectInput("va_cprod", "Dataset", c("USHighPM2.5" = "ushighpm25", "GlobalHighPM2.5" = "globalhighpm25", "SEDAC PM₂.₅" = "sedac_di", "Liu et al. ozone" = "ozone_liu"), "ushighpm25"),
           selectInput("va_cplace", "District value", c("District average" = "district_mean", "District's highest cell" = "district_highest_cell"), "district_mean")),
         layout_columns(col_widths = c(6, 6),
           plotlyOutput("va_county_scatter", height = "400px"),
           plotlyOutput("va_classes", height = "400px")),
         note("The dashed lines mark the standard. The right panel sorts county-years into the four groups Acker et al. (2026) used, for every dataset and both district values. Ozone applies only to Liu et al. and PM₂.₅ only to the three PM₂.₅ datasets, so the dataset list follows the standard.")),
    p(class = "pt-2", sprintf("Against the 2024 annual PM₂.₅ standard of 9 µg/m³, USHighPM2.5 district averages and EPA design values disagree about as often as satellite data and monitors did in Acker et al. (2026), in %s of our county-years against 18%% of their counties. The dataset is the higher of the two in %s of our disagreements against 46%% in theirs. Both sources agree that the county exceeds the standard in %s of our county-years against 12%% of their counties, and that it meets it in %s against 70%%. Acker et al. used 2021-2023 design values and each county's 90th percentile grid cell, while we use 2012-2020 and each county's highest district average, so the two comparisons differ in years and method.",
                              va_pct((c9$product_only + c9$epa_only) / c9$n), va_pct(c9$product_only / (c9$product_only + c9$epa_only)), va_pct(c9$both_above / c9$n), va_pct(c9$both_below / c9$n))),
    p(sprintf("For ozone at 70 ppb, Liu et al. district averages almost never place a county above the standard when EPA does not, but they miss %s of the county-years that EPA places above it. Using each district's highest cell brings both kinds of disagreement into balance and cuts total disagreement from %s to %s.",
              va_pct(o70m$epa_only / (o70m$epa_only + o70m$both_above)), va_pct((o70m$product_only + o70m$epa_only) / o70m$n), va_pct((o70x$product_only + o70x$epa_only) / o70x$n))),

    section_head("Do the datasets pick out nonattainment areas?",
                 "Each bar shows how well a three-year value separates districts inside EPA nonattainment areas from the rest, across 2012-2023. EPA's own county design value gives a benchmark."),
    layout_columns(col_widths = c(7, 5),
      card(radioButtons("va_naplace", NULL, c("District average" = "mean_v", "District's highest cell" = "maxcell_v"), "mean_v", inline = TRUE),
           plotlyOutput("va_nonatt", height = "340px")),
      div(class = "pt-2",
          p(sprintf("District averages from USHighPM2.5 separate districts in PM₂.₅ nonattainment areas almost as well as EPA's county design values do, with an AUC of %.2f for the 2012 annual standard against EPA's %.2f. Liu et al. ozone reaches %.2f for the 2015 ozone standard, close to EPA's %.2f.",
                    va_auc("pm25_2012", "ushighpm25"), va_auc("pm25_2012", "EPA county design value"), va_auc("o3_2015", "ozone_liu"), va_auc("o3_2015", "EPA county design value"))),
          p(sprintf("Few nonattainment districts actually exceed the standard in a given year. Only %s of districts in 2015 ozone nonattainment areas have a Liu et al. district average above 70 ppb, because an area's status follows its worst monitor and stays in place for years after the air improves.",
                    va_pct(va$nonattainment[standard == "o3_2015" & product == "ozone_liu" & place == "mean_v"]$share_nonattainment_over[1]))))),

    section_head("How do the datasets compare with each other?",
                 "District-year annual means and district-days above each threshold, for 2010-2016, the years all three PM₂.₅ datasets share."),
    layout_columns(col_widths = c(7, 5),
      card(tableOutput("va_pairs"),
           note("Kappa compares the days each dataset places above the threshold in each district. The bias is the first dataset's average minus the second's.")),
      div(class = "pt-2",
          p(sprintf("USHighPM2.5 and SEDAC agree most closely, with annual district means that correlate at %.2f and differ by %.1f µg/m³ on average. GlobalHighPM2.5 runs about %.1f µg/m³ higher than USHighPM2.5 and agrees less on which days exceed 35 µg/m³.",
                    pm_pair("ushighpm25", "sedac_di", "r"), abs(pm_pair("ushighpm25", "sedac_di", "bias")), abs(pm_pair("ushighpm25", "globalhighpm25", "bias")))),
          p(sprintf("The datasets disagree far more on single days than on annual means. Even the closest pair reaches a kappa of only %.2f for days above 35 µg/m³, because such days are rare and a small shift moves a day across the line.", pm_kap("ushighpm25", "sedac_di", 35))),
          p(sprintf("For nitrogen dioxide, AiT annual means correlate with EPA monitors at %.2f. SEDAC NO₂ reports the annual mean of each day's 1-hour maximum, so it sits well above AiT but still correlates with it at %.2f across district-years. No EPA monitor exceeded the 1-hour NO₂ standard of 100 ppb in 2010-2023, and no district average did in 2012-2016, the years our 1-hour data cover.",
                    va$no2_monitor[product == "ait" & monitor_metric == "annual_mean"]$r[1], va$no2_pairs$r[1])))),

    section_head("Does our smoke data line up with exceptional events?",
                 "Share of monitor days with smoke in our main smoke data (Childs et al.), by how the state flagged the day, 2010-2023."),
    layout_columns(col_widths = c(7, 5),
      card(plotlyOutput("va_events", height = "340px"),
           note("EPA's daily event flag covers whole seasons at many filter monitors, so we used the fire codes in the hourly files. A day counts as smoky when smoke PM₂.₅ is above zero, which includes very light smoke.")),
      div(class = "pt-2",
          p(sprintf("Our smoke data finds smoke on %s of the days states coded as wildfire at PM₂.₅ monitors and %s at ozone monitors, against about %s of days with no flag. On days above the 24-hour PM₂.₅ standard, %s of flagged days have smoke, but states flagged only %s of the smoky high days.",
                    va_pct(ev_share(88101, "wildfire code (any)")), va_pct(ev_share(44201, "wildfire code (any)")), va_pct(ev_share(88101, "no event flag")),
                    va_pct(evh_get(88101, "smoke_given_flagged")), va_pct(evh_get(88101, "flagged_given_smoke")))),
          p(sprintf("For ozone the link is weaker. States flagged only %s of the smoky days above 70 ppb. They tend to flag a day only when it could change whether an area meets the standard, so most smoky days go unflagged.", va_pct(evh_get(44201, "flagged_given_smoke")))),
          p(sprintf("In the decisions EPA has posted, it agreed to exclude %d PM₂.₅ monitor-days and %d ozone monitor-days because of fires. Our data has smoke on %s and %s of them. The ozone misses fall in Maryland and Nevada, where thin, aged smoke from distant fires can raise ozone with no plume visible from space.",
                    evd_get("PM2.5", "monitor_days"), evd_get("ozone", "monitor_days"), va_pct(evd_get("PM2.5", "smoke_gt0")), va_pct(evd_get("ozone", "smoke_gt0")))))),
    section_head("Compare your own dataset",
                 "Upload a file of your own estimates to see how they compare with EPA's county design values or with the district values on this site. Your file is sent to this site's server for this session only, and the app does not keep a copy."),
    card(layout_columns(col_widths = c(4, 4, 4),
           radioButtons("vu_level", "Your file has one row per", c("County and year (compare with EPA)" = "county", "School district and year (compare with this site)" = "district"), "county"),
           uiOutput("vu_target_ui"),
           div(fileInput("vu_file", "CSV file", accept = c(".csv", "text/csv")),
               downloadLink("vu_template", "Download a template"))),
         uiOutput("vu_status"),
         layout_columns(col_widths = c(6, 6),
           plotlyOutput("vu_scatter", height = "380px"),
           div(tableOutput("vu_stats"), uiOutput("vu_classes"))),
         note("County files need a five-digit county FIPS code, a year and a value. A county's value should be its highest value, as EPA's design value is. District files need the seven-digit NCES district ID used on this site (join_id), a year and a value. Values must use the units of the measure you compare against.")),

    card(note(HTML('Sources are EPA Air Quality System design values, daily and hourly data and exceptional event flags, EPA Green Book nonattainment areas and EPA exceptional event concurrence letters. Methods follow <a href="https://doi.org/10.1029/2025GH001586" target="_blank">Acker et al. (2026)</a> and <a href="https://doi.org/10.1029/2025GH001585" target="_blank">Holloway et al. (2026)</a>, both in <i>GeoHealth</i>. For NO₂ we used AiT-NO₂ (<a href="https://zenodo.org/records/13842191" target="_blank">Zenodo</a>, CC BY 4.0) and NASA SEDAC daily NO₂ v1.10 (<a href="https://doi.org/10.7927/rz28-p167" target="_blank">doi:10.7927/rz28-p167</a>). SEDAC PM₂.₅ is v1.10 (<a href="https://doi.org/10.7927/G2N9-CA10" target="_blank">doi:10.7927/G2N9-CA10</a>).')),
         downloadLink("dl_page_va", "Download these results (CSV)"))
  )
}

va_result_tables <- if (has_validation) list(
  "EPA standards: datasets against monitor design values" = function() va$site,
  "EPA standards: datasets against county design values" = function() va$county,
  "EPA standards: county agreement groups" = function() va$county_class,
  "EPA standards: nonattainment areas" = function() va$nonattainment,
  "EPA standards: datasets against each other" = function() rbind(va$pm_pairs, va$no2_pairs[, .(a, b, n, r, rmse, bias)], fill = TRUE),
  "EPA standards: exceptional events and smoke" = function() va$events_flagged
) else list()

va_server <- function(input, output, session, page_download) {
  if (!has_validation) return(invisible())
  output$va_site <- renderPlotly({
    s <- va_split(input$va_std); m <- input$va_metric
    d <- copy(va$site[std == s$std & limit == s$limit])
    d[, `:=`(prod = factor(va_prod[product], levels = unique(va_prod[product])), where = factor(va_place[place], levels = va_place), val = get(m))]
    d[, tip := sprintf("%s, %s<br>r = %.2f, average difference %+.1f %s<br>kappa %.2f, sensitivity %s<br>%s monitor-years",
                       prod, where, r, bias, va_unit(s$std), kappa, va_pct(sensitivity), format(n, big.mark = ","))]
    plot_ly(d, x = ~prod, y = ~val, color = ~where, colors = va_place_cols, type = "bar",
            text = ~sprintf("%.2f", val), textposition = "outside", hovertext = ~tip, hoverinfo = "text") |>
      layout(barmode = "group", yaxis = list(title = c(kappa = "Kappa", sensitivity = "Sensitivity", specificity = "Specificity", r = "Correlation (r)")[[m]], range = c(0, 1.1)),
             xaxis = list(title = ""), legend = list(orientation = "h", y = 1.12)) |> config(displayModeBar = FALSE)
  })

  # keep the dataset list in step with the pollutant
  observeEvent(input$va_cstd, {
    s <- va_split(input$va_cstd)
    ch <- if (s$std == "o3") c("Liu et al. ozone" = "ozone_liu") else c("USHighPM2.5" = "ushighpm25", "GlobalHighPM2.5" = "globalhighpm25", "SEDAC PM₂.₅" = "sedac_di")
    sel <- if (isolate(input$va_cprod) %in% ch) isolate(input$va_cprod) else ch[[1]]
    updateSelectInput(session, "va_cprod", choices = ch, selected = sel)
  })

  output$va_county_scatter <- renderPlotly({
    s <- va_split(input$va_cstd)
    d <- va$county_pairs[std == s$std & product == input$va_cprod & place == input$va_cplace]
    validate(need(nrow(d) > 0, "Choose a dataset that covers this pollutant."))
    rnd <- switch(s$std, pm25_annual = function(x) floor(x * 10 + 0.5 + 1e-9) / 10, o3 = function(x) floor(x + 1e-9), function(x) floor(x + 0.5))
    a <- rnd(d$v) > s$limit; b <- d$dv > s$limit
    d <- copy(d)[, cls := factor(va_class_lab[fifelse(a & b, "both_above", fifelse(!a & !b, "both_below", fifelse(a, "product_only", "epa_only")))], levels = va_class_lab)]
    lim <- range(c(d$dv, d$v), na.rm = TRUE)
    plot_ly(d, x = ~dv, y = ~v, color = ~cls, colors = va_class_cols, type = "scattergl", mode = "markers",
            marker = list(size = 5, opacity = 0.6),
            text = ~sprintf("County %s, %d<br>EPA %.1f, dataset %.1f", county, year, dv, v), hoverinfo = "text") |>
      layout(xaxis = list(title = paste0("EPA county design value (", va_unit(s$std), ")"), range = lim),
             yaxis = list(title = paste0(va_prod[input$va_cprod], " (", va_unit(s$std), ")"), range = lim),
             legend = list(orientation = "h", y = -0.2),
             shapes = list(list(type = "line", x0 = s$limit, x1 = s$limit, y0 = lim[1], y1 = lim[2], line = list(dash = "dash", color = "#666", width = 1)),
                           list(type = "line", y0 = s$limit, y1 = s$limit, x0 = lim[1], x1 = lim[2], line = list(dash = "dash", color = "#666", width = 1)),
                           list(type = "line", x0 = lim[1], y0 = lim[1], x1 = lim[2], y1 = lim[2], line = list(color = "#bbb", width = 1)))) |>
      config(displayModeBar = FALSE)
  })

  output$va_classes <- renderPlotly({
    s <- va_split(input$va_cstd)
    d <- va$county_class[std == s$std & limit == s$limit]
    d <- melt(d, id.vars = c("product", "place", "n"), measure.vars = names(va_class_lab), variable.name = "cls", value.name = "k")
    d[, `:=`(share = k / n, cls = factor(va_class_lab[as.character(cls)], levels = rev(va_class_lab)),
             lab = paste0(va_prod[product], "<br>", c(district_mean = "district average", district_highest_cell = "highest cell")[place]))]
    plot_ly(d, y = ~lab, x = ~100 * share, color = ~cls, colors = va_class_cols, type = "bar", orientation = "h",
            text = ~sprintf("%s: %s of %s county-years", cls, va_pct(share), format(n, big.mark = ",")), hoverinfo = "text") |>
      layout(barmode = "stack", xaxis = list(title = "Share of county-years (%)", range = c(0, 100)), yaxis = list(title = "", autorange = "reversed"),
             legend = list(orientation = "h", y = -0.2, traceorder = "reversed")) |> config(displayModeBar = FALSE)
  })

  output$va_nonatt <- renderPlotly({
    d <- va$nonattainment[place == input$va_naplace | product == "EPA county design value"]
    d <- copy(d)[, `:=`(std_lab = factor(va_na_std[standard], levels = va_na_std), prod = factor(va_prod[product], levels = unique(va_prod[c("ushighpm25", "globalhighpm25", "sedac_di", "ozone_liu", "EPA county design value")])))]
    plot_ly(d, x = ~std_lab, y = ~auc, color = ~prod, colors = c("#1f5f8b", "#d95f02", "#7570b3", "#1b9e77", "#555555"), type = "bar",
            text = ~sprintf("%.2f", auc), textposition = "outside",
            hovertext = ~sprintf("%s, %s<br>AUC %.2f<br>%s of nonattainment districts above the standard<br>%s of other districts above it",
                                 prod, std_lab, auc, va_pct(share_nonattainment_over), va_pct(share_attainment_over)), hoverinfo = "text") |>
      layout(barmode = "group", yaxis = list(title = "AUC", range = c(0.5, 1.08)), xaxis = list(title = "", tickangle = 0),
             legend = list(orientation = "h", y = 1.15)) |> config(displayModeBar = FALSE)
  })

  output$va_pairs <- renderTable({
    p <- copy(va$pm_pairs)
    k <- dcast(va$pm_days, a + b ~ cut, value.var = "kappa")
    p <- merge(p, k, by = c("a", "b"), all.x = TRUE)
    p <- p[, .(Pair = paste(va_prod[a], "and", va_prod[b]), `Correlation of annual means` = sprintf("%.2f", r),
               `Bias (µg/m³)` = sprintf("%+.1f", bias), `Kappa, days above 15 µg/m³` = sprintf("%.2f", `15`), `Kappa, days above 35 µg/m³` = sprintf("%.2f", `35`))]
    n <- va$no2_pairs[1]
    rbind(p, data.table(Pair = "AiT NO₂ and SEDAC NO₂ (daily maximum)", `Correlation of annual means` = sprintf("%.2f", n$r),
                        `Bias (µg/m³)` = "Not comparable", `Kappa, days above 15 µg/m³` = "", `Kappa, days above 35 µg/m³` = ""))
  }, striped = TRUE, spacing = "s", width = "100%", sanitize.text.function = identity)

  output$va_events <- renderPlotly({
    d <- copy(va$events_flagged[par %in% c(88101, 44201)])
    d[, `:=`(mon = fifelse(par == 88101, "PM₂.₅ regulatory monitors", "Ozone monitors"),
             grp = factor(c("wildfire code (any)" = "Coded as wildfire", "prescribed fire code" = "Coded as prescribed fire", "no event flag" = "No flag")[group],
                          levels = c("Coded as wildfire", "Coded as prescribed fire", "No flag")))]
    plot_ly(d, x = ~grp, y = ~100 * `main smoke > 0`, color = ~mon, colors = c("#1b9e77", "#1f5f8b"), type = "bar",
            text = ~va_pct(`main smoke > 0`), textposition = "outside",
            hovertext = ~sprintf("%s, %s<br>%s monitor-days<br>%s with smoke, %s under a NOAA plume", mon, grp, format(n, big.mark = ","), va_pct(`main smoke > 0`), va_pct(`NOAA plume overhead`)), hoverinfo = "text") |>
      layout(barmode = "group", yaxis = list(title = "Monitor days with smoke (%)", range = c(0, 105)), xaxis = list(title = ""),
             legend = list(orientation = "h", y = 1.12)) |> config(displayModeBar = FALSE)
  })

  # ---- Compare your own dataset ----
  vu_district_targets <- function() {
    t <- setNames(names(hazard_labels), paste0(hazard_labels, " (days a year)"))
    if (has_pm25) t <- c(t, "PM₂.₅ annual mean, USHighPM2.5 (µg/m³)" = "pm:pm25_annual_mean_ushighpm25",
                         "PM₂.₅ annual mean, GlobalHighPM2.5 (µg/m³)" = "pm:pm25_annual_mean_globalhighpm25",
                         "Days above 35 µg/m³, USHighPM2.5" = "pm:days_pm25_gt35_ushighpm25",
                         "Days above 15 µg/m³, USHighPM2.5" = "pm:days_pm25_gt15_ushighpm25")
    t
  }
  output$vu_target_ui <- renderUI({
    if (input$vu_level == "county") selectInput("vu_target", "Compare with EPA design values for", va_std, "pm25_annual|9")
    else selectInput("vu_target", "Compare with this site's", vu_district_targets(), "smoke")
  })
  output$vu_template <- downloadHandler(
    filename = function() paste0("template_", input$vu_level, ".csv"),
    content = function(file) {
      if (input$vu_level == "county") {
        k <- unique(va$county_pairs[std == "pm25_annual", .(county, year)])[order(county, year)][1:200]
        fwrite(k[, .(county, year, value = NA_real_)], file, na = "")
      } else fwrite(dy[year == max(year), .(join_id, year, value = NA_real_)][1:200], file, na = "")
    })

  vu_data <- reactive({
    f <- input$vu_file
    if (is.null(f)) return(NULL)
    d <- tryCatch(fread(f$datapath, colClasses = "character"), error = function(e) NULL)
    if (is.null(d) || !nrow(d)) return(list(err = "We could not read that file. Please upload a comma-separated file with a header row."))
    setnames(d, tolower(trimws(names(d))))
    alias <- if (input$vu_level == "county") c("county", "fips", "geoid", "county_fips") else c("join_id", "leaid", "district_id", "nces_id")
    idc <- intersect(alias, names(d))[1]
    if (is.na(idc) || !all(c("year", "value") %in% names(d)))
      return(list(err = sprintf("The file needs columns named %s, year and value.", alias[1])))
    w <- if (input$vu_level == "county") 5 else 7
    id <- gsub("\\D", "", d[[idc]])
    out <- data.table(id = ifelse(nchar(id) < w & nchar(id) > 0, paste0(strrep("0", pmax(0, w - nchar(id))), id), id),
                      year = suppressWarnings(as.integer(d$year)), value = suppressWarnings(as.numeric(d$value)))
    out <- out[!is.na(year) & !is.na(value) & nchar(id) == w]
    if (!nrow(out)) return(list(err = "No rows had a valid ID, year and number."))
    out <- out[, .(value = mean(value)), by = .(id, year)]
    list(d = out, n_in = nrow(d))
  })

  vu_joined <- reactive({
    u <- vu_data(); req(u, input$vu_target)
    if (!is.null(u$err)) return(u)
    if (input$vu_level == "county") {
      req(grepl("|", input$vu_target, fixed = TRUE))
      s <- va_split(input$vu_target)
      ref <- unique(va$county_pairs[std == s$std, .(id = county, year, ref = dv)])
      j <- merge(u$d, ref, by = c("id", "year"))
      bench <- va$county_pairs[std == s$std & place == "district_mean"][, .(id = county, year, product, v)]
      bench <- merge(bench, j[, .(id, year, ref)], by = c("id", "year"))
      list(j = j, s = s, bench = bench, n_in = u$n_in, label = names(va_std)[va_std == input$vu_target])
    } else {
      t <- input$vu_target
      req(!grepl("|", t, fixed = TRUE))
      ref <- if (startsWith(t, "pm:")) pmk$district_year[, .(id = join_id, year, ref = get(sub("^pm:", "", t)))]
             else dy[, .(id = join_id, year, ref = get(t))]
      j <- merge(u$d, ref[!is.na(ref)], by = c("id", "year"))
      list(j = j, s = NULL, n_in = u$n_in, label = names(vu_district_targets())[vu_district_targets() == t])
    }
  })

  vu_stats_row <- function(x, y, label, s = NULL) {
    r <- data.table(Comparison = label, Rows = format(length(x), big.mark = ","),
                    `r` = sprintf("%.2f", cor(x, y)), `Rank r` = sprintf("%.2f", cor(x, y, method = "spearman")),
                    `Average difference` = sprintf("%+.2f", mean(x - y)), RMSE = sprintf("%.2f", sqrt(mean((x - y)^2))))
    if (!is.null(s)) {
      rnd <- switch(s$std, pm25_annual = function(v) floor(v * 10 + 0.5 + 1e-9) / 10, o3 = function(v) floor(v + 1e-9), function(v) floor(v + 0.5))
      a <- rnd(x) > s$limit; b <- y > s$limit; pe <- mean(a) * mean(b) + mean(!a) * mean(!b)
      r[, Kappa := if (pe < 1) sprintf("%.2f", (mean(a == b) - pe) / (1 - pe)) else "-"]
    }
    r
  }

  output$vu_status <- renderUI({
    if (is.null(input$vu_file)) return(div(class = "text-muted small mb-2", "Upload a file to begin."))
    j <- vu_joined()
    if (!is.null(j$err)) return(div(class = "alert alert-warning py-2 small", j$err))
    if (nrow(j$j) < 3) return(div(class = "alert alert-warning py-2 small", "Fewer than three rows of your file matched our data. Check the IDs, the years and the level you chose."))
    div(class = "small text-muted mb-2", sprintf("%s of %s rows in your file matched %s.", format(nrow(j$j), big.mark = ","), format(j$n_in, big.mark = ","), j$label))
  })

  vu_ok <- reactive({ j <- vu_joined(); req(is.null(j$err), nrow(j$j) >= 3); j })

  output$vu_stats <- renderTable({
    j <- vu_ok()
    t <- vu_stats_row(j$j$value, j$j$ref, "Your dataset", j$s)
    if (!is.null(j$s) && nrow(j$bench))
      t <- rbind(t, rbindlist(lapply(split(j$bench, by = "product"), function(b) vu_stats_row(b$v, b$ref, paste0(va_prod[b$product[1]], ", district average"), j$s))), fill = TRUE)
    t
  }, striped = TRUE, spacing = "s", width = "100%")

  output$vu_classes <- renderUI({
    j <- vu_ok(); req(j$s)
    rnd <- switch(j$s$std, pm25_annual = function(v) floor(v * 10 + 0.5 + 1e-9) / 10, o3 = function(v) floor(v + 1e-9), function(v) floor(v + 0.5))
    a <- rnd(j$j$value) > j$s$limit; b <- j$j$ref > j$s$limit
    note(sprintf("Your dataset and EPA both place %s of county-years at or below the standard and %s above it. Your dataset alone is above in %s and EPA alone in %s. The other rows apply the same test to our datasets for the same county-years.",
                 va_pct(mean(!a & !b)), va_pct(mean(a & b)), va_pct(mean(a & !b)), va_pct(mean(!a & b))))
  })

  output$vu_scatter <- renderPlotly({
    j <- vu_ok(); d <- j$j
    lim <- range(c(d$value, d$ref), na.rm = TRUE)
    xt <- if (is.null(j$s)) j$label else paste0("EPA county design value (", va_unit(j$s$std), ")")
    shp <- list(list(type = "line", x0 = lim[1], y0 = lim[1], x1 = lim[2], y1 = lim[2], line = list(color = "#bbb", width = 1)))
    if (!is.null(j$s)) shp <- c(shp, list(list(type = "line", x0 = j$s$limit, x1 = j$s$limit, y0 = lim[1], y1 = lim[2], line = list(dash = "dash", color = "#666", width = 1)),
                                          list(type = "line", y0 = j$s$limit, y1 = j$s$limit, x0 = lim[1], x1 = lim[2], line = list(dash = "dash", color = "#666", width = 1))))
    plot_ly(d, x = ~ref, y = ~value, type = "scattergl", mode = "markers", marker = list(size = 5, opacity = 0.6, color = "#1f5f8b"),
            text = ~sprintf("%s, %d<br>Reference %.2f, yours %.2f", id, year, ref, value), hoverinfo = "text") |>
      layout(xaxis = list(title = xt), yaxis = list(title = "Your dataset"), shapes = shp) |> config(displayModeBar = FALSE)
  })

  output$dl_page_va <- page_download(names(va_result_tables))
}
