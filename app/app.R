# Climate hazards and US school districts: companion site
# Reads the precomputed files in data/ (built by R/17_build_app_data.R).

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
  library(plotly)
  library(DT)
  library(sf)
  library(fst)
  library(data.table)
  library(htmlwidgets)
  library(markdown)
})

# ------------------------------------------------------------
# Data
# ------------------------------------------------------------
dd <- function(f) file.path("data", f)
districts <- readRDS(dd("districts.rds"))
dy        <- as.data.table(read_fst(dd("district_year.fst")))
trends    <- readRDS(dd("trends.rds"))
disp      <- readRDS(dd("disparities.rds"))
fin       <- readRDS(dd("finance.rds"))
states    <- readRDS(dd("states.rds"))

hazard_labels <- c(
  heat = "Extreme heat days",
  smoke = "Wildfire smoke days",
  ozone = "Ozone days (MDA8 >= 70 ppb)",
  burn = "Wildfire burn days",
  storm = "Tropical storm days",
  at2 = "Days with 2+ hazards",
  at3 = "Days with 3+ hazards",
  composite = "Composite hazard-days (sum of the five)"
)
hazard_choices <- setNames(names(hazard_labels), hazard_labels)

# Labels used in the result tables
model_hazard <- c(heat = "Heat", ozone = "Ozone >=70 ppb", smoke = "Smoke >0 ug/m3",
                  storm = "Tropical storm", burn = "Wildfire burn",
                  at2 = "At least 2 hazards", at3 = "At least 3 hazards")
model_hazard_choices <- setNames(names(model_hazard), hazard_labels[names(model_hazard)])
race_labels <- c(hispanic = "Hispanic", black = "Black", asian = "Asian", aian = "American Indian / Alaska Native")

avg_years <- 2013:2022
dy_avg <- dy[year %in% avg_years, lapply(.SD, mean, na.rm = TRUE), by = join_id, .SDcols = names(hazard_labels)]
dy_avg[, year := 0L]
map_values <- rbind(dy[, c("join_id", "year", names(hazard_labels)), with = FALSE], dy_avg, use.names = TRUE)
setkey(map_values, year)

district_meta <- dy[order(-year), .(district_name = district_name[1], state = state[1], region = region[1],
                                    urbanicity = urbanicity[1], enrollment = enrollment[1]), by = join_id]
search_choices <- setNames(district_meta$join_id, paste0(district_meta$district_name, ", ", district_meta$state))

race_from_term <- function(term) {
  out <- rep(NA_character_, length(term))
  for (r in names(race_labels)) out[grepl(paste0("race_", r), term)] <- r
  out
}

sig_label <- function(q) fifelse(!is.na(q) & q < 0.05, "Significant after BH correction (q < 0.05)", "Not significant after correction")

theme_site <- bs_theme(
  version = 5, bootswatch = "flatly", primary = "#1f5f8b",
  base_font = font_google("Source Sans 3"), heading_font = font_google("Source Sans 3")
)

note <- function(...) div(class = "text-muted small mb-2", ...)

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
ui <- page_navbar(
  title = "Climate hazards and US school districts",
  theme = theme_site,
  fillable = TRUE,

  nav_panel(
    "Hazard map",
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        selectInput("map_hazard", "Hazard", hazard_choices),
        selectInput("map_year", "Year", c("2013-2022 average" = 0, setNames(2023:2010, 2023:2010))),
        selectizeInput("map_search", "Find a district", choices = NULL,
                       options = list(placeholder = "Type a district name")),
        note("Click a district on the map, or search for one, to see its hazard history."),
        uiOutput("district_card"),
        plotlyOutput("district_ts", height = "260px")
      ),
      card(full_screen = TRUE, leafletOutput("map", height = "100%"))
    )
  ),

  nav_panel(
    "Trends",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        selectInput("tr_hazard", "Hazard", hazard_choices),
        radioButtons("tr_metric", "Measure", c("Mean days per district" = "mean_days", "Share of districts with any day (%)" = "pct_any")),
        note("Means cover all districts in the contiguous US with hazard data in each year.")
      ),
      layout_columns(
        col_widths = c(6, 6, 6, 6),
        card(card_header("National trend"), plotlyOutput("tr_nat")),
        card(card_header("By census region"), plotlyOutput("tr_reg")),
        card(card_header("By NCES urbanicity"), plotlyOutput("tr_urb")),
        card(card_header("Hazards occur together more than chance predicts"),
             plotlyOutput("tr_obsexp", height = "380px"),
             note("Each bar shows how many times more often a combination occurred than it would if the hazards struck independently, 2013-2022. Pairs that occur on fewer than 0.01 days a year are left out."))
      ),
      card(card_header("Annual change from district fixed-effects models, 2013-2022"), DTOutput("tr_fe"))
    )
  ),

  nav_panel(
    "Disparities",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        selectInput("dp_hazard", "Hazard", model_hazard_choices),
        selectInput("dp_model", "Model", c(
          "State-year fixed effects" = "state_year_fe",
          "+ log population density (main)" = "main",
          "District fixed effects" = "district_fe",
          "County fixed effects" = "county",
          "+ child poverty share" = "poverty",
          "Unified districts only" = "unified",
          "+ log district area" = "area"
        ), selected = "main"),
        card(
          card_header("Reading a coefficient"),
          p("Each coefficient compares a district whose students all belong to a group with one that has none of them, holding the model's fixed effects and controls constant. A value of 3 means about three more hazard days a year."),
          p("County fixed effects compare districts within the same county. When a coefficient shrinks there, most of the gap reflects where districts are located rather than differences between neighbouring districts.")
        )
      ),
      layout_columns(
        col_widths = c(6, 6, 12),
        card(card_header("Coefficient by group, with 95% confidence interval"), plotlyOutput("dp_coef")),
        card(card_header("Change in the gap per year (race x year)"), plotlyOutput("dp_year"),
             note("Positive values mean the gap grew between 2013 and 2022.")),
        card(card_header("Where each disparity comes from: stratified models"), plotlyOutput("dp_strat", height = "360px"),
             note("Each cell is the coefficient from a model run only in that region or urbanicity type. Labels show the estimate with its significance."))
      )
    )
  ),

  nav_panel(
    "School finance",
    navset_card_tab(
      nav_panel(
        "Hazards and revenue",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fn_hazard", "Hazard", model_hazard_choices),
            selectInput("fn_scope", "Sample", c("National" = "National", "Midwest", "Northeast", "South", "West",
                                                "City", "Suburb", "Town", "Rural")),
            note("Coefficients are dollars per pupil (or percentage points) per hazard day, from models with state and year fixed effects, log population density and urbanicity, 2013-2020. These are associations, not causal effects.")
          ),
          plotlyOutput("fn_coef", height = "420px"),
          DTOutput("fn_table")
        )
      ),
      nav_panel(
        "Race interactions",
        layout_sidebar(
          sidebar = sidebar(selectInput("fr_hazard", "Hazard", model_hazard_choices),
                            note("The interaction shows how the hazard's association with each finance outcome changes as a district's share of each group rises from 0 to 100%.")),
          DTOutput("fr_table")
        )
      ),
      nav_panel(
        "Funding adequacy",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fa_hazard", "Hazard", model_hazard_choices),
            note("The District Cost Database funding gap is actual spending per pupil minus the estimated cost of reaching national-average test scores. Negative values mean a shortfall.")
          ),
          plotlyOutput("fa_coef", height = "320px"),
          card(card_header("Race interactions with the funding gap"), DTOutput("fa_race"))
        )
      ),
      nav_panel(
        "District explorer",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fx_hazard", "Group districts by exposure to", hazard_choices),
            selectInput("fx_var", "Finance measure", c(
              "Total revenue per pupil" = "rev_total_pp", "Local revenue per pupil" = "rev_local_pp",
              "Property tax revenue per pupil" = "rev_local_prop_tax_pp", "State revenue per pupil" = "rev_state_pp",
              "Federal revenue per pupil" = "rev_fed_pp", "Funding gap per pupil (DCD)" = "dcd_fundinggap")),
            note("Districts are grouped by their 2013-2022 average exposure. Lines show the median district in each group. Where many districts have no exposure, the groups are 'None' and thirds of the exposed districts.")
          ),
          plotlyOutput("fx_plot", height = "460px")
        )
      )
    )
  ),

  nav_panel(
    "State case studies",
    navset_card_tab(
      nav_panel("Colorado", uiOutput("co_ui")),
      nav_panel("Maryland", uiOutput("md_ui")),
      nav_panel("Florida", uiOutput("fl_ui"))
    )
  ),

  nav_panel(
    "About",
    div(class = "container", style = "max-width: 900px;", includeMarkdown("about.md"))
  ),

  nav_spacer(),
  nav_item(tags$a("Code on GitHub", href = "https://github.com/pdez90/Multihazard_Schools", target = "_blank"))
)

# ------------------------------------------------------------
# Server
# ------------------------------------------------------------
server <- function(input, output, session) {

  updateSelectizeInput(session, "map_search", choices = search_choices, server = TRUE, selected = character(0))
  selected <- reactiveVal(NULL)

  # ---------------- Map ----------------
  # The polygons are drawn once. Changing the hazard or year only restyles them,
  # through a small JavaScript handler, so the browser never reloads the geometry.
  output$map <- renderLeaflet({
    leaflet(districts, options = leafletOptions(preferCanvas = TRUE)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      setView(-96, 38.5, 4) |>
      addPolygons(layerId = ~join_id, weight = 0.2, color = "#666666", fillOpacity = 0.8,
                  fillColor = "#dddddd", label = ~paste0(district_name, ", ", state),
                  highlightOptions = highlightOptions(weight = 1.5, color = "#000000", bringToFront = FALSE)) |>
      onRender("
        function(el, x) {
          var map = this;
          Shiny.addCustomMessageHandler('restyle', function(msg) {
            for (var i = 0; i < msg.ids.length; i++) {
              var layer = map.layerManager.getLayer('shape', msg.ids[i]);
              if (layer) layer.setStyle({fillColor: msg.colors[i]});
            }
          });
          Shiny.setInputValue('map_ready', Date.now());
        }")
  })

  map_pal <- reactive({
    v <- map_values[J(as.integer(input$map_year)), get(input$map_hazard)]
    pos <- v[is.finite(v) & v > 0]
    br <- unique(c(0, quantile(pos, c(0.2, 0.4, 0.6, 0.8, 0.95), na.rm = TRUE), max(v, na.rm = TRUE)))
    if (length(br) < 3) br <- c(0, 0.5, max(1, max(v, na.rm = TRUE)))
    colorBin("YlOrRd", domain = c(0, max(br)), bins = br, na.color = "#eeeeee", right = TRUE)
  })

  observeEvent(list(input$map_ready, input$map_hazard, input$map_year), {
    req(input$map_ready)
    vals <- map_values[J(as.integer(input$map_year)), c("join_id", input$map_hazard), with = FALSE]
    setnames(vals, 2, "v")
    vals <- vals[match(districts$join_id, join_id)]
    cols <- map_pal()(vals$v)
    cols[is.na(cols)] <- "#eeeeee"
    session$sendCustomMessage("restyle", list(ids = districts$join_id, colors = cols))
    yr <- if (input$map_year == "0") "2013-2022 average" else input$map_year
    leafletProxy("map") |> clearControls() |>
      addLegend("bottomright", pal = map_pal(), values = vals$v, opacity = 0.9,
                title = HTML(paste0(hazard_labels[[input$map_hazard]], "<br>", yr)),
                labFormat = labelFormat(digits = 1))
  }, ignoreInit = FALSE)

  observeEvent(input$map_shape_click, selected(input$map_shape_click$id))
  observeEvent(input$map_search, {
    req(nzchar(input$map_search))
    selected(input$map_search)
    bb <- st_bbox(districts[districts$join_id == input$map_search, ])
    leafletProxy("map") |> fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  })

  output$district_card <- renderUI({
    id <- selected()
    if (is.null(id)) return(NULL)
    m <- district_meta[join_id == id]
    yr <- as.integer(input$map_year)
    v <- map_values[J(yr)][join_id == id]
    rows <- lapply(names(hazard_labels), function(h) tags$tr(tags$td(hazard_labels[[h]]), tags$td(style = "text-align:right", if (nrow(v)) format(round(v[[h]], 1), nsmall = 1) else "")))
    card(
      card_header(paste0(m$district_name, ", ", m$state)),
      p(class = "small mb-1", paste0(m$urbanicity, " district in the ", m$region,
                                      if (is.finite(m$enrollment)) paste0(", ", format(round(m$enrollment), big.mark = ","), " students") else "")),
      tags$table(class = "table table-sm small mb-0",
                 tags$thead(tags$tr(tags$th("Hazard"), tags$th(style = "text-align:right", if (yr == 0) "2013-22 avg" else yr))),
                 tags$tbody(rows))
    )
  })

  output$district_ts <- renderPlotly({
    id <- selected()
    req(id)
    d <- melt(dy[join_id == id, c("year", "heat", "smoke", "ozone", "storm", "burn", "at2"), with = FALSE],
              id.vars = "year", variable.name = "hazard", value.name = "days")
    d[, hazard := hazard_labels[as.character(hazard)]]
    plot_ly(d, x = ~year, y = ~days, color = ~hazard, type = "scatter", mode = "lines+markers") |>
      layout(legend = list(orientation = "h", font = list(size = 9)), yaxis = list(title = "Days"), xaxis = list(title = ""),
             margin = list(l = 40, r = 10, t = 10, b = 10))
  })

  # ---------------- Trends ----------------
  line_plot <- function(d, y, group = NULL) {
    p <- if (is.null(group)) plot_ly(d, x = ~year, y = as.formula(paste0("~", y)), type = "scatter", mode = "lines+markers")
         else plot_ly(d, x = ~year, y = as.formula(paste0("~", y)), color = as.formula(paste0("~", group)), type = "scatter", mode = "lines+markers")
    p |> layout(xaxis = list(title = ""), yaxis = list(title = if (y == "pct_any") "% of districts" else "Days per district"))
  }
  output$tr_nat <- renderPlotly(line_plot(trends$national[hazard == input$tr_hazard][order(year)], input$tr_metric))
  output$tr_reg <- renderPlotly(line_plot(trends$region[hazard == input$tr_hazard][order(group, year)], "mean_days", "group"))
  output$tr_urb <- renderPlotly(line_plot(trends$urbanicity[hazard == input$tr_hazard][order(group, year)], "mean_days", "group"))
  output$tr_obsexp <- renderPlotly({
    o <- trends$obs_exp
    pr <- trends$obs_exp_pairs
    d <- rbind(data.table(measure = c("Any 2+ hazards", "Any 3+ hazards"),
                          observed = c(o$obs_2plus[1], o$obs_3plus[1]), expected = c(o$exp_2plus[1], o$exp_3plus[1])),
               data.table(measure = pr$pair, observed = pr$observed_days, expected = pr$expected_days))
    d <- d[expected > 0 & observed > 0.01]
    d[, ratio := observed / expected]
    d <- d[order(ratio)]
    d[, measure := factor(measure, levels = measure)]
    plot_ly(d, y = ~measure, x = ~ratio, type = "bar", orientation = "h", marker = list(color = "#1f5f8b"),
            hovertext = ~sprintf("%s: %.1f times chance (%.2f observed vs %.2f expected days)", measure, ratio, observed, expected),
            hoverinfo = "text") |>
      layout(xaxis = list(title = "Observed / expected if independent", type = "log"), yaxis = list(title = ""),
             shapes = list(list(type = "line", x0 = 1, x1 = 1, y0 = -0.5, y1 = nrow(d) - 0.5, line = list(dash = "dash", color = "#888888"))),
             margin = list(l = 110, r = 40))
  })
  output$tr_fe <- renderDT({
    d <- trends$fe_trends[, .(Hazard = exposure, `Change per year (days)` = round(annual_change_days, 3),
                              SE = round(std_error, 4), `p-value` = signif(p_value, 2), `District-years` = n_obs)]
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })

  # ---------------- Disparities ----------------
  disp_coefs <- reactive({
    h <- model_hazard[[input$dp_hazard]]
    m <- input$dp_model
    if (m %in% c("state_year_fe", "district_fe")) {
      mn <- if (m == "state_year_fe") "state_year_fe" else "district_fe_state_year_fe"
      d <- disp$race[model_name == mn & outcome == h & group_name == "National" & !grepl(":", term),
                     .(term, estimate, se = std_error, q = q_bh)]
    } else {
      spec_sel <- switch(m, main = "Main: state-year FE + log(pop density)", county = "F: county FE + state-year FE",
                         poverty = "G: + child poverty share", unified = "E: unified districts only", area = "E: + log district area")
      d <- disp$robust[spec == spec_sel & outcome == h, .(term, estimate, se, q = p)]
    }
    d[, race := race_from_term(term)][!is.na(race)]
  })
  output$dp_coef <- renderPlotly({
    d <- disp_coefs()
    validate(need(nrow(d) > 0, "No estimates for this combination."))
    d[, group := race_labels[race]]
    plot_ly(d, x = ~estimate, y = ~group, type = "scatter", mode = "markers",
            error_x = list(type = "data", array = 1.96 * d$se), marker = list(size = 10)) |>
      layout(xaxis = list(title = "Additional days per year", zeroline = TRUE),
             yaxis = list(title = ""))
  })
  output$dp_year <- renderPlotly({
    h <- model_hazard[[input$dp_hazard]]
    d <- disp$race[model_name == "race_by_year" & outcome == h & grepl("year", term) & grepl("race_", term),
                   .(term, estimate, se = std_error, q = q_bh)]
    d[, group := race_labels[race_from_term(term)]]
    validate(need(nrow(d) > 0, "No race x year estimates for this hazard."))
    plot_ly(d, x = ~group, y = ~estimate, type = "bar", error_y = list(type = "data", array = 1.96 * d$se),
            text = ~fifelse(q < 0.001, "q < 0.001", sprintf("q = %.3f", q)), textposition = "outside", hoverinfo = "text+y") |>
      layout(yaxis = list(title = "Change per year"), xaxis = list(title = ""))
  })
  output$dp_strat <- renderPlotly({
    h <- model_hazard[[input$dp_hazard]]
    d <- disp$strat[outcome == h & grepl("^race_", term)]
    d[, group := race_labels[race_from_term(term)]]
    d <- d[!is.na(group)]
    validate(need(nrow(d) > 0, "No stratified estimates for this hazard."))
    stars <- function(p) fcase(p < 0.001, "***", p < 0.01, "**", p < 0.05, "*", default = "")
    d[, lab := sprintf("%.2f%s", estimate, stars(p_value))]
    d[, hov := sprintf("%s, %s: %.3f (SE %.3f), BH q = %.3g", group, group_value, estimate, std_error, q_bh)]
    cap <- quantile(abs(d$estimate), 0.9, na.rm = TRUE)
    d[, z := pmax(pmin(estimate, cap), -cap)]
    plot_ly(d, x = ~group_value, y = ~group, z = ~z, zmin = -cap, zmax = cap,
            type = "heatmap", colors = c("#4393c3", "#f7f7f7", "#d6604d"), text = ~hov, hoverinfo = "text",
            showscale = FALSE) |>
      add_annotations(data = d, x = ~group_value, y = ~group, text = ~lab, showarrow = FALSE, font = list(size = 10)) |>
      layout(xaxis = list(title = ""), yaxis = list(title = ""))
  })

  # ---------------- Finance ----------------
  coef_dot <- function(d, xlab) {
    d[, sig := sig_label(q_bh)]
    plot_ly(d, x = ~estimate, y = ~outcome_label, color = ~sig, colors = c("#999999", "#1f5f8b"),
            type = "scatter", mode = "markers", marker = list(size = 10),
            error_x = list(type = "data", array = 1.96 * d$se, color = "#999999")) |>
      layout(xaxis = list(title = xlab, zeroline = TRUE), yaxis = list(title = ""),
             legend = list(orientation = "h", x = 0, y = 1.1), margin = list(t = 40))
  }
  fin_sel <- reactive({
    h <- model_hazard[[input$fn_hazard]]
    if (input$fn_scope == "National") fin$national[hazard_label == h]
    else fin$strat[hazard_label == h & strata_value == input$fn_scope]
  })
  output$fn_coef <- renderPlotly(coef_dot(copy(fin_sel()), "Dollars per pupil per hazard day"))
  output$fn_table <- renderDT({
    d <- fin_sel()[, .(Outcome = outcome_label, Estimate = round(estimate, 2), SE = round(se, 2),
                       `p-value` = signif(p, 2), `BH q-value` = signif(q_bh, 2), `District-years` = n_obs)]
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })
  output$fr_table <- renderDT({
    h <- model_hazard[[input$fr_hazard]]
    d <- fin$race[hazard_label == h & race_label != "white",
                  .(Outcome = outcome_label, Group = race_label, Interaction = round(interaction_estimate, 1),
                    SE = round(interaction_se, 1), `BH q-value` = signif(q_bh, 2))]
    datatable(d, rownames = FALSE, filter = "top", options = list(pageLength = 15))
  })
  output$fa_coef <- renderPlotly({
    validate(need(nrow(fin$dcd) > 0, "Funding gap models are not available."))
    coef_dot(copy(fin$dcd[hazard_label == model_hazard[[input$fa_hazard]]]), "Change per hazard day")
  })
  output$fa_race <- renderDT({
    validate(need(nrow(fin$dcd_race) > 0, "Funding gap race interactions are not available."))
    d <- fin$dcd_race[hazard_label == model_hazard[[input$fa_hazard]] & race_label != "white",
                      .(Outcome = outcome_label, Group = race_label, Interaction = signif(interaction_estimate, 3),
                        SE = signif(interaction_se, 2), `BH q-value` = signif(q_bh, 2))]
    datatable(d, rownames = FALSE, options = list(pageLength = 20, dom = "tp"))
  })
  output$fx_plot <- renderPlotly({
    d <- fin$explorer[hazard == input$fx_hazard]
    validate(need(input$fx_var %in% names(d), "This measure is not available."))
    plot_ly(d[order(quartile, year)], x = ~year, y = as.formula(paste0("~", input$fx_var)), color = ~quartile,
            type = "scatter", mode = "lines+markers") |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Median district, $ per pupil"),
             legend = list(title = list(text = "Exposure group")))
  })

  # ---------------- State case studies ----------------
  state_metrics <- list(
    CO = c("Mean facility condition index" = "fci_mean", "Poor-condition facilities (%)" = "poor_condition_pct",
           "Mean adequacy index" = "adequacy_mean", "Mean facility age" = "facility_age_mean",
           "HVAC system condition index" = "hvac_sci", "HVAC needs per pupil ($)" = "hvac_needs_per_pupil"),
    MD = c("Mean facility age" = "facility_age_mean", "Mean maintenance score" = "maintenance_score_mean",
           "Poor-condition facilities (%)" = "poor_condition_pct"),
    FL = c("Mean facility age" = "facility_age_mean", "P75 facility age" = "facility_age_p75")
  )
  hazard_avg_cols <- c("Heat days (2013-20 avg)" = "avg_Heat", "Smoke days" = "avg_Smoke..0.ug.m3",
                       "Ozone days" = "avg_Ozone...70.ppb", "Days with 2+ hazards" = "avg_At.least.2.hazards")

  state_ui <- function(s, intro) {
    layout_sidebar(
      sidebar = sidebar(
        selectInput(paste0(s, "_metric"), "Map", c(state_metrics[[s]], hazard_avg_cols)),
        note(intro)
      ),
      layout_columns(
        col_widths = c(5, 7),
        card(full_screen = TRUE, leafletOutput(paste0(s, "_map"), height = "420px")),
        card(card_header("Adjusted associations (hazard days, 2013-2020 average)"), DTOutput(paste0(s, "_models")))
      ),
      if (s == "CO") layout_columns(
        col_widths = c(6, 6),
        card(card_header("HVAC condition models"), DTOutput("CO_hvac_models")),
        card(card_header("HVAC condition by heat and smoke exposure group"), DTOutput("CO_hvac_q"))
      )
    )
  }
  output$co_ui <- renderUI(state_ui("CO", "Colorado's statewide assessment rates every campus. About a third of campuses are modeled rather than inspected, and the models offer a version that leaves out those campuses. The HVAC measures come from CDE's district HVAC summary, where the condition index is HVAC needs divided by replacement cost (higher is worse)."))
  output$md_ui <- renderUI(state_ui("MD", "Maryland facility data come from the state's school facilities list. Each of the 24 county systems is one district."))
  output$fl_ui <- renderUI(state_ui("FL", "Florida facility ages come from the Florida Inventory of School Houses. Each of the 67 county systems is one district."))

  make_state_map <- function(s) {
    renderLeaflet({
      met <- input[[paste0(s, "_metric")]]
      req(met)
      dat <- states[[s]]$data
      if (s == "CO" && met %in% names(states$CO$hvac)) dat <- merge(dat, states$CO$hvac[, c("join_id", met), with = FALSE], by = "join_id", all.x = TRUE)
      g <- merge(districts[districts$join_id %in% dat$join_id, ], dat[, c("join_id", met), with = FALSE], by = "join_id")
      v <- g[[met]]
      br <- unique(quantile(v, seq(0, 1, 0.2), na.rm = TRUE))
      pal <- if (length(br) >= 3) colorBin("YlOrRd", v, bins = br, na.color = "#eeeeee") else colorNumeric("YlOrRd", v, na.color = "#eeeeee")
      lab <- names(c(state_metrics[[s]], hazard_avg_cols))[c(state_metrics[[s]], hazard_avg_cols) == met]
      leaflet(g) |> addProviderTiles(providers$Esri.WorldGrayCanvas) |>
        addPolygons(fillColor = pal(v), fillOpacity = 0.85, weight = 0.5, color = "#555555",
                    label = paste0(g$district_name, ": ", round(v, 2))) |>
        addLegend("bottomright", pal = pal, values = v, title = lab, labFormat = labelFormat(digits = 2))
    })
  }
  output$CO_map <- make_state_map("CO")
  output$MD_map <- make_state_map("MD")
  output$FL_map <- make_state_map("FL")

  model_table <- function(d) {
    if ("spec" %in% names(d)) d <- d[spec == "main"]
    d <- d[status == "ok"]
    q <- if ("q_bh" %in% names(d)) d$q_bh else p.adjust(d$p, "BH")
    datatable(d[, .(Outcome = outcome_label, Hazard = hazard, Estimate = signif(estimate, 3), SE = signif(se, 2),
                    `p-value` = signif(p, 2), `BH q-value` = signif(q, 2), Districts = n)],
              rownames = FALSE, class = "compact stripe", options = list(pageLength = 8, dom = "ftp", scrollX = TRUE))
  }
  output$CO_models <- renderDT(model_table(states$CO$models))
  output$MD_models <- renderDT(model_table(states$MD$models))
  output$FL_models <- renderDT(model_table(states$FL$models))
  output$CO_hvac_models <- renderDT(model_table(states$CO$hvac_models))
  output$CO_hvac_q <- renderDT({
    d <- states$CO$hvac_quartiles[, .(Hazard = hazard, Group = quartile, Districts = districts,
                                       `Mean days` = round(mean_hazard_days, 1), `Mean HVAC SCI` = round(mean_hvac_sci, 2),
                                       `Mean needs per pupil ($)` = round(mean_needs_per_pupil))]
    datatable(d, rownames = FALSE, class = "compact stripe", options = list(dom = "t", scrollX = TRUE))
  })
}

shinyApp(ui, server)
