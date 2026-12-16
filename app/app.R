# Climate hazards and US school districts: companion site
# Reads the precomputed files in data/ (built by R/17_build_app_data.R).

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
  library(plotly)
  library(ggplot2)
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

# The site's main analysis window and the window it is compared with. They must match
# MAIN_YEARS and SENSITIVITY_YEARS in R/00_config.R and a window in R/18_trend_windows.R.
# The text below uses them, so swapping the two lines switches the whole site.
TREND_WINDOW   <- "2010-2023"
COMPARE_WINDOW <- "2013-2022"
win_years <- function(w) as.integer(strsplit(w, "-")[[1]])
MAIN_START <- win_years(TREND_WINDOW)[1]
MAIN_END   <- win_years(TREND_WINDOW)[2]
MAIN_TEXT  <- sprintf("%d to %d", MAIN_START, MAIN_END)
FIN_TEXT   <- sprintf("%d to %d", MAIN_START, min(MAIN_END, 2020L))
districts <- readRDS(dd("districts.rds"))
dy        <- as.data.table(read_fst(dd("district_year.fst")))
trends    <- readRDS(dd("trends.rds"))
disp      <- readRDS(dd("disparities.rds"))
fin       <- readRDS(dd("finance.rds"))
states    <- readRDS(dd("states_models.rds"))
oz        <- readRDS(dd("ozone.rds"))
has_smoke <- file.exists(dd("smoke.rds"))
if (has_smoke) smk <- readRDS(dd("smoke.rds"))
has_pm25 <- file.exists(dd("pm25.rds"))
if (has_pm25) pmk <- readRDS(dd("pm25.rds"))
dict      <- fread(dd("data_dictionary.csv"))
# District-level facility maps appear only when their data file is present (see R/17_build_app_data.R).
has_state_maps <- file.exists(dd("states_maps.rds"))
if (has_state_maps) {
  sm <- readRDS(dd("states_maps.rds"))
  for (s in names(states)) states[[s]] <- c(states[[s]], sm[[s]])
}
# Scores and absence page (outcomes_page.R, data from R/20_build_outcomes_app_data.R)
source("outcomes_page.R", local = TRUE)

result_tables <- list(
  "Trends: national averages by year" = function() trends$national,
  "Trends: averages by census region" = function() trends$region,
  "Trends: averages by type of place" = function() trends$urbanicity,
  "Trends: yearly change per hazard, by year window" = function() trends$windows,
  "Trends: how often hazards coincide compared with chance" = function() rbind(trends$obs_exp, trends$obs_exp_pairs, fill = TRUE),
  "Disparities: estimates for each model" = function() disp$race,
  "Disparities: robustness checks (county, poverty, size)" = function() disp$robust,
  "Disparities: estimates by region and type of place" = function() disp$strat,
  "Finance: hazards and revenue, all districts" = function() fin$national,
  "Finance: hazards and revenue by region and type of place" = function() fin$strat,
  "Finance: race interactions" = function() fin$race,
  "Funding adequacy: hazards and the funding gap" = function() fin$dcd,
  "Funding adequacy: race interactions" = function() fin$dcd_race,
  "Finance explorer: median revenue by exposure group" = function() fin$explorer,
  "Ozone data: national averages under each measure" = function() oz$yearly,
  "Ozone data: agreement with EPA monitors" = function() oz$monitor,
  "Ozone data: key estimates under each measure" = function() oz$coefs,
  "Smoke data: national averages under each product" = function() if (has_smoke) smk$yearly else data.table(),
  "Smoke data: agreement with station smoke estimates, 2020" = function() if (has_smoke) smk$station else data.table(),
  "Smoke data: agreement with Childs et al." = function() if (has_smoke) smk$agreement else data.table(),
  "Smoke data: key estimates under each product" = function() if (has_smoke) smk$coefs else data.table(),
  "Smoke data: Childs et al. by centroid cell, area-weighted mean and highest cell" = function() if (has_smoke) smk$allocation else data.table(),
  "PM2.5 data: national averages under each product" = function() if (has_pm25) pmk$yearly else data.table(),
  "PM2.5 data: agreement with EPA monitors" = function() if (has_pm25) pmk$monitor else data.table(),
  "PM2.5 data: agreement between products" = function() if (has_pm25) pmk$agreement else data.table(),
  "PM2.5 data: district average against highest cell" = function() if (has_pm25) pmk$mean_vs_max else data.table(),
  "PM2.5 data: key estimates under each measure" = function() if (has_pm25) pmk$coefs else data.table(),
  "State case study: Colorado facility models" = function() states$CO$models,
  "State case study: Colorado HVAC models" = function() states$CO$hvac_models,
  "State case study: Colorado HVAC by exposure group" = function() states$CO$hvac_quartiles,
  "State case study: Colorado campuses without cooling, by group" = function() states$CO$hvac_systems
)
result_tables <- c(result_tables, oc_result_tables)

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
race_label_names <- c(hispanic = "Hispanic", black = "Black", asian = "Asian", ai_an = "American Indian / Alaska Native",
                      aian = "American Indian / Alaska Native", white = "White")
nice_race <- function(x) ifelse(x %in% names(race_label_names), race_label_names[x], x)

avg_years <- MAIN_START:MAIN_END
dy_avg <- dy[year %in% avg_years, lapply(.SD, mean, na.rm = TRUE), by = join_id, .SDcols = names(hazard_labels)]
dy_avg[, year := 0L]
map_values <- rbind(dy[, c("join_id", "year", names(hazard_labels)), with = FALSE], dy_avg, use.names = TRUE)
setkey(map_values, year)

district_meta <- dy[order(-year), .(district_name = district_name[1], state = state[1], region = region[1],
                                    urbanicity = urbanicity[1], enrollment = enrollment[1]), by = join_id]
search_choices <- setNames(district_meta$join_id, paste0(district_meta$district_name, ", ", district_meta$state))

# Map color scales, computed once per hazard and year and shared by every visitor
map_pal_cache <- new.env()
map_pal_for <- function(hazard, yr_sel) {
  key <- paste(hazard, yr_sel)
  if (is.null(map_pal_cache[[key]])) {
    v <- map_values[J(as.integer(yr_sel)), get(hazard)]
    pos <- v[is.finite(v) & v > 0]
    br <- unique(c(0, quantile(pos, c(0.2, 0.4, 0.6, 0.8, 0.95), na.rm = TRUE), max(v, na.rm = TRUE)))
    if (length(br) < 3) br <- c(0, 0.5, max(1, max(v, na.rm = TRUE)))
    map_pal_cache[[key]] <- colorBin("YlOrRd", domain = c(0, max(br)), bins = br, na.color = "#eeeeee", right = TRUE)
  }
  map_pal_cache[[key]]
}

# Ozone page: district values with an all-years average (year 0), built once
oz_cols <- c(liu = "#1f5f8b", liumax = "#7fb3d5", wang = "#d95f02")
oz_names <- c(liu = "Liu et al., district average", liumax = "Liu et al., highest cell", wang = "Wang et al., district average")
oz_avg <- oz$district_year[, lapply(.SD, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)), by = join_id, .SDcols = c("liu", "liumax", "wang")]
oz_avg[, year := 0L]
oz_vals <- rbind(oz$district_year, oz_avg, use.names = TRUE)
setkey(oz_vals, year)
oz_pal_for <- function(products, yr_sel) {
  v <- unlist(oz_vals[J(as.integer(yr_sel)), unique(products), with = FALSE])
  br <- unique(c(0, 0.5, 1, 2, 5, 10, 20, max(20.1, max(v, na.rm = TRUE))))
  colorBin("YlOrRd", domain = c(0, max(br)), bins = br, na.color = "#eeeeee", right = FALSE)
}
oz_scatter_data <- merge(oz$district_year[year %in% 2013:2022, .(liu = mean(liu), wang = mean(wang)), by = join_id][is.finite(liu) & is.finite(wang)],
                         district_meta[, .(join_id, district_name, state)], by = "join_id")

# Smoke page: district values with an all-years average (year 0), built once
sm_names <- c(childs = "Childs et al. (main)", hu_gfed = "Hu et al., GFED", hu_qfed = "Hu et al., QFED",
              wilkins = "Wilkins and Connolly, CMAQ")
sm_cols <- c(childs = "#1f5f8b", hu_gfed = "#d95f02", hu_qfed = "#e6ab02", wilkins = "#1b9e77", hms = "#7570b3")
sm_summary_text <- "Our smoke results rest on Childs et al. (2022), so this page checks them against four other smoke products. Childs et al. estimate wildfire smoke from monitors and satellite images, while the models behind Y. Hu et al. (2025) and Wilkins and Connolly (2024) count PM2.5 from every fire in their emission inventories, including prescribed and agricultural burns. Against station smoke estimates for January to November 2020, Childs et al. caught 92% of the days above 5 ug/m3, partly because it trained on those monitors, and the model products caught 65% to 77%. In the East, where smoke was lighter that year, the model products caught only 5% to 32% of those days. The products agree on where smoke is heaviest, and their district averages correlate with Childs et al. at 0.55 to 0.69. They disagree on the trend. Among the PM2.5 products, Childs et al. show the fastest rise, from 6 days above 5 ug/m3 in the average district in 2010 to 55 in 2023, while the two Y. Hu et al. products rise less or fall slightly. Every PM2.5 product that covers several years finds more smoke in districts that serve more Black students, and every product, plumes included, finds more days with two or more hazards in districts that serve more Hispanic or Black students. How we assign smoke to a district matters little. The centroid cell, the area-weighted mean and the highest cell rank districts almost identically and give the same trend and disparities."
sm_metrics <- c("Smoke days above 5 ug/m3" = "days_smoke_gt5", "Annual mean smoke PM2.5 (ug/m3)" = "mean_smoke_pm")
if (has_smoke) {
  sm_value_cols <- grep("^(days_smoke_gt5|mean_smoke_pm)_", names(smk$district_year), value = TRUE)
  sm_avg <- smk$district_year[, lapply(.SD, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)), by = join_id, .SDcols = sm_value_cols]
  sm_avg[, year := 0L]
  sm_vals <- rbind(smk$district_year[, c("join_id", "year", sm_value_cols), with = FALSE], sm_avg, use.names = TRUE)
  setkey(sm_vals, year)
  sm_scatter_data <- merge(smk$district_year[year %in% 2010:2023, .(childs = mean(mean_smoke_pm_childs, na.rm = TRUE),
                                                                    hu = mean(mean_smoke_pm_hu_gfed, na.rm = TRUE)), by = join_id][is.finite(childs) & is.finite(hu)],
                           district_meta[, .(join_id, district_name, state)], by = "join_id")
}
sm_pal_for <- function(cols, yr_sel, metric) {
  v <- unlist(sm_vals[J(as.integer(yr_sel)), unique(cols), with = FALSE])
  br <- if (metric == "days_smoke_gt5") unique(c(0, 1, 2, 5, 10, 20, 40, max(40.1, max(v, na.rm = TRUE))))
        else unique(c(0, 0.25, 0.5, 1, 2, 4, 8, max(8.1, max(v, na.rm = TRUE))))
  colorBin("YlOrRd", domain = c(0, max(br)), bins = br, na.color = "#eeeeee", right = FALSE)
}

# PM2.5 page
pm_names <- c(ushighpm25 = "USHighPM2.5 (main)", globalhighpm25 = "GlobalHighPM2.5", nacr = "NACR (CMAQ)")
# A measure is a product with a district value: the area-weighted average or the highest cell, as on the ozone page
pm_measures <- c(ushighpm25 = "USHighPM2.5, district average (main)", ushighpm25max = "USHighPM2.5, highest cell",
                 globalhighpm25 = "GlobalHighPM2.5, district average", globalhighpm25max = "GlobalHighPM2.5, highest cell",
                 nacr = "NACR, district average", nacrmax = "NACR, highest cell")
pm_cols <- c(ushighpm25 = "#1f5f8b", ushighpm25max = "#7fb2d5", globalhighpm25 = "#d95f02", globalhighpm25max = "#f4a582",
             nacr = "#1b9e77", nacrmax = "#8fd1bb")
pm_metrics <- c("Days above 35 ug/m3 (EPA 24-hour standard)" = "days_pm25_gt35", "Days above 15 ug/m3 (WHO 24-hour guideline)" = "days_pm25_gt15")
pm_summary_text <- "Our PM2.5 results depend on which dataset we use, so this page sets the PM2.5 measures side by side, as we do for ozone and smoke. Our main measure comes from USHighPM2.5, which estimates daily total PM2.5 on a 1 km grid from 2010 to 2020 and correlates at 0.88 with EPA monitors. GlobalHighPM2.5, the same team's global product on the same grid, runs to 2022 and correlates at 0.77. It places more days above the WHO guideline of 15 ug/m3 than USHighPM2.5 in every year, and its highest cell sits much further above the district average. The NACR reanalysis, from a chemical transport model, correlates at 0.41 and places many more days above both thresholds. Under all three products, days above the WHO guideline fell over the decade and then jumped in the smoke year of 2020. A district's average misses about half the days when a monitor inside it tops the EPA standard of 35 ug/m3, while its highest grid cell catches almost all of them. Every measure finds more days above the WHO guideline in districts that serve more Black or Hispanic students."
pm_col <- function(measure, metric) paste0(metric, ifelse(grepl("max$", measure), "_max", ""), "_", sub("max$", "", measure))
if (has_pm25) {
  pm_names <- pm_names[names(pm_names) %in% pmk$yearly$product]
  pm_measures <- pm_measures[sub("max$", "", names(pm_measures)) %in% names(pm_names)]
  pm_value_cols <- grep("^days_pm25_gt(35|15)", names(pmk$district_year), value = TRUE)
  # district maps only for measures whose district values are public (not NACR)
  pm_map_measures <- pm_measures[pm_col(names(pm_measures), "days_pm25_gt35") %in% pm_value_cols]
  pm_right_default <- if ("globalhighpm25" %in% names(pm_map_measures)) "globalhighpm25" else names(pm_map_measures)[min(2, length(pm_map_measures))]
  pm_avg <- pmk$district_year[, lapply(.SD, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)), by = join_id, .SDcols = pm_value_cols]
  pm_avg[, year := 0L]
  pm_vals <- rbind(pmk$district_year[, c("join_id", "year", pm_value_cols), with = FALSE], pm_avg, use.names = TRUE)
  setkey(pm_vals, year)
  pm_ag <- pmk$agreement[product_a == "ushighpm25"]
  pm_ag_txt <- function(b, fmt) { r <- pm_ag[product_b == b]; if (nrow(r)) sprintf(fmt, r$spearman_gt15, r$spearman_gt35, r$pearson_annual_mean) else "" }
  pm_agree_text <- paste0(
    pm_ag_txt("globalhighpm25", " Across district-years in 2010-2020, USHighPM2.5 and GlobalHighPM2.5 rank districts with Spearman correlations of %.2f for days above 15 ug/m3 and %.2f for days above 35 ug/m3, and their annual means correlate at %.2f."),
    pm_ag_txt("nacr", " USHighPM2.5 and NACR agree less, at %.2f and %.2f, with annual means that correlate at %.2f."))
  pm_mon <- pmk$monitor[window == "2010-2020" & scope == "CONUS"]
  pm_r_text <- paste(pm_mon[, sprintf("%s %.2f", pm_names[product], r)], collapse = ", ")
}

race_from_term <- function(term) {
  out <- rep(NA_character_, length(term))
  for (r in names(race_labels)) out[grepl(paste0("race_", r), term)] <- r
  out
}

sig_label <- function(q) fifelse(!is.na(q) & q < 0.05, "Holds after correcting for multiple tests", "Does not hold after correction")

theme_site <- bs_theme(
  version = 5, bootswatch = "flatly", primary = "#1f5f8b",
  base_font = font_google("Source Sans 3"), heading_font = font_google("Source Sans 3")
)

note <- function(...) div(class = "text-muted small mb-2", ...)
summary_box <- function(...) div(class = "px-3 py-2 mb-2 border rounded bg-light", style = "font-size: 1.02rem; line-height: 1.45;", p(class = "mb-0", ...))
bh_note <- note("Because we run many tests at once, we adjust each p-value with the Benjamini-Hochberg method. A result with an adjusted p-value below 0.05 holds up after that correction.")

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
ui <- page_navbar(
  title = "Climate hazards and US school districts",
  theme = theme_site,
  header = useBusyIndicators(spinners = TRUE, pulse = TRUE),
  fillable = "Hazard map",

  nav_panel(
    "Hazard map",
    summary_box("Wildfire smoke reaches almost every school district in the country. The average district saw 21 smoke days in 2010 and 153 in 2023, and smoke days from 2010 to 2023 were most frequent across the Plains and the Midwest, from Oklahoma and Kansas up through Iowa and Minnesota. Extreme heat runs highest in Arizona, Nevada, Florida and California, tropical storms stay close to the Gulf and Atlantic coasts, and ozone above the federal standard is highest in California, with smaller pockets along the Northeast corridor and around Chicago. Choose a hazard and a year, then click any district to follow its own record over time."),
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        selectInput("map_hazard", "Hazard", hazard_choices),
        selectInput("map_year", "Year", c(setNames(0, paste(TREND_WINDOW, "average")), setNames(2023:2010, 2023:2010))),
        selectizeInput("map_search", "Find a district", choices = NULL,
                       options = list(placeholder = "Type a district name")),
        note("Click a district on the map, or search for one, to see its hazard history."),
        note("Heat days: days when the district's daily maximum temperature (PRISM, 800 m, averaged over the district) reached both 90°F and the district's own 95th percentile for May to September 2010-2014."),
        uiOutput("district_card"),
        plotlyOutput("district_ts", height = "260px")
      ),
      card(full_screen = TRUE, leafletOutput("map", height = "100%"))
    )
  ),

  nav_panel(
    "Trends",
    summary_box("Wildfire smoke days rose strongly from 2010 to 2023, by almost seven days a year in the average district, and they rose in every window we tested. Extreme heat swings with hot summers instead of climbing steadily. 2011 and 2012 were the hottest years in our record, so heat days dip slightly over the full period, by about a tenth of a day a year, even though they climb from 2013 to 2022. Days with two or more hazards rose slowly, by about one day every five to six years, although that rise depends on 2023 and the trend through 2022 is close to flat. Ozone days above the federal standard fell. The hazards also tend to arrive together. Districts saw about 2.7 times as many days with two or more hazards, and about 18 times as many with three or more, as they would if each hazard kept its own schedule."),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        selectInput("tr_hazard", "Hazard", hazard_choices),
        radioButtons("tr_metric", "Measure", c("Average days per district" = "mean_days", "Share of districts with at least one day (%)" = "pct_any")),
        note("Averages cover every district in the contiguous US with hazard data in that year. Heat days: days when the district's daily maximum temperature (PRISM, 800 m, averaged over the district) reached both 90°F and the district's own 95th percentile for May to September 2010-2014. Because the 2010-2014 baseline includes the hot summers of 2011 and 2012, later years show fewer heat days than a cooler baseline would give.")
      ),
      layout_columns(
        col_widths = c(6, 6, 6, 6),
        card(card_header("Across the country"), plotlyOutput("tr_nat")),
        card(card_header("By census region"), plotlyOutput("tr_reg")),
        card(card_header("By type of place"), plotlyOutput("tr_urb"),
             note("City, suburb, town and rural follow the National Center for Education Statistics locale codes.")),
        card(card_header("Hazards tend to strike on the same days"),
             plotlyOutput("tr_obsexp", height = "380px"),
             note(paste0("Each bar compares how often a combination happened from ", MAIN_TEXT, " with how often it would happen if each hazard arrived independently. A value of 3 means three times as often as chance would predict. Combinations that occur on fewer than 0.01 days a year are left out.")))
      ),
      card(card_header("How much each hazard changed per year depends on the years you start and end with"),
           note("Each bar shows the average yearly change in a district's hazard days, with a 95% confidence interval. The model compares each district with itself over time, so differences between places do not drive the result. Smoke rises whichever years we use. Heat days rise from 2013 to 2022 but dip slightly from 2010 to 2023, because the longer window includes the hot years 2011 and 2012 near its start, and multi-hazard days rise more slowly over the longer window. The rise in days with two or more hazards depends on 2023. Without 2023 it is close to flat."),
           plotlyOutput("tr_win", height = "380px"),
           DTOutput("tr_fe"),
           downloadLink("dl_page_trends", "Download these results (CSV)"))
    )
  ),

  nav_panel(
    "Disparities",
    summary_box("Districts that serve more Hispanic students face more extreme heat, more ozone and more days with several hazards at once, and their heat and multi-hazard gaps grew from 2010 to 2023. Districts that serve more Black students see more smoke, tropical storm and wildfire burn days, and their smoke gap widened fastest of all. Most of these gaps reflect where districts sit on the map. When we compare districts within the same county, the Hispanic heat gap shrinks from 2.7 to about 0.5 days a year, and child poverty explains none of it."),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 320,
        selectInput("dp_hazard", "Hazard", model_hazard_choices),
        selectInput("dp_model", "Comparison", c(
          "Within the same state and year" = "state_year_fe",
          "Same, also accounting for population density (main)" = "main",
          "Each district compared with itself over time" = "district_fe",
          "Within the same county" = "county",
          "Main, also accounting for child poverty" = "poverty",
          "Main, unified districts only" = "unified",
          "Main, also accounting for district size" = "area"
        ), selected = "main"),
        card(
          card_header("How to read these results"),
          p("Each estimate compares a district where all students belong to a group with one where none do, among districts in the same state and year. A value of 3 means about three more hazard days a year. The comparison of each district with itself instead follows each district over time."),
          p("Comparing districts within the same county shows how much of a gap remains between neighbouring districts. When the estimate shrinks there, most of the gap comes from where districts are located.")
        )
      ),
      layout_columns(
        col_widths = c(6, 6, 12),
        card(card_header("Extra hazard days a year for districts serving each group"), plotlyOutput("dp_coef"),
             note("Lines show 95% confidence intervals. An interval that crosses zero means we cannot rule out no difference.")),
        card(card_header("How fast each gap changed"), plotlyOutput("dp_year"),
             note(paste0("How fast the gap between districts with more and fewer students of each group grew or shrank each year from ", MAIN_TEXT, ". Positive values mean the gap widened. Labels give the adjusted p-value for each estimate."))),
        card(card_header("Where each gap is largest"), plotlyOutput("dp_strat", height = "360px"),
             note("Each cell repeats the analysis within one region or one type of place. Red cells mean more exposure for districts serving that group, and blue cells mean less. Stars mark p-values below 0.05 (*), 0.01 (**) and 0.001 (***)."),
             downloadLink("dl_page_disp", "Download these results (CSV)"))
      )
    )
  ),

  nav_panel(
    "School finance",
    summary_box("Districts exposed to more ozone and smoke raise less money locally and lean more on state aid. Each extra day with three or more hazards goes with about $169 less property tax revenue and $205 more state aid per pupil, in 2020 dollars, yet these districts still spend less on buildings and borrow less. Districts in hurricane-prone places raise more from local taxes, and hotter districts receive somewhat more state aid. The sharpest pattern ties heat, race and money together, because hotter districts that serve more Hispanic students have less revenue and fall further below the spending that adequate outcomes require. These are associations between places, not proof that hazards cause these differences."),
    navset_card_tab(
      nav_panel(
        "Hazards and revenue",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fn_hazard", "Hazard", model_hazard_choices),
            selectInput("fn_scope", "Districts", c("All districts" = "National", "Midwest", "Northeast", "South", "West",
                                                   "City", "Suburb", "Town", "Rural")),
            note(paste0("Each estimate shows how revenue, spending or debt per pupil differs with one more hazard day a year, comparing districts with similar population density and type of place, with state and year fixed effects, ", FIN_TEXT, ". All dollar amounts are in 2020 dollars, adjusted for inflation with the Consumer Price Index (CPI-U). Federal finance data end in 2020.")),
            bh_note
          ),
          plotlyOutput("fn_coef", height = "420px"),
          DTOutput("fn_table"),
          downloadLink("dl_page_fin", "Download these results (CSV)")
        )
      ),
      nav_panel(
        "Race and finance",
        layout_sidebar(
          sidebar = sidebar(selectInput("fr_hazard", "Hazard", model_hazard_choices),
                            note("Each value shows how the link between a hazard and a finance measure changes as a district's share of students from a group rises from none to all. A negative value means the hazard goes with less money in districts that serve more students from that group."),
                            bh_note),
          DTOutput("fr_table")
        )
      ),
      nav_panel(
        "Funding adequacy",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fa_hazard", "Hazard", model_hazard_choices),
            note("The funding gap from the District Cost Database is actual spending per pupil minus the estimated cost of reaching national-average test scores, in 2020 dollars. Negative values mean a shortfall. The models cover 2010 to 2023. We use the District Cost Database for non-commercial research. Source: Baker, Bruce D., Di Carlo, Matthew, Srikanth, Ajay, and Weber, Mark A. 2026. School Finance Indicators Database: District Cost Database 2026 (6th Release). Washington, DC: Albert Shanker Institute. Retrieved from: http://www.schoolfinancedata.org."),
            bh_note
          ),
          plotlyOutput("fa_coef", height = "320px"),
          card(card_header("How race shapes the link between hazards and the funding gap"), DTOutput("fa_race"),
               downloadLink("dl_page_dcd", "Download these results (CSV)"))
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
              "Federal revenue per pupil" = "rev_fed_pp", "Funding gap per pupil" = "dcd_fundinggap")),
            note(paste0("We group districts by their average exposure from ", MAIN_TEXT, ", from the least exposed quarter (Q1) to the most exposed (Q4). Lines follow the typical district in each group. Where many districts have no exposure at all, the groups are 'None' and thirds of the exposed districts."))
          ),
          plotlyOutput("fx_plot", height = "460px")
        )
      )
    )
  ),

  nav_panel(
    "Ozone data",
    summary_box("Our ozone results depend on which dataset we use, so this page sets three measures side by side. Our main measure comes from Liu et al. (2026), which estimates daily ozone on a grid of about 1 km and catches 72% of the days when EPA monitors recorded ozone above the federal standard. The Wang et al. (2025) product catches 44% of those days and covers only 2013 to 2022. The two products rank districts in much the same order, and their district averages correlate at 0.90, yet Wang shows ozone days creeping up while Liu shows them falling. Counting each district's worst grid cell instead of its average more than doubles its ozone days. Every measure finds more ozone in districts that serve more Hispanic students, and every measure ties ozone to less local revenue and more state aid."),
    card(card_header("The three ozone measures"),
         tags$table(class = "table table-sm small mb-1",
           tags$thead(tags$tr(tags$th("Measure"), tags$th("Grid"), tags$th("Ozone day"), tags$th("Years"), tags$th("Role"), tags$th("Source and license"))),
           tags$tbody(
             tags$tr(tags$td("Liu et al., district average"), tags$td("0.01 degree (about 1 km)"), tags$td("Daily maximum 8-hour average (MDA8) at or above 70 ppb"), tags$td("2010-2023"), tags$td("Main analysis"),
                     tags$td(HTML('Liu, Chu, Deziel & Chen (2026), <i>Environmental Science & Technology</i> 60, 14292-14306. Data: <a href="https://doi.org/10.60600/YU/M1WT9R" target="_blank">doi:10.60600/YU/M1WT9R</a>, CC BY 4.0'))),
             tags$tr(tags$td("Liu et al., highest cell"), tags$td("Same grid, using the district's highest cell each day"), tags$td("MDA8 at or above 70 ppb"), tags$td("2010-2023"), tags$td("Sensitivity"),
                     tags$td("Same data as above, CC BY 4.0")),
             tags$tr(tags$td("Wang et al., district average"), tags$td("0.1 degree (about 10 km)"), tags$td(HTML("MDA8 at or above 137.2 &micro;g/m&sup3;, which equals 70 ppb at 25 C")), tags$td("2013-2022"), tags$td("Sensitivity"),
                     tags$td(HTML('Wang et al. (2025), <i>Scientific Data</i> 12, 1710. Data: <a href="https://doi.org/10.5281/zenodo.16683952" target="_blank">doi:10.5281/zenodo.16683952</a>, CC BY 4.0')))
           )),
         note("We read the Wang et al. files with their longitudes in east-west order, as the files store them.")),
    layout_columns(
      col_widths = c(12),
      card(card_header("Ozone days per district under two measures"),
           layout_columns(col_widths = c(4, 4, 4),
             selectInput("oz_left", "Left map", c("Liu et al., district average" = "liu", "Liu et al., highest cell" = "liumax", "Wang et al., district average" = "wang"), "liu"),
             selectInput("oz_right", "Right map", c("Liu et al., district average" = "liu", "Liu et al., highest cell" = "liumax", "Wang et al., district average" = "wang"), "wang"),
             selectInput("oz_year", "Year", c("Average of the years each measure covers" = "0", setNames(2010:2023, 2010:2023)), "0")),
           layout_columns(col_widths = c(6, 6),
             leafletOutput("oz_map_left", height = "380px"), leafletOutput("oz_map_right", height = "380px")),
           note("Both maps share one color scale. Wang et al. has no data before 2013 or after 2022, so those years show in gray."))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("How often each product catches the days EPA monitors reach 70 ppb"),
           plotlyOutput("oz_monitor", height = "340px"),
           note("We matched each EPA Air Quality System monitor to the grid cell that contains it for 2013, 2017 and 2022. The bars show the share of monitor days at or above 70 ppb on which the product also reached 70 ppb. Across all monitor days, Liu et al. correlates with monitors at 0.98 and Wang et al. at 0.90.")),
      card(card_header("District averages, Liu et al. against Wang et al., 2013-2022"),
           plotlyOutput("oz_scatter", height = "340px"),
           note("Each point is one district. Points above the line have more ozone days under Liu et al."))
    ),
    card(card_header("Average ozone days per district, by year"), plotlyOutput("oz_trend", height = "340px"),
         note("Averages cover every district in the contiguous US with data in that year.")),
    layout_columns(
      col_widths = 12,
      card(card_header("Key estimates under each measure"), plotOutput("oz_coefs", height = "780px"),
           note("Dots show estimates and lines show 95% confidence intervals. Race and trend models use 2013-2022, the years all three measures share. Finance models use each measure's own years through 2020. The q-value beside each line is the Benjamini-Hochberg adjusted p-value."),
           downloadLink("dl_page_oz", "Download these results (CSV)"))
    )
  ),

  if (has_smoke) nav_panel(
    "Smoke data",
    summary_box(sm_summary_text),
    card(card_header("The smoke products"),
         tags$table(class = "table table-sm small mb-1",
           tags$thead(tags$tr(tags$th("Product"), tags$th("What it estimates"), tags$th("Grid"), tags$th("Years"), tags$th("Role"), tags$th("Source and license"))),
           tags$tbody(
             tags$tr(tags$td("Childs et al."), tags$td("Wildfire smoke PM2.5 from monitors, satellite smoke plumes and machine learning"), tags$td("10 km"), tags$td("2010-2023"), tags$td("Main analysis"),
                     tags$td(HTML('Childs et al. (2022), <i>Environmental Science & Technology</i> 56, 13607-13621, <a href="https://doi.org/10.1021/acs.est.2c02934" target="_blank">doi:10.1021/acs.est.2c02934</a>'))),
             tags$tr(tags$td("Hu et al., GFED and QFED"), tags$td("PM2.5 from all fires in the emission inventory, including prescribed and agricultural burns, from GEOS-Chem corrected with machine learning. The two versions use different fire emission inventories."), tags$td("0.25 degree (about 25 km)"), tags$td("2010-2023"), tags$td("Sensitivity"),
                     tags$td(HTML('Y. Hu et al. (2025), <i>Earth System Science Data</i> 17, 3741-3756. Data: <a href="https://doi.org/10.5281/zenodo.15493914" target="_blank">doi:10.5281/zenodo.15493914</a> and <a href="https://doi.org/10.5281/zenodo.15496596" target="_blank">doi:10.5281/zenodo.15496596</a>, CC BY 4.0'))),
             tags$tr(tags$td("Wilkins and Connolly, CMAQ"), tags$td("PM2.5 from wildfires and prescribed burns, from the EPA CMAQ model"), tags$td("12 km"), tags$td("2010-2018"), tags$td("Sensitivity"),
                     tags$td(HTML('Wilkins and Connolly (2024), Dryad, <a href="https://doi.org/10.5061/dryad.sxksn03b3" target="_blank">doi:10.5061/dryad.sxksn03b3</a>, CC0'))),
             tags$tr(tags$td("Qiu et al., GEOS-Chem and CMAQ"), tags$td("Smoke PM2.5 from two chemical transport models"), tags$td("10 km (Childs grid)"), tags$td("2020"), tags$td("Check against stations"),
                     tags$td(HTML('Qiu et al. (2024), <i>Environmental Science & Technology</i> 58, 22880-22893, <a href="https://doi.org/10.1021/acs.est.4c05922" target="_blank">doi:10.1021/acs.est.4c05922</a>. Data linked from <a href="https://github.com/mhqiu/smokePM_mortality_evaluate" target="_blank">GitHub</a>, MIT license'))),
             tags$tr(tags$td("NOAA HMS plumes"), tags$td("Smoke plumes that analysts draw from satellite images, rated light, medium or heavy. They show smoke anywhere in the air column, not only at the ground."), tags$td("Polygons"), tags$td("2010-2023"), tags$td("Sensitivity"),
                     tags$td(HTML('NOAA Hazard Mapping System, <a href="https://www.ospo.noaa.gov/products/land/hms.html" target="_blank">ospo.noaa.gov</a>, public domain')))
           )),
         note("Every product uses the same rule as the main analysis: a district takes the value at its centroid, using that year's boundary. Models that run on PM2.5 from all fires put a little smoke almost everywhere almost every day, so this page compares days above 5 ug/m3 and the annual mean rather than days above 0.")),
    card(card_header("Smoke per district under two products"),
         layout_columns(col_widths = c(3, 3, 3, 3),
           selectInput("sm_left", "Left map", setNames(names(sm_names), sm_names), "childs"),
           selectInput("sm_right", "Right map", setNames(names(sm_names), sm_names), "hu_gfed"),
           selectInput("sm_metric", "Measure", sm_metrics, "days_smoke_gt5"),
           selectInput("sm_year", "Year", c("Average of the years each product covers" = "0", setNames(2010:2023, 2010:2023)), "0")),
         layout_columns(col_widths = c(6, 6),
           leafletOutput("sm_map_left", height = "380px"), leafletOutput("sm_map_right", height = "380px")),
         note("Both maps share one color scale. Wilkins and Connolly has no data after 2018, so those years show in gray.")),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("How often each product catches the station days above 5 ug/m3, January to November 2020"),
           plotlyOutput("sm_station", height = "340px"),
           note("Qiu et al. (2024) estimated smoke PM2.5 at EPA monitors for January to November 2020, as the monitor's PM2.5 on a smoke day minus its usual level. The bars show the share of station days above 5 ug/m3 on which the product, at the station's 10 km cell, was also above 5 ug/m3. Childs et al. trained on these monitors, so its agreement is partly in-sample.")),
      card(card_header("District averages, Childs et al. against Hu et al. (GFED), 2010-2023"),
           plotlyOutput("sm_scatter", height = "340px"),
           note("Each point is one district's average annual mean smoke PM2.5. Points above the line have more smoke under Childs et al."))
    ),
    card(card_header("Average smoke per district, by year"),
         plotlyOutput("sm_trend", height = "340px"),
         note("The measure follows the choice above the maps. Averages cover every district in the contiguous US with data in that year.")),
    card(card_header("Key estimates under each product, 2010-2018"), plotOutput("sm_coefs", height = "1150px"),
         note("Dots show estimates and lines show 95% confidence intervals. All models use 2010-2018, the years every product covers. Trend models compare each district with itself, and race models compare districts in the same state and year with similar population density, as in the main analysis. Days with 2+ hazards swap the main smoke measure for the product's days above 5 ug/m3 (for HMS, a medium or heavy plume) and keep heat, ozone, storms and burn zones as they are. The q-value beside each line is the Benjamini-Hochberg adjusted p-value."),
         downloadLink("dl_page_sm", "Download these results (CSV)"))
  ),
  if (has_pm25) nav_panel(
    "PM2.5 data",
    summary_box(pm_summary_text),
    card(card_header("The PM2.5 measures"),
         tags$table(class = "table table-sm small mb-1",
           tags$thead(tags$tr(tags$th("Measure"), tags$th("Grid"), tags$th("What it estimates"), tags$th("Years"), tags$th("Role"), tags$th("Source and license"))),
           tags$tbody(
             tags$tr(tags$td("USHighPM2.5, district average"), tags$td("0.01 degree (about 1 km)"), tags$td("Daily total PM2.5 from monitors, satellites, reanalysis and machine learning, with no gaps"), tags$td("2010-2020"), tags$td("Main PM2.5 measure"),
                     tags$td(HTML('Wei, Wang, Li et al. (2023), <i>The Lancet Planetary Health</i> 7, e963-e975. Data: <a href="https://doi.org/10.5281/zenodo.7884640" target="_blank">doi:10.5281/zenodo.7884640</a>, CC BY 4.0'))),
             tags$tr(tags$td("USHighPM2.5, highest cell"), tags$td("Same grid, using the district's highest cell each day"), tags$td("As above"), tags$td("2010-2020"), tags$td("Sensitivity"),
                     tags$td("Same data as above, CC BY 4.0")),
             tags$tr(tags$td("GlobalHighPM2.5, district average and highest cell"), tags$td("0.01 degree (about 1 km)"), tags$td("The same team's global daily product, cut to the US"), tags$td("2010-2022"),
                     tags$td("Sensitivity"),
                     tags$td(HTML('Wei, Li, Lyapustin et al. (2023), <i>Nature Communications</i> 14, 8349. Data: <a href="https://doi.org/10.5281/zenodo.21975240" target="_blank">doi:10.5281/zenodo.21975240</a>, CC BY 4.0'))),
             tags$tr(tags$td("NACR 1.0, district average and highest cell"), tags$td("12 km"), tags$td("Daily total PM2.5 from the CMAQ chemical transport model with fire emissions"), tags$td("2010-2021"), tags$td("Model check, national results only"),
                     tags$td(HTML('Tong (2025), George Mason University Dataverse, <a href="https://doi.org/10.13021/ORC2020/PME0RX" target="_blank">doi:10.13021/ORC2020/PME0RX</a>. The provider limits it to research use, so this page shows no NACR district values.'))),
             tags$tr(tags$td("EPA monitors"), tags$td("Monitor sites"), tags$td("Measured daily PM2.5 (parameter 88101)"), tags$td("2010-2022"), tags$td("Reference"),
                     tags$td(HTML('US EPA Air Quality System, <a href="https://aqs.epa.gov/aqsweb/airdata/download_files.html" target="_blank">pre-generated daily files</a>, public domain')))
           )),
         note("A district takes the area-weighted mean of the grid cells inside its boundary that year, or the highest of those cells. A day counts when that value is above 35 ug/m3, the EPA 24-hour standard, or above 15 ug/m3, the WHO 2021 24-hour guideline. Total PM2.5 includes wildfire smoke, so it does not enter the counts of days with two or more hazards.")),
    card(card_header("High PM2.5 days per district under two measures"),
         layout_columns(col_widths = c(3, 3, 3, 3),
           selectInput("pm_left", "Left map", setNames(names(pm_map_measures), pm_map_measures), "ushighpm25"),
           selectInput("pm_right", "Right map", setNames(names(pm_map_measures), pm_map_measures), pm_right_default),
           selectInput("pm_metric", "Measure", pm_metrics, "days_pm25_gt15"),
           selectInput("pm_year", "Year", c("Average of the years each measure covers" = "0", setNames(2010:2022, 2010:2022)), "0")),
         layout_columns(col_widths = c(6, 6),
           leafletOutput("pm_map_left", height = "380px"), leafletOutput("pm_map_right", height = "380px")),
         note("Both maps share one color scale. USHighPM2.5 has no data after 2020, so those years show in gray. NACR district values are not shown, for the reason given in the table above.")),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("How often each measure catches the days EPA monitors exceed each threshold, 2010-2020"),
           plotlyOutput("pm_monitor", height = "340px"),
           note(paste0("We matched each EPA Air Quality System monitor day with the district that contains the monitor. The bars show the share of monitor days above each threshold on which the measure was also above it. Across all monitor days, the district averages correlate with the monitors at ", pm_r_text, "."))),
      card(card_header("District averages under the two measures chosen above"),
           plotlyOutput("pm_scatter", height = "340px"),
           note(paste0("Each point is one district's average over the years each measure covers, for the threshold chosen above the maps. Points above the line have more days under the right-hand map's measure.", pm_agree_text)))
    ),
    card(card_header("Average high PM2.5 days per district, by year"), plotlyOutput("pm_trend", height = "340px"),
         note("The threshold follows the choice above the maps. Averages cover every district in the contiguous US with data in that year.")),
    card(card_header("Key estimates under each measure, 2010-2020"), plotOutput("pm_coefs", height = "900px"),
         note("Dots show estimates and lines show 95% confidence intervals. All models use 2010-2020, the years every product covers. Trend models compare each district with itself, and race models compare districts in the same state and year with similar population density, as in the main analysis. The q-value beside each line is the Benjamini-Hochberg adjusted p-value."),
         downloadLink("dl_page_pm", "Download these results (CSV)"))
  ),
  oc_panel(),
  nav_panel(
    "Colorado case study",
    div(class = "px-3 py-2 mb-2 border rounded bg-light", style = "font-size: 1.02rem; line-height: 1.45;",
        p(class = "mb-2", "Colorado’s school facility records allow us to examine whether districts with the greatest hazard exposure also have older buildings, poorer facility conditions or greater HVAC repair needs. After accounting for multiple comparisons, we found little evidence of such associations, although greater smoke exposure showed a modest association with lower facility adequacy before that correction. HVAC repair needs were substantial across the state, amounting to about 70% of HVAC replacement costs in the median district."),
        p(class = "mb-2", "The state’s inventory of individual HVAC systems reveals more pronounced geographic disparities in access to cooling. About 18% of Colorado school campuses lacked central cooling, such as a chiller or large rooftop unit, relying instead on small split systems or having no recorded cooling at all. These campuses were most common in two settings. In cooler, high-elevation rural areas and mountain towns, 31% of rural campuses and 29% of town campuses lacked central cooling. Many of the remaining campuses without central cooling were in Denver, where 40% lacked it at the time of assessment."),
        p(class = "mb-0", "Heat exposure explained little of this geographic pattern. Campuses exposed to greater heat were somewhat more likely to have central cooling, but this association shrank by more than half after adjusting for elevation. Most Denver assessments date to around 2020, and the district has since installed air conditioning in many schools through its 2020 and 2024 bond programs. The inventory therefore likely overstates the current cooling gap in Denver.")),
    uiOutput("co_ui")
  ),

  nav_panel(
    "Download data",
    summary_box("Everything on this site is free to download. You can take the district-year hazard data for any states and years, the boundaries we used for the map, and every results table behind the charts. Please cite our paper and the original data sources below when you use them. Because the smoke data carry a share-alike license, the district hazard file is shared under CC BY-SA 4.0."),
    layout_columns(
      col_widths = c(6, 6, 6, 6),
      card(
        card_header("District hazard data, 2010-2023"),
        p("One row per district and year, with each hazard's days, days with two or more and three or more hazards, enrollment, the share of students in each group, child poverty and revenue per pupil. Revenue covers 2010 to 2020."),
        selectizeInput("dl_states", "States (leave empty for all)", choices = sort(unique(dy$state)), multiple = TRUE),
        sliderInput("dl_years", "Years", min = 2010, max = 2023, value = c(2010, 2023), sep = "", step = 1),
        textOutput("dl_count"),
        downloadButton("dl_panel", "Download CSV", class = "mt-2 btn-primary")
      ),
      card(
        card_header("Results tables"),
        p("The estimates behind each chart, with standard errors, p-values and adjusted p-values."),
        selectInput("dl_table", "Table", names(result_tables)),
        downloadButton("dl_results", "Download CSV", class = "mt-2 btn-primary")
      ),
      card(
        card_header("District boundaries"),
        p("NCES school district boundaries for 2023, simplified for the web. Each district carries the same ID (join_id) as the hazard data."),
        downloadButton("dl_geo", "Download GeoJSON", class = "mt-2 btn-primary")
      ),
      card(
        card_header("Data dictionary"),
        p("Each column in the district hazard file, with its units and source."),
        downloadButton("dl_dict", "Download CSV", class = "mt-2 btn-primary")
      )
    ),
    card(card_header("Columns in the district hazard file"), DTOutput("dict_table")),
    card(
      card_header("Sources and terms of use"),
      tags$ul(
        tags$li("Ozone: Liu, R., Chu, L., Deziel, N. C. & Chen, K. (2026), Environmental Science & Technology 60, 14292-14306. Data on Yale Dataverse (doi:10.60600/YU/M1WT9R) under CC BY 4.0."),
        tags$li("Ozone sensitivity analysis: Wang, R. et al. (2025), Scientific Data 12, 1710. Data on Zenodo (doi:10.5281/zenodo.16683952) under CC BY 4.0."),
        tags$li("Extreme heat: PRISM Climate Group, Oregon State University, daily 800 m maximum temperature. PRISM's terms allow free reproduction and distribution with credit to PRISM, its web address and the date of access."),
        tags$li("Wildfire smoke: Childs, M. L. et al. (2022), Environmental Science & Technology 56, 13607-13621. Data on Harvard Dataverse (doi:10.7910/DVN/DJVMTV) under CC BY-SA 4.0, so tables that include our smoke values are shared under the same license."),
        tags$li("Wildfire burn zones: Wilner, L. et al. (2025), Scientific Data 12, 1948. Data on Harvard Dataverse (doi:10.7910/DVN/DWILBW) under CC0 1.0."),
        tags$li("Tropical storms: Knapp, K. R. et al. (2010), Bulletin of the American Meteorological Society 91, 363-376 (IBTrACS, NOAA NCEI, open access), with wind fields from the StormR R package."),
        tags$li("Boundaries, enrollment, poverty and finance: NCES EDGE, the Common Core of Data and Census SAIPE, through the Urban Institute Education Data Portal under the Open Data Commons Attribution License (ODC-By) 1.0."),
        tags$li("Funding gaps: Baker, Bruce D., Di Carlo, Matthew, Srikanth, Ajay, and Weber, Mark A. 2026. School Finance Indicators Database: District Cost Database 2026 (6th Release). Washington, DC: Albert Shanker Institute. Retrieved from: http://www.schoolfinancedata.org. We use these data for non-commercial research under the database's data use agreement. The district file leaves these columns out, so please download them from schoolfinancedata.org. Our results tables include our estimates only."),
        tags$li("Test scores: Reardon, S. F., Fahle, E. M., Ho, A. D., Shear, B. R., Saliba, J., Min, J., Shim, J. & Kalogrides, D. (2026). Stanford Education Data Archive (Version SEDA 2025.2), doi:10.25740/np279jm6134. We use SEDA under its data use agreement and share our model estimates only, not SEDA's district scores."),
        tags$li("Chronic absenteeism: US Department of Education, Office for Civil Rights, Civil Rights Data Collection (2013-14, 2015-16, 2017-18), through the Urban Institute Education Data Portal, and ED Data Express chronic absenteeism files (EDFacts FS195, 2020-21 to 2022-23)."),
        tags$li("Colorado school outcomes: Colorado Department of Education, CMAS math and ELA school results (2015-2019, 2021-2023) and attendance rates by school (2019-20 to 2022-23)."),
        tags$li("Mixture analysis: Keil, A. P. et al. (2020), Environmental Health Perspectives 128, 047004."),
        tags$li("State facility data: the Colorado Department of Education's Statewide Facility Assessment and its statewide HVAC systems inventory. We share our model results and group summaries here, not the facility records themselves.")
      )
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
  # The first view is colored in renderLeaflet itself, so the map never shows gray
  # polygons while the server is still busy. Later changes go through the restyle handler.
  map_fill <- function(hazard, yr_sel) {
    vals <- map_values[J(as.integer(yr_sel)), c("join_id", hazard), with = FALSE]
    setnames(vals, 2, "v")
    vals <- vals[match(districts$join_id, join_id)]
    pal <- map_pal_for(hazard, yr_sel)
    cols <- pal(vals$v); cols[is.na(cols)] <- "#eeeeee"
    list(cols = cols, pal = pal, v = vals$v)
  }
  map_legend_title <- function(hazard, year) {
    yr <- if (year == "0") paste(TREND_WINDOW, "average") else year
    HTML(paste0(hazard_labels[[hazard]], "<br>", yr))
  }
  output$map <- renderLeaflet({
    h0 <- isolate(input$map_hazard) %||% names(hazard_labels)[1]
    y0 <- isolate(input$map_year) %||% "0"
    f0 <- map_fill(h0, y0)
    leaflet(districts, options = leafletOptions(preferCanvas = TRUE)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      setView(-96, 38.5, 4) |>
      addLegend("bottomright", pal = f0$pal, values = f0$v, opacity = 0.9,
                title = map_legend_title(h0, y0), labFormat = labelFormat(digits = 1)) |>
      addPolygons(layerId = ~join_id, weight = 0.2, color = "#666666", fillOpacity = 0.8,
                  fillColor = f0$cols, label = ~paste0(district_name, ", ", state),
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

  observeEvent(list(input$map_ready, input$map_hazard, input$map_year), {
    req(input$map_ready, input$map_hazard, input$map_year)
    f <- map_fill(input$map_hazard, input$map_year)
    session$sendCustomMessage("restyle", list(ids = districts$join_id, colors = f$cols))
    leafletProxy("map") |> clearControls() |>
      addLegend("bottomright", pal = f$pal, values = f$v, opacity = 0.9,
                title = map_legend_title(input$map_hazard, input$map_year), labFormat = labelFormat(digits = 1))
  }, ignoreInit = TRUE)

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
                 tags$thead(tags$tr(tags$th("Hazard"), tags$th(style = "text-align:right", if (yr == 0) "Average" else yr))),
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
    d[, measure := gsub("\\btc\\b", "tropical storm", measure)]
    d[, ratio := observed / expected]
    d <- d[order(ratio)]
    d[, measure := factor(measure, levels = measure)]
    plot_ly(d, y = ~measure, x = ~ratio, type = "bar", orientation = "h", marker = list(color = "#1f5f8b"),
            hovertext = ~sprintf("%s: %.1f times chance (%.2f observed vs %.2f expected days)", measure, ratio, observed, expected),
            hoverinfo = "text") |>
      layout(xaxis = list(title = "Times as often as chance would predict", type = "log"), yaxis = list(title = ""),
             shapes = list(list(type = "line", x0 = 1, x1 = 1, y0 = -0.5, y1 = nrow(d) - 0.5, line = list(dash = "dash", color = "#888888"))),
             margin = list(l = 110, r = 40))
  })
  win <- copy(trends$windows)[, years := sub(" .*", "", window)]
  output$tr_win <- renderPlotly({
    d <- win[years %in% c(TREND_WINDOW, COMPARE_WINDOW)]
    d[, hazard := factor(hazard, levels = rev(unique(win$hazard)))]
    d[, years := factor(years, levels = c(COMPARE_WINDOW, TREND_WINDOW))]
    plot_ly(d, y = ~hazard, x = ~slope_days_per_year, color = ~years, colors = c("#9bb8cf", "#1f5f8b"),
            type = "bar", orientation = "h",
            error_x = list(type = "data", array = 1.96 * d$std_error, color = "#444444"),
            hovertext = ~sprintf("%s, %s: %+.2f days per year", hazard, years, slope_days_per_year), hoverinfo = "text") |>
      layout(barmode = "group", xaxis = list(title = "Change in days per year", zeroline = TRUE),
             yaxis = list(title = ""), legend = list(orientation = "h", y = 1.08, traceorder = "reversed"),
             margin = list(l = 150))
  })
  output$tr_fe <- renderDT({
    d <- win[years %in% c(TREND_WINDOW, COMPARE_WINDOW),
             .(cell = sprintf("%+.2f (%+.2f to %+.2f)", slope_days_per_year, ci_low, ci_high)), by = .(Hazard = hazard, years)]
    d <- dcast(d, Hazard ~ years, value.var = "cell")[match(unique(win$hazard), Hazard)]
    setcolorder(d, c("Hazard", TREND_WINDOW, COMPARE_WINDOW))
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
      spec_sel <- switch(m, main = "Main: state-year FE + log(pop density)", county = "county FE + state-year FE",
                         poverty = "+ child poverty share", unified = "unified districts only", area = "+ log district area")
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
      layout(xaxis = list(title = list(text = "Extra hazard days per year", standoff = 10), zeroline = TRUE, automargin = TRUE),
             yaxis = list(title = "", automargin = TRUE), margin = list(b = 60, l = 10, r = 20))
  })
  output$dp_year <- renderPlotly({
    h <- model_hazard[[input$dp_hazard]]
    d <- disp$race[model_name == "race_by_year" & outcome == h & grepl("year", term) & grepl("race_", term),
                   .(term, estimate, se = std_error, q = q_bh)]
    d[, group := race_labels[race_from_term(term)]]
    validate(need(nrow(d) > 0, "No estimates for this hazard."))
    d[, qlab := fifelse(q < 0.001, "q < 0.001", sprintf("q = %.3f", q))]
    span <- max(abs(d$estimate) + 1.96 * d$se)
    pad <- 0.12 * span
    d[, ylab := fifelse(estimate >= 0, estimate + 1.96 * se + pad, estimate - 1.96 * se - pad)]
    rng <- c(min(0, min(d$ylab)) - pad, max(0, max(d$ylab)) + pad)
    plot_ly(d, x = ~group, y = ~estimate, type = "bar", marker = list(color = "#1f5f8b"),
            error_y = list(type = "data", array = 1.96 * d$se, color = "#444444"),
            hovertext = ~sprintf("%s: %.3f per year (%s, adjusted for multiple tests)", group, estimate, qlab), hoverinfo = "text") |>
      add_annotations(x = d$group, y = d$ylab, text = d$qlab, showarrow = FALSE, font = list(size = 11, color = "#333333")) |>
      layout(yaxis = list(title = "Change in the gap per year (days)", range = rng), xaxis = list(title = ""),
             showlegend = FALSE)
  })
  output$dp_strat <- renderPlotly({
    h <- model_hazard[[input$dp_hazard]]
    d <- disp$strat[outcome == h & grepl("^race_", term)]
    d[, group := race_labels[race_from_term(term)]]
    d <- d[!is.na(group)]
    validate(need(nrow(d) > 0, "No stratified estimates for this hazard."))
    stars <- function(p) fcase(p < 0.001, "***", p < 0.01, "**", p < 0.05, "*", default = "")
    d[, lab := sprintf("%.2f%s", estimate, stars(p_value))]
    d[, hov := sprintf("%s, %s: %.3f (standard error %.3f), adjusted p = %.3g", group, group_value, estimate, std_error, q_bh)]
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
  output$fn_coef <- renderPlotly(coef_dot(copy(fin_sel()), "2020 dollars per pupil per hazard day"))
  output$fn_table <- renderDT({
    d <- fin_sel()[, .(Outcome = outcome_label, Estimate = round(estimate, 2), SE = round(se, 2),
                       `p-value` = signif(p, 2), `Adjusted p (BH)` = signif(q_bh, 2), `District-years` = n_obs)]
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })
  output$fr_table <- renderDT({
    h <- model_hazard[[input$fr_hazard]]
    d <- fin$race[hazard_label == h & race_label != "white",
                  .(Outcome = outcome_label, Group = nice_race(race_label), Interaction = round(interaction_estimate, 1),
                    SE = round(interaction_se, 1), `Adjusted p (BH)` = signif(q_bh, 2))]
    datatable(d, rownames = FALSE, filter = "top", options = list(pageLength = 15))
  })
  output$fa_coef <- renderPlotly({
    validate(need(nrow(fin$dcd) > 0, "Funding gap models are not available."))
    coef_dot(copy(fin$dcd[hazard_label == model_hazard[[input$fa_hazard]]]), "Change per hazard day")
  })
  output$fa_race <- renderDT({
    validate(need(nrow(fin$dcd_race) > 0, "Funding gap race interactions are not available."))
    d <- fin$dcd_race[hazard_label == model_hazard[[input$fa_hazard]] & race_label != "white",
                      .(Outcome = outcome_label, Group = nice_race(race_label), Interaction = signif(interaction_estimate, 3),
                        SE = signif(interaction_se, 2), `Adjusted p (BH)` = signif(q_bh, 2))]
    datatable(d, rownames = FALSE, options = list(pageLength = 20, dom = "tp"))
  })
  output$fx_plot <- renderPlotly({
    d <- fin$explorer[hazard == input$fx_hazard]
    validate(need(input$fx_var %in% names(d), "This measure is not available."))
    plot_ly(d[order(quartile, year)], x = ~year, y = as.formula(paste0("~", input$fx_var)), color = ~quartile,
            type = "scatter", mode = "lines+markers") |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Median district, 2020 dollars per pupil"),
             legend = list(title = list(text = "Exposure group")))
  })

  # ---------------- Downloads ----------------
  dl_subset <- reactive({
    d <- dy[year >= input$dl_years[1] & year <= input$dl_years[2]]
    if (length(input$dl_states)) d <- d[state %in% input$dl_states]
    d[, c("join_id", "district_name", "state", "st", "region", "urbanicity", "year", setdiff(dict$column, c("join_id", "district_name", "state", "st", "region", "urbanicity", "year"))), with = FALSE]
  })
  output$dl_count <- renderText(sprintf("%s rows selected", format(nrow(dl_subset()), big.mark = ",")))
  output$dl_panel <- downloadHandler(
    filename = function() sprintf("school_district_hazards_%s_%s.csv", input$dl_years[1], input$dl_years[2]),
    content = function(file) fwrite(dl_subset(), file)
  )
  output$dl_results <- downloadHandler(
    filename = function() paste0(gsub("[^a-z0-9]+", "_", tolower(input$dl_table)), ".csv"),
    content = function(file) fwrite(result_tables[[input$dl_table]](), file)
  )
  output$dl_dict <- downloadHandler(filename = "data_dictionary.csv", content = function(file) fwrite(dict, file))
  output$dl_geo <- downloadHandler(
    filename = "school_district_boundaries_2023_simplified.geojson",
    content = function(file) sf::st_write(districts[, c("join_id", "district_name", "state")], file, driver = "GeoJSON", quiet = TRUE)
  )
  output$dict_table <- renderDT(datatable(dict, rownames = FALSE, class = "compact stripe", options = list(pageLength = 30, dom = "t", scrollX = TRUE)))
  page_download <- function(tables) downloadHandler(
    filename = function() paste0(gsub("[^a-z0-9]+", "_", tolower(tables[1])), ".csv"),
    content = function(file) fwrite(rbindlist(lapply(tables, function(t) copy(result_tables[[t]]())[, table := t]), fill = TRUE), file)
  )
  output$dl_page_trends  <- page_download(c("Trends: national averages by year", "Trends: yearly change per hazard, by year window"))
  output$dl_page_disp    <- page_download(c("Disparities: estimates for each model", "Disparities: robustness checks (county, poverty, size)"))
  output$dl_page_fin     <- page_download(c("Finance: hazards and revenue, all districts", "Finance: race interactions"))
  output$dl_page_dcd     <- page_download(c("Funding adequacy: hazards and the funding gap", "Funding adequacy: race interactions"))


  # ---------------- Ozone data ----------------
  oz_fill <- function(product, yr_sel, pal) {
    vals <- oz_vals[J(as.integer(yr_sel)), c("join_id", product), with = FALSE]
    setnames(vals, 2, "v")
    cols <- pal(vals[match(districts$join_id, join_id)]$v); cols[is.na(cols)] <- "#eeeeee"
    cols
  }
  oz_map_base <- function(id, input_id, default) renderLeaflet({
    p0 <- isolate(input[[input_id]]) %||% default
    y0 <- isolate(input$oz_year) %||% "0"
    pal0 <- oz_pal_for(c(isolate(input$oz_left) %||% "liu", isolate(input$oz_right) %||% "wang"), y0)
    leaflet(districts, options = leafletOptions(preferCanvas = TRUE)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-97, 38.5, 4) |>
      addLegend("bottomright", pal = pal0, values = c(0, 20), opacity = 0.9, title = HTML(paste0(oz_names[[p0]], "<br>ozone days")), labFormat = labelFormat(digits = 1)) |>
      addPolygons(layerId = ~join_id, weight = 0.1, color = "#888888", fillOpacity = 0.85, fillColor = oz_fill(p0, y0, pal0),
                  label = ~paste0(district_name, ", ", state)) |>
      onRender(sprintf("function(el, x) { var map = this;
        Shiny.addCustomMessageHandler('restyle_%s', function(msg) {
          for (var i = 0; i < msg.ids.length; i++) { var l = map.layerManager.getLayer('shape', msg.ids[i]); if (l) l.setStyle({fillColor: msg.colors[i]}); } });
        Shiny.setInputValue('%s_ready', Date.now()); }", id, id))
  })
  output$oz_map_left  <- oz_map_base("oz_map_left", "oz_left", "liu")
  output$oz_map_right <- oz_map_base("oz_map_right", "oz_right", "wang")
  oz_restyle <- function(id, product) {
    pal <- oz_pal_for(c(input$oz_left, input$oz_right), input$oz_year)
    session$sendCustomMessage(paste0("restyle_", id), list(ids = districts$join_id, colors = oz_fill(product, input$oz_year, pal)))
    leafletProxy(id) |> clearControls() |>
      addLegend("bottomright", pal = pal, values = c(0, 20), opacity = 0.9, title = HTML(paste0(oz_names[[product]], "<br>ozone days")), labFormat = labelFormat(digits = 1))
  }
  observeEvent(list(input$oz_map_left_ready, input$oz_left, input$oz_year, input$oz_right), { req(input$oz_map_left_ready, input$oz_left, input$oz_year); oz_restyle("oz_map_left", input$oz_left) }, ignoreInit = TRUE)
  observeEvent(list(input$oz_map_right_ready, input$oz_right, input$oz_year, input$oz_left), { req(input$oz_map_right_ready, input$oz_right, input$oz_year); oz_restyle("oz_map_right", input$oz_right) }, ignoreInit = TRUE)

  output$oz_monitor <- renderPlotly({
    d <- melt(oz$monitor[scope %in% c("CONUS", "West", "South", "Midwest", "Northeast")], id.vars = "scope",
              measure.vars = c("hit_rate_liu", "hit_rate_wang"), variable.name = "product", value.name = "rate")
    d[, product := fifelse(product == "hit_rate_liu", "Liu et al.", "Wang et al.")]
    d[, scope := factor(fifelse(scope == "CONUS", "All US", scope), levels = c("All US", "West", "South", "Midwest", "Northeast"))]
    plot_ly(d, x = ~scope, y = ~100 * rate, color = ~product, colors = c("#1f5f8b", "#d95f02"), type = "bar",
            text = ~sprintf("%.0f%%", 100 * rate), textposition = "outside", hoverinfo = "text") |>
      layout(barmode = "group", yaxis = list(title = "Monitor exceedance days caught (%)", range = c(0, 100)), xaxis = list(title = ""),
             legend = list(orientation = "h", y = 1.12)) |> config(displayModeBar = FALSE)
  })
  output$oz_scatter <- renderPlotly({
    d <- oz_scatter_data
    mx <- max(d$liu, d$wang)
    plot_ly(d, x = ~wang, y = ~liu, type = "scatter", mode = "markers", marker = list(size = 4, color = "#1f5f8b", opacity = 0.4),
            text = ~sprintf("%s, %s<br>Liu %.1f, Wang %.1f", district_name, state, liu, wang), hoverinfo = "text") |>
      add_lines(x = c(0, mx), y = c(0, mx), line = list(color = "#999999", dash = "dash"), inherit = FALSE, hoverinfo = "none") |>
      layout(showlegend = FALSE, xaxis = list(title = "Wang et al., ozone days a year"), yaxis = list(title = "Liu et al., ozone days a year")) |>
      config(displayModeBar = FALSE)
  })
  output$oz_trend <- renderPlotly({
    d <- copy(oz$yearly)[, name := oz_names[as.character(product)]]
    plot_ly(d, x = ~year, y = ~mean_days, color = ~name, colors = unname(oz_cols[c("liu", "liumax", "wang")][order(oz_names)]),
            type = "scatter", mode = "lines+markers") |>
      layout(yaxis = list(title = "Ozone days per district"), xaxis = list(title = ""), legend = list(orientation = "h", y = 1.15)) |>
      config(displayModeBar = FALSE)
  })
  output$oz_coefs <- renderPlot({
    d <- copy(oz$coefs)[, `:=`(lo = estimate - 1.96 * se, hi = estimate + 1.96 * se,
                              name = factor(oz_names[product], levels = rev(oz_names)))]
    d[, qlab := fifelse(q < 0.001, "q<0.001", sprintf("q=%.2g", q))]
    d[, label := factor(label, levels = unique(oz$coefs$label))]
    # Room to the right of each panel for the q labels
    pad <- d[, .(x = max(hi) + 0.45 * (max(hi) - min(lo, 0)), name = name[1]), by = label]
    ggplot(d, aes(x = estimate, y = name, colour = product)) +
      geom_vline(xintercept = 0, colour = "#bbbbbb") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y", colour = "#555555") +
      geom_point(size = 3) +
      geom_text(aes(x = hi, label = qlab), hjust = -0.15, size = 3.1, colour = "#555555") +
      geom_blank(data = pad, aes(x = x, y = name), inherit.aes = FALSE) +
      facet_wrap(~ label, ncol = 1, scales = "free_x") +
      scale_colour_manual(values = oz_cols, guide = "none") +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 13) + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.minor = element_blank(),
                                            panel.spacing.y = unit(1.2, "lines"), plot.margin = margin(5, 20, 5, 5))
  }, res = 96)
  output$dl_page_oz <- page_download(c("Ozone data: national averages under each measure", "Ozone data: agreement with EPA monitors", "Ozone data: key estimates under each measure"))

  # ---------------- Smoke data ----------------
  if (has_smoke) {
    sm_col <- function(product, metric) paste0(metric, "_", product)
    sm_fill <- function(product, yr_sel, metric, pal) {
      vals <- sm_vals[J(as.integer(yr_sel)), c("join_id", sm_col(product, metric)), with = FALSE]
      setnames(vals, 2, "v")
      cols <- pal(vals[match(districts$join_id, join_id)]$v); cols[is.na(cols)] <- "#eeeeee"
      cols
    }
    sm_legend <- function(product, metric) HTML(paste0(sm_names[[product]], "<br>", if (metric == "days_smoke_gt5") "days above 5 ug/m3" else "mean ug/m3"))
    sm_map_base <- function(id, input_id, default) renderLeaflet({
      p0 <- isolate(input[[input_id]]) %||% default
      y0 <- isolate(input$sm_year) %||% "0"
      m0 <- isolate(input$sm_metric) %||% "days_smoke_gt5"
      pal0 <- sm_pal_for(sm_col(c(isolate(input$sm_left) %||% "childs", isolate(input$sm_right) %||% "hu_gfed"), m0), y0, m0)
      leaflet(districts, options = leafletOptions(preferCanvas = TRUE)) |>
        addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-97, 38.5, 4) |>
        addLegend("bottomright", pal = pal0, values = c(0, 1), opacity = 0.9, title = sm_legend(p0, m0), labFormat = labelFormat(digits = 1)) |>
        addPolygons(layerId = ~join_id, weight = 0.1, color = "#888888", fillOpacity = 0.85, fillColor = sm_fill(p0, y0, m0, pal0),
                    label = ~paste0(district_name, ", ", state)) |>
        onRender(sprintf("function(el, x) { var map = this;
          Shiny.addCustomMessageHandler('restyle_%s', function(msg) {
            for (var i = 0; i < msg.ids.length; i++) { var l = map.layerManager.getLayer('shape', msg.ids[i]); if (l) l.setStyle({fillColor: msg.colors[i]}); } });
          Shiny.setInputValue('%s_ready', Date.now()); }", id, id))
    })
    output$sm_map_left  <- sm_map_base("sm_map_left", "sm_left", "childs")
    output$sm_map_right <- sm_map_base("sm_map_right", "sm_right", "hu_gfed")
    sm_restyle <- function(id, product) {
      pal <- sm_pal_for(sm_col(c(input$sm_left, input$sm_right), input$sm_metric), input$sm_year, input$sm_metric)
      session$sendCustomMessage(paste0("restyle_", id), list(ids = districts$join_id, colors = sm_fill(product, input$sm_year, input$sm_metric, pal)))
      leafletProxy(id) |> clearControls() |>
        addLegend("bottomright", pal = pal, values = c(0, 1), opacity = 0.9, title = sm_legend(product, input$sm_metric), labFormat = labelFormat(digits = 1))
    }
    observeEvent(list(input$sm_map_left_ready, input$sm_left, input$sm_right, input$sm_year, input$sm_metric),
                 { req(input$sm_map_left_ready, input$sm_left, input$sm_year, input$sm_metric); sm_restyle("sm_map_left", input$sm_left) }, ignoreInit = TRUE)
    observeEvent(list(input$sm_map_right_ready, input$sm_left, input$sm_right, input$sm_year, input$sm_metric),
                 { req(input$sm_map_right_ready, input$sm_right, input$sm_year, input$sm_metric); sm_restyle("sm_map_right", input$sm_right) }, ignoreInit = TRUE)

    output$sm_station <- renderPlotly({
      req(nrow(smk$station) > 0)
      d <- copy(smk$station)[, name := c(childs = "Childs et al.", hu_gfed = "Hu et al., GFED", hu_qfed = "Hu et al., QFED",
                                        qiu_gc = "Qiu et al., GEOS-Chem", qiu_cmaq = "Qiu et al., CMAQ")[product]]
      d[, scope := factor(scope, levels = c("All US", "West", "East"))]
      plot_ly(d, x = ~scope, y = ~100 * hit_rate_gt5, color = ~name,
              colors = c("#1f5f8b", "#d95f02", "#e6ab02", "#66a61e", "#a6761d"), type = "bar",
              text = ~sprintf("%s: %.0f%% caught, r = %.2f on smoke days", name, 100 * hit_rate_gt5, r_smoke_days), hoverinfo = "text") |>
        layout(barmode = "group", yaxis = list(title = "Station days above 5 ug/m3 caught (%)", range = c(0, 100)), xaxis = list(title = ""),
               legend = list(orientation = "h", y = 1.18)) |> config(displayModeBar = FALSE)
    })
    output$sm_scatter <- renderPlotly({
      d <- sm_scatter_data
      mx <- max(d$childs, d$hu)
      plot_ly(d, x = ~hu, y = ~childs, type = "scatter", mode = "markers", marker = list(size = 4, color = "#1f5f8b", opacity = 0.4),
              text = ~sprintf("%s, %s<br>Childs %.2f, Hu %.2f", district_name, state, childs, hu), hoverinfo = "text") |>
        add_lines(x = c(0, mx), y = c(0, mx), line = list(color = "#999999", dash = "dash"), inherit = FALSE, hoverinfo = "none") |>
        layout(showlegend = FALSE, xaxis = list(title = "Hu et al. (GFED), mean ug/m3"), yaxis = list(title = "Childs et al., mean ug/m3")) |>
        config(displayModeBar = FALSE)
    })
    output$sm_trend <- renderPlotly({
      v <- if (input$sm_metric == "days_smoke_gt5") "days_gt5" else "mean_pm"
      d <- copy(smk$yearly)[product %in% names(sm_names)][, `:=`(name = sm_names[product], y = get(v))]
      plot_ly(d, x = ~year, y = ~y, color = ~name, colors = unname(sm_cols[names(sm_names)][order(sm_names)]),
              type = "scatter", mode = "lines+markers") |>
        layout(yaxis = list(title = names(sm_metrics)[sm_metrics == input$sm_metric]), xaxis = list(title = ""), legend = list(orientation = "h", y = 1.15)) |>
        config(displayModeBar = FALSE)
    })
    output$sm_coefs <- renderPlot({
      lab <- c(sm_names, hms = "NOAA HMS plumes")
      d <- copy(smk$coefs)[, `:=`(lo = estimate - 1.96 * se, hi = estimate + 1.96 * se,
                                 name = factor(lab[product], levels = rev(lab)))]
      d[, qlab := fifelse(q < 0.001, "q<0.001", sprintf("q=%.2g", q))]
      d[, label := factor(label, levels = unique(smk$coefs$label))]
      pad <- d[, .(x = max(hi) + 0.45 * (max(hi) - min(lo, 0)), name = name[1]), by = label]
      ggplot(d, aes(x = estimate, y = name, colour = product)) +
        geom_vline(xintercept = 0, colour = "#bbbbbb") +
        geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y", colour = "#555555") +
        geom_point(size = 3) +
        geom_text(aes(x = hi, label = qlab), hjust = -0.15, size = 3.1, colour = "#555555") +
        geom_blank(data = pad, aes(x = x, y = name), inherit.aes = FALSE) +
        facet_wrap(~ label, ncol = 3, scales = "free", labeller = label_wrap_gen(34)) +
        scale_colour_manual(values = sm_cols, guide = "none") +
        labs(x = NULL, y = NULL) +
        theme_minimal(base_size = 13) + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.minor = element_blank(),
                                              panel.spacing.y = unit(1.6, "lines"), panel.spacing.x = unit(1.4, "lines"), plot.margin = margin(5, 20, 5, 5))
    }, res = 96)
    output$dl_page_sm <- page_download(c("Smoke data: national averages under each product", "Smoke data: agreement with station smoke estimates, 2020",
                                         "Smoke data: agreement with Childs et al.", "Smoke data: key estimates under each product",
                                         "Smoke data: Childs et al. by centroid cell, area-weighted mean and highest cell"))
  }

  # ---------------- PM2.5 data ----------------
  if (has_pm25) {
    pm_pal <- function(metric) {
      br <- if (metric == "days_pm25_gt35") c(0, 0.5, 1, 2, 4, 8, 16, 400) else c(0, 1, 5, 10, 20, 40, 80, 400)
      colorBin("YlOrRd", domain = c(0, 400), bins = br, na.color = "#eeeeee", right = FALSE)
    }
    pm_fill <- function(measure, yr_sel, metric) {
      vals <- pm_vals[J(as.integer(yr_sel)), c("join_id", pm_col(measure, metric)), with = FALSE]
      setnames(vals, 2, "v")
      cols <- pm_pal(metric)(vals[match(districts$join_id, join_id)]$v); cols[is.na(cols)] <- "#eeeeee"
      cols
    }
    pm_legend <- function(measure) HTML(paste0(pm_measures[[measure]], "<br>days per year"))
    pm_map_base <- function(id, input_id, default) renderLeaflet({
      p0 <- isolate(input[[input_id]]) %||% default
      y0 <- isolate(input$pm_year) %||% "0"
      m0 <- isolate(input$pm_metric) %||% "days_pm25_gt15"
      leaflet(districts, options = leafletOptions(preferCanvas = TRUE)) |>
        addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-97, 38.5, 4) |>
        addLegend("bottomright", pal = pm_pal(m0), values = c(0, 1), opacity = 0.9, title = pm_legend(p0)) |>
        addPolygons(layerId = ~join_id, weight = 0.1, color = "#888888", fillOpacity = 0.85, fillColor = pm_fill(p0, y0, m0),
                    label = ~paste0(district_name, ", ", state)) |>
        onRender(sprintf("function(el, x) { var map = this;
          Shiny.addCustomMessageHandler('restyle_%s', function(msg) {
            for (var i = 0; i < msg.ids.length; i++) { var l = map.layerManager.getLayer('shape', msg.ids[i]); if (l) l.setStyle({fillColor: msg.colors[i]}); } });
          Shiny.setInputValue('%s_ready', Date.now()); }", id, id))
    })
    output$pm_map_left  <- pm_map_base("pm_map_left", "pm_left", "ushighpm25")
    output$pm_map_right <- pm_map_base("pm_map_right", "pm_right", pm_right_default)
    pm_restyle <- function(id, measure) {
      session$sendCustomMessage(paste0("restyle_", id), list(ids = districts$join_id, colors = pm_fill(measure, input$pm_year, input$pm_metric)))
      leafletProxy(id) |> clearControls() |>
        addLegend("bottomright", pal = pm_pal(input$pm_metric), values = c(0, 1), opacity = 0.9, title = pm_legend(measure))
    }
    observeEvent(list(input$pm_map_left_ready, input$pm_left, input$pm_year, input$pm_metric),
                 { req(input$pm_map_left_ready, input$pm_left, input$pm_year, input$pm_metric); pm_restyle("pm_map_left", input$pm_left) }, ignoreInit = TRUE)
    observeEvent(list(input$pm_map_right_ready, input$pm_right, input$pm_year, input$pm_metric),
                 { req(input$pm_map_right_ready, input$pm_right, input$pm_year, input$pm_metric); pm_restyle("pm_map_right", input$pm_right) }, ignoreInit = TRUE)

    output$pm_monitor <- renderPlotly({
      m <- pm_mon[product %in% names(pm_names)]
      d <- rbind(m[, .(measure = product, threshold = "Days above 35 ug/m3", caught = share_monitor_gt35_flagged, confirmed = share_product_gt35_confirmed)],
                 m[, .(measure = paste0(product, "max"), threshold = "Days above 35 ug/m3", caught = share_monitor_gt35_flagged_max, confirmed = share_product_gt35_confirmed_max)],
                 m[, .(measure = product, threshold = "Days above 15 ug/m3", caught = share_monitor_gt15_flagged, confirmed = share_product_gt15_confirmed)],
                 m[, .(measure = paste0(product, "max"), threshold = "Days above 15 ug/m3", caught = share_monitor_gt15_flagged_max, confirmed = share_product_gt15_confirmed_max)])
      d <- d[measure %in% names(pm_measures)][, `:=`(name = factor(pm_measures[measure], levels = pm_measures),
                                                     threshold = factor(threshold, levels = c("Days above 35 ug/m3", "Days above 15 ug/m3")))]
      plot_ly(d, x = ~threshold, y = ~100 * caught, color = ~name, colors = unname(pm_cols[names(pm_measures)]), type = "bar",
              text = ~sprintf("%s: %.0f%% of monitor days caught, %.0f%% of its own days confirmed by the monitor", name, 100 * caught, 100 * confirmed), hoverinfo = "text") |>
        layout(barmode = "group", yaxis = list(title = "Monitor days caught (%)", range = c(0, 100)), xaxis = list(title = ""),
               legend = list(orientation = "h", y = -0.12)) |> config(displayModeBar = FALSE)
    })
    output$pm_scatter <- renderPlotly({
      req(input$pm_left, input$pm_right, input$pm_metric)
      cx <- pm_col(input$pm_left, input$pm_metric); cy <- pm_col(input$pm_right, input$pm_metric)
      d <- pm_vals[J(0L), c("join_id", cx, cy), with = FALSE]; setnames(d, c("join_id", "x", "y"))
      d <- d[!is.na(x) & !is.na(y)]
      d[, `:=`(district_name = districts$district_name[match(join_id, districts$join_id)], state = districts$state[match(join_id, districts$join_id)])]
      mx <- max(d$x, d$y)
      plot_ly(d, x = ~x, y = ~y, type = "scatter", mode = "markers", marker = list(size = 4, color = "#1f5f8b", opacity = 0.4),
              text = ~sprintf("%s, %s<br>%.1f and %.1f days", district_name, state, x, y), hoverinfo = "text") |>
        add_lines(x = c(0, mx), y = c(0, mx), line = list(color = "#999999", dash = "dash"), inherit = FALSE, hoverinfo = "none") |>
        layout(showlegend = FALSE, xaxis = list(title = paste0(pm_measures[[input$pm_left]], ", days per year")),
               yaxis = list(title = paste0(pm_measures[[input$pm_right]], ", days per year"))) |>
        config(displayModeBar = FALSE)
    })
    output$pm_trend <- renderPlotly({
      v <- if (input$pm_metric == "days_pm25_gt35") "days_gt35" else "days_gt15"
      y <- copy(pmk$yearly)[product %in% names(pm_names)]
      d <- rbind(y[, .(measure = product, year, y = get(v))], y[, .(measure = paste0(product, "max"), year, y = get(paste0(v, "_max")))])
      d <- d[measure %in% names(pm_measures)][, name := factor(pm_measures[measure], levels = pm_measures)]
      plot_ly(d, x = ~year, y = ~y, color = ~name, colors = unname(pm_cols[names(pm_measures)]),
              type = "scatter", mode = "lines+markers") |>
        layout(yaxis = list(title = names(pm_metrics)[pm_metrics == input$pm_metric]), xaxis = list(title = ""), legend = list(orientation = "h", y = -0.12)) |>
        config(displayModeBar = FALSE)
    })
    output$pm_coefs <- renderPlot({
      d <- copy(pmk$coefs)[measure %in% names(pm_measures)][, `:=`(lo = estimate - 1.96 * se, hi = estimate + 1.96 * se,
                                                                  name = factor(sub(" \\(main\\)", "", sub("district average", "average", pm_measures[measure])), levels = rev(sub(" \\(main\\)", "", sub("district average", "average", pm_measures)))))]
      d[, qlab := fifelse(q < 0.001, "q<0.001", sprintf("q=%.2g", q))]
      d[, label := factor(label, levels = unique(pmk$coefs$label))]
      pad <- d[, .(x = max(hi) + 0.45 * (max(hi) - min(lo, 0)), name = name[1]), by = label]
      ggplot(d, aes(x = estimate, y = name, colour = measure)) +
        geom_vline(xintercept = 0, colour = "#bbbbbb") +
        geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y", colour = "#555555") +
        geom_point(size = 3) +
        geom_text(aes(x = hi, label = qlab), hjust = -0.15, size = 3.1, colour = "#555555") +
        geom_blank(data = pad, aes(x = x, y = name), inherit.aes = FALSE) +
        facet_wrap(~ label, ncol = 2, scales = "free", labeller = label_wrap_gen(26)) +
        scale_colour_manual(values = pm_cols, guide = "none") +
        labs(x = NULL, y = NULL) +
        theme_minimal(base_size = 13) + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.minor = element_blank(),
                                              panel.spacing.y = unit(1.6, "lines"), panel.spacing.x = unit(1.4, "lines"), plot.margin = margin(5, 20, 5, 5))
    }, res = 96)
    output$dl_page_pm <- page_download(c("PM2.5 data: national averages under each product", "PM2.5 data: agreement with EPA monitors",
                                         "PM2.5 data: agreement between products", "PM2.5 data: district average against highest cell",
                                         "PM2.5 data: key estimates under each measure"))
  }

  # ---------------- Scores and absence ----------------
  oc_server(input, output, session, page_download)

  # ---------------- State case studies ----------------
  state_metrics <- list(
    CO = c("Mean facility condition index" = "fci_mean", "Poor-condition facilities (%)" = "poor_condition_pct",
           "Mean adequacy index" = "adequacy_mean", "Mean facility age" = "facility_age_mean",
           "HVAC system condition index" = "hvac_sci", "HVAC needs per pupil ($)" = "hvac_needs_per_pupil")
  )
  hazard_avg_cols <- c("Heat days (yearly average)" = "avg_Heat", "Smoke days" = "avg_Smoke..0.ug.m3",
                       "Ozone days" = "avg_Ozone...70.ppb", "Days with 2+ hazards" = "avg_At.least.2.hazards")

  state_ui <- function(s, intro) {
    layout_sidebar(
      sidebar = sidebar(
        if (has_state_maps) selectInput(paste0(s, "_metric"), "Map", c(state_metrics[[s]], hazard_avg_cols)),
        note(intro)
      ),
      layout_columns(
        col_widths = c(5, 7),
        if (has_state_maps) card(full_screen = TRUE, leafletOutput(paste0(s, "_map"), height = "420px"))
        else card(card_header("District map"), p("The district map for this state will appear once we confirm the terms for sharing the state's facility records. The model results on the right use the full data.")),
        card(card_header(paste0("How facility measures relate to average hazard days, ", MAIN_TEXT)), DTOutput(paste0(s, "_models")),
             note("Each row compares districts with more and fewer hazard days, accounting for population density and type of place."), bh_note)
      ),
      if (s == "CO") layout_columns(
        col_widths = c(6, 6),
        card(card_header("How HVAC condition relates to hazard days"), DTOutput("CO_hvac_models")),
        card(card_header("HVAC condition by heat and smoke exposure group"), DTOutput("CO_hvac_q"))
      ),
      if (s == "CO" && !is.null(states$CO$hvac_systems) && nrow(states$CO$hvac_systems)) card(
        card_header("Campuses without central cooling, from Colorado's statewide HVAC inventory"),
        DTOutput("CO_hvac_sys"),
        note(paste0("Colorado's statewide inventory lists every HVAC system on each campus. We count a campus as having central cooling when it has a chiller, cooling tower, chilled water, a rooftop or packaged unit over 5 tons, a furnace with air conditioning or a similar system. Small split units, window units and kitchen refrigeration do not count. The refrigerated cooling column uses the looser test of any refrigerated system. We group campuses by their district's average hazard days from ", MAIN_TEXT, " or by district demographics. The table shows group shares only."))
      )
    )
  }
  output$co_ui <- renderUI(state_ui("CO", "Colorado's statewide assessment rates every public school campus. The state estimates about a third of campuses from models rather than inspecting them, and leaving those campuses out does not change the conclusions. The HVAC measures come from the Colorado Department of Education's district summary, where the condition index divides HVAC repair needs by replacement cost, so higher values mean worse systems."))

  make_state_map <- function(s) {
    renderLeaflet({
      met <- input[[paste0(s, "_metric")]]
      req(met, has_state_maps)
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

  model_table <- function(d) {
    if ("spec" %in% names(d)) d <- d[spec == "main"]
    d <- d[status == "ok"]
    q <- if ("q_bh" %in% names(d)) d$q_bh else p.adjust(d$p, "BH")
    datatable(d[, .(Outcome = outcome_label, Hazard = hazard, Estimate = signif(estimate, 3), SE = signif(se, 2),
                    `p-value` = signif(p, 2), `Adjusted p (BH)` = signif(q, 2), Districts = n)],
              rownames = FALSE, class = "compact stripe nowrap", options = list(pageLength = 8, dom = "ftp", scrollX = TRUE, autoWidth = TRUE))
  }
  output$CO_models <- renderDT(model_table(states$CO$models))
  output$CO_hvac_models <- renderDT(model_table(states$CO$hvac_models))
  output$CO_hvac_q <- renderDT({
    d <- states$CO$hvac_quartiles[, .(Hazard = hazard, Group = quartile, Districts = districts,
                                       `Mean days` = round(mean_hazard_days, 1), `Mean HVAC SCI` = round(mean_hvac_sci, 2),
                                       `Mean needs per pupil ($)` = round(mean_needs_per_pupil))]
    datatable(d, rownames = FALSE, class = "compact stripe", options = list(dom = "t", scrollX = TRUE))
  })
  output$CO_hvac_sys <- renderDT({
    d <- states$CO$hvac_systems[, .(Grouping = grouping, Group = group, Campuses = campuses, Districts = districts,
                                    `No central cooling (%)` = round(pct_no_cooling, 1),
                                    `No refrigerated cooling (%)` = round(pct_no_cooling_sens, 1),
                                    `Evaporative cooling (%)` = round(pct_evaporative, 1),
                                    `Systems past expected life (%)` = round(pct_past_age_life, 1),
                                    `Median renewal cost per sq ft ($)` = round(median_renewal_cost_per_sqft))]
    datatable(d, rownames = FALSE, class = "compact stripe", options = list(dom = "t", pageLength = 30, scrollX = TRUE))
  })
}

shinyApp(ui, server)
