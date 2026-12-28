# ============================================================
# 13d_colorado_hvac_systems.R
#
# Colorado HVAC systems: the core of the Colorado facility case study.
#
# The Colorado Department of Education (Statewide Facility Assessment) sent a statewide
# export of every HVAC system it has assessed: 261211-State_HVAC_Systems.xlsx, sheet
# "result", one row per system (23,497 systems on 1,733 campuses in 184 districts and
# BOCES). The file came by email, so it stays in data/raw and out of the repository, and
# only district-level aggregates and model results leave this machine.
#
# The script builds campus indicators, links each campus to its district's average hazard
# days and demographics over the analysis window (2010-2023 by default), and fits campus
# and district models.
#
# Outcomes, in order of priority:
#   1. The campus lacks cooling (0/100). COOLING_MAIN in R/00_config.R picks the measure:
#      no central cooling (default) or no refrigerated system at all. The other is a sensitivity.
#   2. Share of HVAC systems past their age-based life (years remaining, age-based = 0) and
#      past their observed life (years remaining, observed = 0). Inspectors rarely record
#      zero observed years (13 of 21,369 systems), so the share within five years of the
#      end of its observed life is reported as well.
#   3. Replacement-cost-weighted HVAC system condition index (SCI, renewal need divided by
#      replacement cost, higher is worse)
#   4. HVAC renewal cost per square foot of campus area
#
# Exposures (one per model): district average heat, smoke and 2+ hazard days, and district
# Hispanic, Black and American Indian or Alaska Native student shares and child poverty.
# Models control for log population density and NCES urbanicity. Campus models cluster
# standard errors by district. District models use campus-weighted district means and
# heteroskedasticity-robust errors. Benjamini-Hochberg q-values are computed within each
# family (level x specification). The sensitivity analysis drops modeled assets, whose
# systems CDE estimated rather than inspected.
#
# Uniformat codes in the file and how they are classified for cooling:
#   D30    HVAC (one unclassified row)           not cooling
#   D3010  Energy Supply                          not cooling
#   D3012  Gas Supply System                      not cooling
#   D3020  Heat Generating Systems                not cooling (boilers, fireplaces)
#   D3021  Boilers                                not cooling
#   D3022  Boiler Room Piping and Specialties     not cooling
#   D3030  Cooling Generating Systems             cooling (chillers, cooling towers, DX
#                                                 condensing units, ice storage), except
#                                                 evaporative units and computer-room units
#   D3040  Distribution Systems                   cooling only when the name shows it (for
#                                                 example 4-pipe heating/cooling fan coils)
#   D3041  Air Distribution Systems               as D3040
#   D3042  Exhaust Ventilation Systems            not cooling
#   D3043  Steam Distribution Systems             not cooling
#   D3044  Hot Water Distribution                 not cooling
#   D3045  Chilled Water Distribution             cooling
#   D3050  Terminal and Package Units             cooling when the name shows refrigerated
#                                                 cooling (rooftop AC, split systems, heat
#                                                 pumps, VRF, window or through-wall AC,
#                                                 furnaces with AC), otherwise not cooling
#   D3060  Controls and Instrumentation           not cooling
#   D3090  Other HVAC Systems and Equipment       as D3050
#   D3093  Dust and Fume Collectors               not cooling
# Computer-room cooling units do not count, because they cool a server room rather than
# classrooms. Evaporative ("swamp") coolers are tracked separately. They work in dry heat but
# cool little on humid days and cannot dehumidify.
#
# Outputs: <results>/final_analytic_panel/colorado_infrastructure_case_study_FINAL/hvac_systems/
#   tables/  classification, campus-group summaries, model results, main and SI tables
#   figures/ share of campuses without cooling by heat group and Hispanic share
#   campus_hvac_indicators.csv (campus level, local only)
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(readxl)
  library(fst)
  library(fixest)
  library(ggplot2)
})
source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))

co_raw_dir <- dirname(CO_FACILITIES_XLSX)
systems_file <- file.path(co_raw_dir, "261211-State_HVAC_Systems.xlsx")
if (!file.exists(systems_file)) {
  message("13d: skipping. Missing ", systems_file, ". Request the statewide HVAC systems export from CDE.")
  quit(save = "no", status = 0)
}
co_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL")
out_dir <- file.path(co_dir, "hvac_systems")
tab_dir <- file.path(out_dir, "tables"); fig_dir <- file.path(out_dir, "figures")
dir.create(tab_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# 1) Systems and their cooling classification
# ------------------------------------------------------------
sys <- as.data.table(read_excel(systems_file, sheet = "result"))
setnames(sys, c("district_name", "campus_name", "asset_name", "asset_year_built", "uniformat_code",
                "uniformat", "system_name", "description", "year_installed", "lifetime",
                "date_inspected", "years_remaining_age", "years_remaining_observed",
                "replacement_cost", "renewal_cost", "system_group", "sci", "asset_modeled",
                "date_assessed"))
sys[, `:=`(district_name = trimws(district_name), campus_name = trimws(campus_name),
           code = sub(" .*", "", uniformat), nm = tolower(system_name),
           modeled = tolower(trimws(asset_modeled)) == "yes")]

refrig_pattern <- paste(c("chiller", "\\bdx\\b", "condensing unit", "compressor and condenser", "cooling tower",
                          "ice storage", "chilled water", "condenser water", "rooftop unitary ac", "\\bac\\b",
                          "a/c", "air condition", "split", "heat pump", "vrf", "vrv", "cooling only",
                          "cooling w/", "heating/cooling", "heating and or cooling", "cooling coil",
                          "cooling system"), collapse = "|")
sys[, cooling_kind := fcase(
  grepl("computer room", nm), "computer room only",
  grepl("evaporative", nm), "evaporative",
  code %in% c("D3030", "D3045"), "refrigerated",
  code %in% c("D3040", "D3041", "D3050", "D3090") & grepl(refrig_pattern, nm), "refrigerated",
  default = "none"
)]
sys[, room_unit := cooling_kind == "refrigerated" & grepl("window ac|thru-wall|through-wall|mini split", nm)]

# Sensitivity: how much of the campus the cooling likely serves. The main flag counts a campus
# as cooled when any refrigerated system exists. Many campuses (much of Denver Public Schools,
# for example) have only a few small split systems or packaged units, which usually serve
# offices, server rooms or kitchens, or only the generic "heating and or cooling" ventilation
# and terminal-unit records, which do not show that cooling exists. This tiering sorts each
# refrigerated system:
#   central    chillers, cooling towers, chilled water, rooftop and packaged units over 5 tons,
#              furnaces with AC, VRF and water-source heat pumps, four-pipe fan coils
#   spot       split systems, small packaged and DX units, window and through-wall units,
#              residential condensing units and air-source heat pumps
#   generic    ventilation or terminal units described as "heating and or cooling"
# Food-service refrigeration (kitchen coolers, freezers, walk-ins) is never space cooling.
central_pat <- paste(c("chiller", "cooling tower", "chilled water", "chilled-water", "ice storage", "condenser water",
                       "rooftop unitary ac", "rooftop ac", "unitary ac", "furnace with ac", "vrf", "vrv",
                       "water source heat pump", "heat pump - water source", "geotherm", "rooftop unit - cooling",
                       "rooftop unitary - cooling", "4 pipe", "6 to 50 ton", "11 to 50 tons", "packaged cooling",
                       "cooling systems - "), collapse = "|")
# Ground-source (geothermal) heat pumps condition whole buildings, so they count as central.
# A sensitivity table below counts them as spot instead.
ground_source_pat <- "heat pump - ground source|ground source heat pump"
spot_pat <- paste(c("split", "0 to 5 ton", "0 to 10 tons", "window", "thru-wall", "through-wall", "residential",
                    "\\bdx\\b", "heat pump", "air condition", "condensing unit", "compressor and condenser"), collapse = "|")
food_pat <- "kitchen|cooler & freezer|cooler and freezer|walk-in|freezer|refrigeration system"
sys[, cooling_tier := fcase(
  cooling_kind != "refrigerated", "none",
  grepl(food_pat, nm), "food refrigeration",
  grepl(central_pat, nm), "central",
  grepl(ground_source_pat, nm), "central",
  grepl(spot_pat, nm), "spot",
  default = "generic")]

classification <- sys[, .(systems = .N,
                          classified_refrigerated_cooling = sum(cooling_kind == "refrigerated"),
                          evaporative = sum(cooling_kind == "evaporative"),
                          computer_room_only = sum(cooling_kind == "computer room only"),
                          not_cooling = sum(cooling_kind == "none")), by = .(uniformat)][order(uniformat)]
fwrite(classification, file.path(tab_dir, "Table_SI_CO_uniformat_cooling_classification.csv"))
fwrite(sys[cooling_kind != "none", .N, by = .(code, system_name, cooling_kind)][order(code, -N)],
       file.path(tab_dir, "CHECK_CO_cooling_system_names.csv"))

# ------------------------------------------------------------
# 2) Campus indicators (all assets, and inspected assets only)
# ------------------------------------------------------------
wmean <- function(x, w) { ok <- is.finite(x) & is.finite(w) & w > 0; if (!any(ok)) NA_real_ else sum(x[ok] * w[ok]) / sum(w[ok]) }
campus_indicators <- function(s) s[, .(
  n_systems = .N,
  no_refrigerated_cooling = 100 * as.numeric(!any(cooling_kind == "refrigerated")),
  no_central_cooling = 100 * as.numeric(!any(cooling_tier == "central")),
  cooling_tier = fifelse(any(cooling_tier == "central"), "Central cooling", fifelse(any(cooling_tier == "spot"), "Spot cooling only",
                   fifelse(any(cooling_tier == "generic"), "Generic heating-or-cooling records only", "No refrigerated cooling"))),
  cooling_cost_share = sum(replacement_cost[cooling_tier %in% c("central", "spot")], na.rm = TRUE) / sum(replacement_cost, na.rm = TRUE),
  room_units_only = 100 * as.numeric(any(cooling_kind == "refrigerated") & all(room_unit[cooling_kind == "refrigerated"])),
  evaporative = 100 * as.numeric(any(cooling_kind == "evaporative")),
  median_install_year = as.numeric(median(year_installed, na.rm = TRUE)),
  oldest_install_year = suppressWarnings(as.numeric(min(year_installed, na.rm = TRUE))),
  pct_past_age_life = 100 * mean(years_remaining_age == 0, na.rm = TRUE),
  pct_past_observed_life = 100 * mean(years_remaining_observed == 0, na.rm = TRUE),
  pct_within5_observed_life = 100 * mean(years_remaining_observed <= 5, na.rm = TRUE),
  sci = wmean(sci, replacement_cost),
  replacement_cost = sum(replacement_cost, na.rm = TRUE),
  renewal_cost = sum(renewal_cost, na.rm = TRUE),
  share_modeled = mean(modeled)
), by = .(district_name, campus_name)][!is.finite(oldest_install_year), oldest_install_year := NA_real_][
  , `:=`(no_cooling = if (COOLING_MAIN == "central") no_central_cooling else no_refrigerated_cooling,
         no_cooling_sens = if (COOLING_MAIN == "central") no_refrigerated_cooling else no_central_cooling)][]

# Campus area and district IDs come from the statewide school results file as R/13a matched
# it to the panel (this window's results first, then the 2013-2022 copy).
obj_candidates <- file.path(c(co_dir, file.path(SENS_RESULTS_DIR, "final_analytic_panel", "colorado_infrastructure_case_study_FINAL")),
                            "objects", "CO_state_case_study_objects_FINAL.RData")
obj_file <- obj_candidates[file.exists(obj_candidates)][1]
if (is.na(obj_file)) stop("Run R/13a_colorado.R first. It matches Colorado campuses to panel districts.")
env <- new.env(); load(obj_file, envir = env)
co_campus <- as.data.table(env$co_raw_joined)[, .(
  district_name = trimws(as.character(district.boces.name)), campus_name = trimws(as.character(campus.name)),
  campus_sqft = as.numeric(facility_sqft), year_built = suppressWarnings(as.numeric(year.constructed)), join_id)]
co_campus <- co_campus[, .(campus_sqft = sum(campus_sqft, na.rm = TRUE), year_built = suppressWarnings(min(year_built, na.rm = TRUE)),
                           join_id = join_id[1]), by = .(district_name, campus_name)]
co_campus[!is.finite(year_built), year_built := NA_real_]
dist_map <- unique(co_campus[!is.na(join_id), .(district_name, join_id_d = join_id)])[, .SD[1], by = district_name]

attach_ids <- function(cp) {
  cp <- merge(cp, co_campus, by = c("district_name", "campus_name"), all.x = TRUE)
  cp <- merge(cp, dist_map, by = "district_name", all.x = TRUE)   # campus name mismatches keep their district
  cp[is.na(join_id), join_id := join_id_d][, join_id_d := NULL]
  # A few campuses carry a placeholder area of 1 sq ft, so areas under 1,000 sq ft count as missing.
  cp[, renewal_cost_per_sqft := fifelse(campus_sqft >= 1000, renewal_cost / campus_sqft, NA_real_)]
  cp[]
}
campus_all <- attach_ids(campus_indicators(sys))
campus_insp <- attach_ids(campus_indicators(sys[modeled == FALSE]))
fwrite(campus_all[is.na(join_id), .(campuses = .N), by = district_name], file.path(tab_dir, "CHECK_CO_hvac_unmatched_districts.csv"))

# ------------------------------------------------------------
# 3) District exposure and demographics over the analysis window
# ------------------------------------------------------------
panel <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
  columns = c("join_id", "year", "days_heat_eh_paper", "days_smoke_gt0", "primary_days_atleast_2_hazards",
              "log_pop_density", "nces_locale_group4", "pct_hispanic", "pct_black", "pct_aian",
              "est_population_5_17_poverty_pct", "enrollment")))
panel[, join_id := formatC(as.integer(gsub("[^0-9]", "", join_id)), width = 7, flag = "0")]
panel <- panel[substr(join_id, 1, 2) == "08" & year %in% ANALYSIS_YEARS]
num <- function(x) suppressWarnings(as.numeric(x))
dist <- panel[, .(
  heat_days = mean(num(days_heat_eh_paper), na.rm = TRUE),
  smoke_days = mean(num(days_smoke_gt0), na.rm = TRUE),
  multi_days = mean(num(primary_days_atleast_2_hazards), na.rm = TRUE),
  pct_hispanic = mean(num(pct_hispanic), na.rm = TRUE),
  pct_black = mean(num(pct_black), na.rm = TRUE),
  pct_aian = mean(num(pct_aian), na.rm = TRUE),
  child_poverty = mean(num(est_population_5_17_poverty_pct), na.rm = TRUE),
  log_pop_density = mean(num(log_pop_density), na.rm = TRUE),
  urbanicity = names(which.max(table(nces_locale_group4)))
), by = join_id]
for (v in c("pct_hispanic", "pct_black", "pct_aian", "child_poverty")) dist[get(v) > 1.5, (v) := get(v) / 100]
dist[, urbanicity := fcase(grepl("city", tolower(urbanicity)), "City", grepl("suburb", tolower(urbanicity)), "Suburb",
                           grepl("town", tolower(urbanicity)), "Town", grepl("rural", tolower(urbanicity)), "Rural")]
# Shares enter the models per 10 percentage points, so estimates read as the change for a
# district whose student body is 10 points more Hispanic (or Black, AIAN, poor).
for (v in c("pct_hispanic", "pct_black", "pct_aian", "child_poverty")) dist[, (paste0(v, "_10pt")) := 10 * get(v)]

# Heat exposure groups: about a quarter of Colorado districts average no heat days, so the
# groups are "no heat days" and thirds of the districts with any. Other exposures use quartiles.
heat_groups <- function(x) {
  pos <- is.finite(x) & x > 0
  br <- unique(quantile(x[pos], c(0, 1/3, 2/3, 1), na.rm = TRUE))
  g <- rep(NA_character_, length(x))
  g[is.finite(x) & x == 0] <- "No heat days"
  g[pos] <- c("Low heat", "Middle heat", "High heat")[cut(x[pos], br, include.lowest = TRUE, labels = FALSE)]
  factor(g, levels = c("No heat days", "Low heat", "Middle heat", "High heat"))
}
quartile <- function(x) factor(paste0("Q", cut(x, unique(quantile(x, 0:4 / 4, na.rm = TRUE)), include.lowest = TRUE, labels = FALSE)),
                               levels = paste0("Q", 1:4))
dist[, `:=`(heat_group = heat_groups(heat_days), smoke_q = quartile(smoke_days), multi_q = quartile(multi_days),
            hispanic_q = quartile(pct_hispanic), poverty_q = quartile(child_poverty))]
fwrite(dist[, .(heat_group = heat_group[1], min_days = min(heat_days), max_days = max(heat_days), districts = .N), by = heat_group],
       file.path(tab_dir, "CHECK_CO_heat_group_cutpoints.csv"))

campus_all <- merge(campus_all, dist, by = "join_id")
campus_insp <- merge(campus_insp, dist, by = "join_id")
fwrite(campus_all, file.path(out_dir, "campus_hvac_indicators.csv"))   # campus level: local only

# ------------------------------------------------------------
# 4) Campus summaries by group (aggregates)
# ------------------------------------------------------------
summ <- function(d) d[, .(
  campuses = .N, districts = uniqueN(join_id),
  pct_no_cooling = mean(no_cooling), pct_no_cooling_sens = mean(no_cooling_sens),
  pct_no_central_cooling = mean(no_central_cooling), pct_no_refrigerated_cooling = mean(no_refrigerated_cooling), pct_room_units_only = mean(room_units_only), pct_evaporative = mean(evaporative),
  median_install_year = median(median_install_year, na.rm = TRUE),
  pct_past_age_life = mean(pct_past_age_life, na.rm = TRUE),
  pct_past_observed_life = mean(pct_past_observed_life, na.rm = TRUE),
  pct_within5_observed_life = mean(pct_within5_observed_life, na.rm = TRUE),
  mean_sci = mean(sci, na.rm = TRUE),
  median_renewal_cost_per_sqft = median(renewal_cost_per_sqft, na.rm = TRUE))]
group_vars <- c("All campuses" = NA, "Heat exposure" = "heat_group", "Smoke days quartile" = "smoke_q",
                "2+ hazard days quartile" = "multi_q", "Urbanicity" = "urbanicity",
                "Hispanic share quartile" = "hispanic_q", "Child poverty quartile" = "poverty_q")
by_group <- rbindlist(lapply(names(group_vars), function(g) {
  v <- group_vars[[g]]
  if (is.na(v)) return(cbind(grouping = g, group = "All", summ(campus_all)))
  campus_all[!is.na(get(v)), cbind(grouping = g, group = as.character(.BY[[1]]), summ(.SD)), by = v][, (v) := NULL][order(group)]
}), fill = TRUE)
fwrite(by_group, file.path(tab_dir, "Table_CO_hvac_campus_summary_by_group.csv"))

# ------------------------------------------------------------
# 5) Models
# ------------------------------------------------------------
outcomes <- c(no_cooling = COOLING_LABELS[[COOLING_MAIN]],
              pct_past_age_life = "HVAC systems past age-based life (%)",
              pct_past_observed_life = "HVAC systems past observed life (%)",
              pct_within5_observed_life = "HVAC systems within 5 years of observed life (%)",
              sci = "HVAC system condition index (cost-weighted)",
              renewal_cost_per_sqft = "HVAC renewal cost per sq ft ($)")
exposures <- c("Heat days" = "heat_days", "Smoke days" = "smoke_days", "2+ hazard days" = "multi_days",
               "Hispanic share (per 10 pts)" = "pct_hispanic_10pt", "Black share (per 10 pts)" = "pct_black_10pt",
               "AIAN share (per 10 pts)" = "pct_aian_10pt", "Child poverty (per 10 pts)" = "child_poverty_10pt")

fit_family <- function(d, level, spec) {
  res <- rbindlist(lapply(names(outcomes), function(y) rbindlist(lapply(names(exposures), function(xl) {
    x <- exposures[[xl]]
    z <- d[is.finite(get(y)) & is.finite(get(x)) & is.finite(log_pop_density) & !is.na(urbanicity)]
    if (nrow(z) < 30 || uniqueN(z[[y]]) < 2) return(NULL)
    f <- as.formula(paste0(y, " ~ ", x, " + log_pop_density + i(urbanicity)"))
    m <- tryCatch(if (level == "campus") feols(f, data = z, cluster = ~join_id) else feols(f, data = z, vcov = "hetero"),
                  error = model_failed)
    if (is.null(m) || !x %in% names(coef(m))) return(NULL)
    ct <- coeftable(m)[x, ]
    data.table(level = level, spec = spec, outcome = outcomes[[y]], exposure = xl, estimate = ct[[1]], se = ct[[2]],
               p = ct[[4]], n = nobs(m), outcome_mean = mean(z[[y]]))
  }))))
  res[, q_bh := p.adjust(p, "BH")][]
}
district_level <- function(cp) {
  a <- cp[, c(lapply(.SD, mean, na.rm = TRUE), list(campuses = .N)), by = join_id, .SDcols = names(outcomes)]
  for (v in names(outcomes)) set(a, which(!is.finite(a[[v]])), v, NA_real_)
  merge(a, dist, by = "join_id")
}
models <- rbindlist(list(
  fit_family(campus_all, "campus", "all assets"),
  fit_family(campus_insp, "campus", "inspected assets only"),
  fit_family(district_level(campus_all), "district", "all assets"),
  fit_family(district_level(campus_insp), "district", "inspected assets only")
))
models[, cell := sprintf("%.3f (%.3f)%s", estimate, se, fcase(q_bh < 0.001, "***", q_bh < 0.01, "**", q_bh < 0.05, "*", default = ""))]
fwrite(models, file.path(tab_dir, "Table_SI_CO_hvac_models_all.csv"))

main_tab <- dcast(models[level == "campus" & spec == "all assets" & !grepl("observed life", outcome)],
                  exposure ~ outcome, value.var = "cell")
main_tab <- main_tab[match(names(exposures), exposure)]
setcolorder(main_tab, c("exposure", unname(outcomes[!grepl("observed life", outcomes)])))
fwrite(main_tab, file.path(tab_dir, "Table_main_CO_hvac_campus_models.csv"))
for (lv in c("campus", "district")) for (sp in c("all assets", "inspected assets only")) {
  w <- dcast(models[level == lv & spec == sp], exposure ~ outcome, value.var = "cell")[match(names(exposures), exposure)]
  fwrite(w, file.path(tab_dir, sprintf("Table_SI_CO_hvac_models_%s_%s.csv", lv, gsub(" ", "_", sp))))
}

# Sensitivity: the other cooling measure (see the tiering in section 1 and COOLING_MAIN in
# R/00_config.R). Fitted as its own family so the main q-values do not change.
outcomes_main <- outcomes
outcomes <- c(no_cooling_sens = COOLING_LABELS[[COOLING_SENS]])
strict <- rbindlist(list(
  fit_family(campus_all, "campus", "all assets"),
  fit_family(campus_insp, "campus", "inspected assets only"),
  fit_family(district_level(campus_all), "district", "all assets")
))
outcomes <- outcomes_main
strict[, cell := sprintf("%.3f (%.3f)%s", estimate, se, fcase(q_bh < 0.001, "***", q_bh < 0.01, "**", q_bh < 0.05, "*", default = ""))]
fwrite(strict, file.path(tab_dir, "Table_SI_CO_hvac_models_cooling_sensitivity.csv"))
tiers <- rbind(
  campus_all[, .(scope = "All matched campuses", campuses = .N), by = cooling_tier],
  campus_all[urbanicity %in% c("City", "Suburb", "Town", "Rural"), .(campuses = .N), by = .(scope = urbanicity, cooling_tier)],
  campus_all[grepl("^Denver County", district_name), .(scope = "Denver Public Schools", campuses = .N), by = cooling_tier], use.names = TRUE)
tiers[, pct := 100 * campuses / sum(campuses), by = scope]
fwrite(dcast(tiers, scope ~ cooling_tier, value.var = "campuses", fill = 0), file.path(tab_dir, "Table_SI_CO_cooling_tiers.csv"))
fwrite(sys[cooling_tier != "none", .N, by = .(cooling_tier, system_name)][order(cooling_tier, -N)],
       file.path(tab_dir, "CHECK_CO_cooling_tier_system_names.csv"))
# Sensitivity: ground-source heat pumps counted as spot cooling instead of central.
gs_campus <- sys[, .(central_wo_gs = any(cooling_tier == "central" & !(grepl(ground_source_pat, nm) & !grepl(central_pat, nm)))),
                 by = .(district_name, campus_name)]
gs_campus <- merge(campus_all[, .(district_name, campus_name, urbanicity, no_central_cooling)], gs_campus,
                   by = c("district_name", "campus_name"), all.x = TRUE)
gs_tab <- rbind(
  gs_campus[, .(scope = "All matched campuses", campuses = .N, pct_no_central_main = mean(no_central_cooling),
                pct_no_central_ground_source_as_spot = 100 * mean(!central_wo_gs, na.rm = TRUE))],
  gs_campus[urbanicity %in% c("City", "Suburb", "Town", "Rural"), .(campuses = .N, pct_no_central_main = mean(no_central_cooling),
                pct_no_central_ground_source_as_spot = 100 * mean(!central_wo_gs, na.rm = TRUE)), by = .(scope = urbanicity)],
  gs_campus[grepl("^Denver County", district_name), .(scope = "Denver Public Schools", campuses = .N, pct_no_central_main = mean(no_central_cooling),
                pct_no_central_ground_source_as_spot = 100 * mean(!central_wo_gs, na.rm = TRUE))], use.names = TRUE)
fwrite(gs_tab, file.path(tab_dir, "Table_SI_CO_cooling_ground_source_sensitivity.csv"))

# ------------------------------------------------------------
# 5b) Checks on the child poverty and renewal cost association
# ------------------------------------------------------------
# The campus model of renewal cost per sq ft on child poverty, (a) as in the main table,
# (b) on the campuses with building data, (c) adding the earliest building year, log campus
# area and the median system install year, and (d) without Denver Public Schools.
rc_fit <- function(d, extra = character(), label) {
  z <- d[is.finite(renewal_cost_per_sqft) & is.finite(child_poverty_10pt) & is.finite(log_pop_density) & !is.na(urbanicity)]
  f <- as.formula(paste0("renewal_cost_per_sqft ~ child_poverty_10pt + ", paste(c(extra, "log_pop_density", "i(urbanicity)"), collapse = " + ")))
  m <- feols(f, data = z, cluster = ~join_id)
  ct <- coeftable(m)["child_poverty_10pt", ]
  data.table(model = label, estimate = ct[[1]], se = ct[[2]], p = ct[[4]], n_campuses = nobs(m), n_districts = uniqueN(z[obs(m), join_id]))
}
rc_d <- copy(campus_all)[, log_campus_sqft := fifelse(campus_sqft >= 1000, log(campus_sqft), NA_real_)]
rc_ctrl <- c("year_built", "log_campus_sqft", "median_install_year")
rc_d_ctrl <- rc_d[is.finite(year_built) & is.finite(log_campus_sqft) & is.finite(median_install_year)]
rc_checks <- rbind(
  rc_fit(rc_d, label = "Main model, all campuses"),
  rc_fit(rc_d_ctrl, label = "Main model, campuses with building data"),
  rc_fit(rc_d_ctrl, rc_ctrl, label = "Adding building year, log campus area and system install year"),
  rc_fit(rc_d[!grepl("^Denver County", district_name)], label = "Main model without Denver Public Schools"))
rc_checks[, change_vs_main_pct := 100 * (estimate / estimate[1] - 1)]
fwrite(rc_checks, file.path(tab_dir, "Table_SI_CO_renewal_cost_poverty_checks.csv"))
print(rc_checks)

# ------------------------------------------------------------
# 6) Figure: share of campuses without cooling (main measure)
# ------------------------------------------------------------
fig_d <- by_group[grouping %in% c("Heat exposure", "Hispanic share quartile")]
fig_d[, group := fcase(group == "Q1", "Q1 (lowest)", group == "Q4", "Q4 (highest)", default = group)]
fig_d[, group := factor(group, levels = c("No heat days", "Low heat", "Middle heat", "High heat", "Q1 (lowest)", "Q2", "Q3", "Q4 (highest)"))]
p <- ggplot(fig_d, aes(x = group, y = pct_no_cooling)) +
  geom_col(fill = "#1f5f8b", width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%\n(n=%d)", pct_no_cooling, campuses)), vjust = -0.3, size = 3.2, lineheight = 0.9) +
  facet_wrap(~ grouping, scales = "free_x") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = paste("Colorado school campuses", COOLING_SHORT[[COOLING_MAIN]]),
       subtitle = sprintf("District exposure and demographics averaged over %s. Heat groups split districts with any heat days into thirds.", WINDOW_LABEL),
       x = NULL, y = paste0("Campuses ", COOLING_SHORT[[COOLING_MAIN]], " (%)")) +
  theme_minimal(base_size = 11) + theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))
ggsave(file.path(fig_dir, "Figure_CO_campuses_without_cooling.png"), p, width = 10, height = 5, dpi = 300, bg = "white")
ggsave(file.path(fig_dir, "Figure_CO_campuses_without_cooling.pdf"), p, width = 10, height = 5, bg = "white")

print(classification)
print(by_group[, .(grouping, group, campuses, no_cool = round(pct_no_cooling, 1), evap = round(pct_evaporative, 1),
                   past_age = round(pct_past_age_life, 1), within5 = round(pct_within5_observed_life, 1),
                   sci = round(mean_sci, 2), rc_sqft = round(median_renewal_cost_per_sqft, 2))])
print(models[level == "campus" & spec == "all assets", .(outcome, exposure, est = signif(estimate, 3), se = signif(se, 2), q = signif(q_bh, 2))])
message("13d done. Outputs in ", out_dir)
