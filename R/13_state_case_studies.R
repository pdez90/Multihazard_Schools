# ============================================================
# 13_state_case_studies.R
# Runs the state facility case studies, each in its own R process.
# The paper's case study is Colorado: 13a, the HVAC systems inventory in 13d, and the
# campus-level SI in 13e to 13i (locations, campus heat, smoke/ozone/burn, models, and
# heat trends by elevation). Campus-level inputs and outputs stay local.
# The Maryland (13b) and Florida (13c) case studies were dropped from the paper. Their
# scripts stay in the repository and run only when INCLUDE_MD_FL=1, for example
#   INCLUDE_MD_FL=1 ONLY_STEPS=13 Rscript run_all.R
# ============================================================

source(here::here("R", "00_config.R"))

states <- list(
  list(script = "13a_colorado.R", input = CO_FACILITIES_XLSX,
       how = "Request the CDE Statewide Facility Assessment school results export (260212-Statewide_School_Results.xlsx) from CDE Capital Construction and put it in data/raw/state_facilities/colorado."),
  list(script = "13d_colorado_hvac_systems.R", input = file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx"),
       how = "Request the CDE Statewide Facility Assessment HVAC systems export (261211-State_HVAC_Systems.xlsx) from CDE and put it in data/raw/state_facilities/colorado."),
  list(script = "13e_colorado_campus_locations.R", input = file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx"),
       how = "Campus locations for the HVAC inventory. Needs the HVAC systems export (see 13d)."),
  list(script = "13f_colorado_campus_heat.R", input = file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx"),
       how = "PRISM heat at campus points. Needs 13e. The PRISM download is long but resumes where it stopped."),
  list(script = "13g_colorado_campus_smoke_ozone_burn.R", input = file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx"),
       how = "Smoke, ozone and burn days at campus points. Needs 13e."),
  list(script = "13h_colorado_campus_models.R", input = file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx"),
       how = "Campus-level HVAC models (SI). Needs 13d to 13g. The USGS elevation lookup is cached and resumes."),
  list(script = "13i_colorado_elevation_heat_trends.R", input = file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx"),
       how = "SI check of heat trends by elevation. Needs 13f and 13h."),
  list(script = "13b_maryland.R", input = MD_FACILITIES_CSV, optional = TRUE,
       how = "Export the facilities list from https://www.devmdschoolconstruction.org/web/facilities/list into data/raw/state_facilities/maryland."),
  list(script = "13c_florida.R", input = FL_FACILITIES_CSV, optional = TRUE,
       how = "Download the FISH age of facilities workbook from https://www.fldoe.org/finance/edual-facilities/fl-inventory-of-school-houses-fish.stml into data/raw/state_facilities/florida.")
)

failed <- character()
include_md_fl <- Sys.getenv("INCLUDE_MD_FL") == "1"
for (st in states) {
  if (isTRUE(st$optional) && !include_md_fl) {
    message("Skipping ", st$script, " (not part of the paper; set INCLUDE_MD_FL=1 to run it)")
    next
  }
  if (!file.exists(st$input)) {
    message("Skipping ", st$script, ". Missing input: ", st$input, "\n  ", st$how)
    failed <- c(failed, st$script)
    next
  }
  log_file <- file.path(LOG_DIR, sub("\\.R$", ".log", st$script))
  message("Running ", st$script, " (log: ", log_file, ")")
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(here::here("R", st$script)),
                    stdout = log_file, stderr = log_file)
  if (status != 0) failed <- c(failed, st$script)
}

if (length(failed)) {
  warning("State case studies not completed: ", paste(failed, collapse = ", "), call. = FALSE)
}
