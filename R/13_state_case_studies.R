# ============================================================
# 13_state_case_studies.R
# Runs the three state facility case studies, each in its own R process.
# The Rmd kept them in one chunk sequence. This driver splits them so that a
# missing input for one state does not stop the other two.
# ============================================================

source(here::here("R", "00_config.R"))

states <- list(
  list(script = "13a_colorado.R", input = CO_FACILITIES_XLSX,
       how = "Request the CDE Statewide Facility Assessment school results export (260212-Statewide_School_Results.xlsx) from CDE Capital Construction and put it in data/raw/state_facilities/colorado."),
  list(script = "13d_colorado_hvac_systems.R", input = file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx"),
       how = "Request the CDE Statewide Facility Assessment HVAC systems export (261211-State_HVAC_Systems.xlsx) from CDE and put it in data/raw/state_facilities/colorado."),
  list(script = "13b_maryland.R", input = MD_FACILITIES_CSV,
       how = "Export the facilities list from https://www.devmdschoolconstruction.org/web/facilities/list into data/raw/state_facilities/maryland."),
  list(script = "13c_florida.R", input = FL_FACILITIES_CSV,
       how = "Download the FISH age of facilities workbook from https://www.fldoe.org/finance/edual-facilities/fl-inventory-of-school-houses-fish.stml into data/raw/state_facilities/florida.")
)

failed <- character()
for (st in states) {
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
