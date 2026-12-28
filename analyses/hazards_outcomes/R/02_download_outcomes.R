# ============================================================
# 02_download_outcomes.R -- download the outcome data (skips files already downloaded).
#
# 1. SEDA 2025.2 district test scores (Stanford Education Data Archive). Used under the SEDA
#    data use agreement: non-commercial research use, no attempt to identify individuals,
#    cite as Reardon, S. F., Fahle, E. M., Ho, A. D., Shear, B. R., Saliba, J., Min, J., Shim, J.,
#    & Kalogrides, D. (2026). Stanford Education Data Archive (Version SEDA 2025.2).
#    https://doi.org/10.25740/np279jm6134
# 2. ED Data Express chronic absenteeism, EDFacts FS195 (DG814, DG814PCT), SY 2020-21 to 2022-23.
#    https://eddataexpress.ed.gov/resources/reports-and-files/chronic-absenteeism-data
# 3. CRDC chronic absenteeism and enrollment by school, 2013-14, 2015-16, 2017-18, from the
#    Urban Institute Education Data Portal (educationdata package), all-student rows only.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
suppressPackageStartupMessages(library(educationdata))
log_file <- file.path(LOG_DIR, "02_download_outcomes.log"); unlink(log_file)
options(timeout = 3600)

dl <- function(url, dest) {
  if (file.exists(dest) && file.size(dest) > 0) { say("have ", basename(dest), log = log_file); return(invisible(dest)) }
  tmp <- paste0(dest, ".part")
  download.file(url, tmp, mode = "wb", quiet = TRUE)
  file.rename(tmp, dest)
  say("downloaded ", basename(dest), " (", round(file.size(dest) / 1e6, 1), " MB)", log = log_file)
}

# ---- 1. SEDA ----
seda_dir <- file.path(RAW_DIR, "seda"); dir.create(seda_dir, showWarnings = FALSE)
for (f in SEDA_FILES) dl(file.path(SEDA_BASE, f), file.path(seda_dir, f))

# ---- 2. ED Data Express ----
ede_dir <- file.path(RAW_DIR, "ed_data_express"); dir.create(ede_dir, showWarnings = FALSE)
for (k in names(EDE_ZIPS)) {
  z <- file.path(ede_dir, paste0(k, "_chronic_absenteeism.zip"))
  dl(EDE_ZIPS[[k]], z)
  unzip(z, exdir = file.path(ede_dir, k), overwrite = TRUE)
}

# ---- 3. CRDC via the Urban Institute Education Data Portal ----
crdc_dir <- file.path(RAW_DIR, "crdc"); dir.create(crdc_dir, showWarnings = FALSE)
for (y in CRDC_YEARS) {
  for (topic in c("chronic-absenteeism", "enrollment")) {
    f <- file.path(crdc_dir, sprintf("crdc_%s_%d.csv", topic, y))
    if (file.exists(f)) { say("have ", basename(f), log = log_file); next }
    d <- get_education_data(level = "schools", source = "crdc", topic = topic,
                            subtopic = list("race", "sex"),
                            filters = list(year = y, race = 99, sex = 99), add_labels = FALSE)
    fwrite(as.data.table(d), f)
    say(sprintf("downloaded CRDC %s %d: %d rows", topic, y, nrow(d)), log = log_file)
  }
}
