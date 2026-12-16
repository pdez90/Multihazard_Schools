# Build app/data/overlap.rds: how many hazard days fall in the months when school is in session
#
# Reads the district school-year hazard counts from the companion outcomes pipeline:
#   ../hazards_outcomes/data/derived/district_schoolyear_hazards.csv
# (built by hazards_outcomes/R/01_schoolyear_hazards.R). Set HO_DERIVED to read it from elsewhere.
# A school year runs July to June. The "_insession" columns count only September to May.
# Only national averages go into the app, no district values.
#
# Run from the repository root:  Rscript R/21_build_overlap_app_data.R

suppressPackageStartupMessages(library(data.table))

HO_DERIVED <- Sys.getenv("HO_DERIVED", file.path("..", "hazards_outcomes", "data", "derived"))
APP_DIR <- file.path("app", "data")
f <- file.path(HO_DERIVED, "district_schoolyear_hazards.csv")
if (!file.exists(f)) stop("Missing ", f, ". Run hazards_outcomes/R/01_schoolyear_hazards.R first.")

measures <- c(
  heat = "Extreme heat", smoke = "Wildfire smoke", ozone = "Ozone at or above 70 ppb",
  storm = "Tropical storm", burn = "Wildfire burn zone",
  atleast_2 = "Any 2 or more hazards", atleast_3 = "Any 3 or more hazards",
  heat_smoke = "Heat and smoke", heat_ozone = "Heat and ozone", smoke_ozone = "Smoke and ozone"
)
cols <- c("leaid", "sy", "n_days", "n_days_insession", paste0("days_", names(measures)), paste0("days_", names(measures), "_insession"))
d <- fread(f, select = cols)
d <- d[n_days >= 365]   # complete school years only

out <- rbindlist(lapply(names(measures), function(m) {
  a <- d[[paste0("days_", m)]]; b <- d[[paste0("days_", m, "_insession")]]
  data.table(measure = m, label = measures[[m]],
             days_school_year = mean(a, na.rm = TRUE), days_sep_may = mean(b, na.rm = TRUE))
}))
out[, share_sep_may := days_sep_may / days_school_year]
attr(out, "n_district_years") <- nrow(d)
attr(out, "school_years") <- range(d$sy)
print(out)
message(sprintf("%s district school years, %d to %d", format(nrow(d), big.mark = ","), min(d$sy), max(d$sy)))

saveRDS(list(school_year = out, n_district_years = nrow(d), school_years = range(d$sy)),
        file.path(APP_DIR, "overlap.rds"))
message("Wrote ", file.path(APP_DIR, "overlap.rds"))
