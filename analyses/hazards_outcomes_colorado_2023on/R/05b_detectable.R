# 05b_detectable.R -- the largest rise in absence ON a hazard day that the annual estimates still allow.
# If the whole effect falls on the hazard day, one more day at +D points raises a school's yearly rate by D / (days in
# session), so D = (upper 95% limit per day) x (median days in session).
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R"))
a <- fread(file.path(DER_DIR, "panel_attendance.csv"))[sy >= 2024]; med_days <- a[, median(days_in_session, na.rm = TRUE)]
t <- fread(file.path(OUT_DIR, "Table1_hazards_all_schools.csv"))[grepl("^Absence", outcome) & primary == TRUE]
o <- t[, .(hazard, label, median_days_in_session = med_days, upper_limit_points_on_hazard_day = hi / per * med_days)]; print(o); fwrite(o, file.path(OUT_DIR, "Table_detectable_same_day_effect.csv"))
