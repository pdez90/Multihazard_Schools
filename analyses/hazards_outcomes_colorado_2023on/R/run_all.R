# run_all.R -- Colorado schools, 2023-24 onward. From the project folder:  Rscript R/run_all.R
# Needs: data.table, fixest, terra (GDAL with GRIB and netCDF), sf, readxl, curl, jsonlite, ggplot2
steps <- c("00b_download_schools", "01_download_hazards", "01b_download_hrrr_smoke", "02_school_exposures", "02b_burn_zones", "02c_smoke_check", "03_buildings", "04_outcomes", "05_models", "05b_detectable", "06_denver_ac", "07_figure")
for (s in steps) { cat("\n==", s, "\n"); source(file.path(Sys.getenv("CO2_DIR", "."), "R", paste0(s, ".R")), local = new.env()) }
