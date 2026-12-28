# 02a_download_ccd.R -- NCES Common Core of Data school directory, NY (NYC counties kept) and RI,
# 2009-2023, through the Urban Institute Education Data Portal (year = fall of the school year).
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages(library(educationdata))
f <- file.path(RAW_DIR, "ccd_directory_nyc_ri_2009_2023.csv")
if (!file.exists(f)) {
  x <- rbindlist(lapply(2009:2023, function(y) rbindlist(lapply(c(36, 44), function(s) {
    d <- as.data.table(get_education_data(level = "schools", source = "ccd", topic = "directory", filters = list(year = y, fips = s)))
    if (!nrow(d)) { message("no CCD directory for ", y, " fips ", s); return(NULL) }
    d[, .(year, ncessch, school_name, leaid, lea_name, state_leaid, seasch, fips, county_code, latitude, longitude,
          school_level, school_type, school_status, charter, enrollment, zip_location)]
  }), fill = TRUE)), fill = TRUE)
  x <- x[fips == 44 | county_code %in% NYC_COUNTIES | substr(seasch, 1, 2) %in% c("31", "32", "33", "34", "35")]
  fwrite(x, f)
}
x <- fread(f, colClasses = list(character = c("ncessch", "leaid", "seasch", "state_leaid", "county_code")))
print(x[, .(schools = .N, no_coord = sum(is.na(latitude)), no_seasch = sum(is.na(seasch) | seasch == ""), seasch_nchar = paste(sort(unique(nchar(seasch))), collapse = ",")), by = .(fips, year)][order(fips, year)])
