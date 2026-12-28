# ============================================================
# 01_download_ccd.R -- NCES Common Core of Data, all public schools, bulk CSV files of the Urban Institute
# Education Data Portal (about 1 GB each; year = fall of the school year). Skips files already here.
#   directory    coordinates, enrollment, level, locale, free/reduced-price lunch, 1986 onward
#   enrollment   by grade, race and sex, falls 2017 and 2021 (all grades and both sexes are kept)
# Writes data/raw/ccd/directory_<year>.csv, race_<year>.csv and sources.csv (URL, date, size, md5).
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
options(timeout = 3600); D <- file.path(RAW_DIR, "ccd"); dir.create(D, showWarnings = FALSE); U <- "https://educationdata.urban.org/csv/ccd/"
fs <- c("schools_ccd_directory.csv", sprintf("schools_ccd_enrollment_%d.csv", RACE_FALLS))
for (f in fs) { p <- file.path(D, f); if (file.exists(p)) { cat("have", f, "\n"); next }
  download.file(paste0(U, f), paste0(p, ".part"), mode = "wb", quiet = TRUE); file.rename(paste0(p, ".part"), p); cat("downloaded", f, "\n") }
fwrite(data.table(file = fs, url = paste0(U, fs), downloaded = format(file.mtime(file.path(D, fs))), bytes = file.size(file.path(D, fs)), md5 = unname(tools::md5sum(file.path(D, fs)))), file.path(D, "sources.csv"))
V <- c("year", "ncessch", "leaid", "lea_name", "school_name", "fips", "latitude", "longitude", "urban_centric_locale", "school_level", "school_type", "school_status",
       "charter", "virtual", "enrollment", "free_lunch", "reduced_price_lunch", "free_or_reduced_price_lunch", "direct_certification", "lunch_program")
x <- fread(file.path(D, fs[1]), select = V, colClasses = list(character = c("ncessch", "leaid")))[year %in% CCD_FALLS]
stopifnot(all(CCD_FALLS %in% x$year), !anyDuplicated(x[, .(year, ncessch)]))
for (y in CCD_FALLS) fwrite(x[year == y], file.path(D, sprintf("directory_%d.csv", y)))
print(x[, .(schools = .N, coordinates = sum(is.finite(latitude)), enrollment = sum(enrollment >= 0, na.rm = TRUE), frpl = sum(free_or_reduced_price_lunch >= 0, na.rm = TRUE)), by = year][order(year)])
for (y in RACE_FALLS) { r <- fread(file.path(D, sprintf("schools_ccd_enrollment_%d.csv", y)), colClasses = list(character = "ncessch"))[grade == 99 & sex == 99, .(year, ncessch, race, enrollment)]
  stopifnot(!anyDuplicated(r[, .(ncessch, race)])); fwrite(r, file.path(D, sprintf("race_%d.csv", y))); cat("race", y, nrow(r), "rows; race codes", sort(unique(r$race)), "\n") }
