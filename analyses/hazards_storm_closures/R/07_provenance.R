# ============================================================
# 07_provenance.R -- output/sources.csv (inputs with date and MD5) and logs/sessionInfo.txt
# ============================================================
source(file.path(Sys.getenv("SC_DIR", "~/Downloads/hazards_storm_closures"), "R", "00_config.R")); suppressPackageStartupMessages(library(fixest))
f <- c(CDC_CSV, CDC_META, DAILY_FST, TC_CSV, PANEL_FST, SEDA_CSV, file.path(CCD_DIR, "schools_ccd_directory.csv")); s <- c("CDC Prolonged Unplanned School Closures, USA, 2011-2019 (data.cdc.gov 5iuf-feyd)", "CDC metadata", "National district-day hazards (SchoolDistricts R/08)", "Modelled storm wind by district and storm, StormR on IBTrACS v04r01 (SchoolDistricts R/04)", "District panel: SAIPE poverty, locale, race (SchoolDistricts)", "SEDA 2025.2, used under its data use agreement (hazards_outcomes R/02)", "NCES CCD directory, Urban Institute Education Data Portal (hazards_national_schools R/01)")
u <- fread(file.path(RAW_DIR, "cdc", "sources.csv")); z <- data.table(source = s, path = f, url = c(u$url, rep("", 5)), date_on_disk = format(as.Date(file.mtime(f))), bytes = file.size(f), md5 = unname(tools::md5sum(f))); fwrite(z, file.path(OUT_DIR, "sources.csv")); print(z[, .(source, date_on_disk, md5)])
writeLines(capture.output(print(sessionInfo())), file.path(LOG_DIR, "sessionInfo.txt"))
