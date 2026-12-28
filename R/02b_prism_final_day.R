# 02b: the PRISM day after the panel ends
#
# PRISM labels each 24 hours by the morning they end (12:00 UTC), so the maximum temperature of 31 December 2023 is in the
# file labelled 1 January 2024. Step 08 needs that file to date heat on the last day of the panel. This script extracts it
# for the 2023 districts, in the same way and with the same columns as R/02_prism_heat.R, and writes it to
# data/derived/prism_final_day, apart from the 168 monthly files.
#
# Run from the repository root:  Rscript R/02b_prism_final_day.R

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(sf); library(dplyr); library(terra); library(exactextractr); library(readr) })
sf::sf_use_s2(TRUE)
d <- PRISM_FINAL_LABEL
tmp <- tempfile("prism_"); dir.create(tmp)
zip <- file.path(tmp, "tmax.zip")
options(timeout = 600)
download.file(sprintf("https://data.prism.oregonstate.edu/time_series/us/an/800m/tmax/daily/%s/prism_tmax_us_30s_%s.zip",
                      format(d, "%Y"), format(d, "%Y%m%d")), zip, mode = "wb", quiet = TRUE)
unzip(zip, exdir = tmp)
r <- terra::rast(list.files(tmp, "\\.tif$", full.names = TRUE, recursive = TRUE)[1])

load(DISTRICT_PANEL_RDATA)
p <- district_saipe_panel_final %>%
  filter(year == max(MAIN_YEARS)) %>%
  st_make_valid() %>%
  st_transform(4269) %>%
  mutate(join_id = as.character(join_id), district_id = as.character(district_id)) %>%
  group_by(join_id) %>% slice(1) %>% ungroup()
p$tmax_daily <- exactextractr::exact_extract(r, p, "mean", progress = FALSE)
out <- st_drop_geometry(p) %>% mutate(date = d) %>%
  select(year, date, join_id, district_id, district_name, state_fips, district_type, est_population_total, est_population_5_17,
         est_population_5_17_poverty, est_population_5_17_poverty_pct, est_population_5_17_pct, tmax_daily)
gaps <- sum(is.na(out$tmax_daily) & !out$state_fips %in% c("02", "15", "60", "66", "69", "72", "78"))
if (gaps) stop(gaps, " districts in the lower 48 have no temperature for ", d)
dir.create(dirname(PRISM_FINAL_CSV), recursive = TRUE, showWarnings = FALSE)
write_csv(out, paste0(PRISM_FINAL_CSV, ".part")); file.rename(paste0(PRISM_FINAL_CSV, ".part"), PRISM_FINAL_CSV)
unlink(tmp, recursive = TRUE)
cat("Wrote", nrow(out), "districts for the file labelled", format(d), "\n"); print(summary(out$tmax_daily))
