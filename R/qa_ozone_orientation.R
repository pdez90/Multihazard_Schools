# ============================================================
# qa_ozone_orientation.R
# Checks the orientation of the Wang et al. ozone raster against Liu et al.
#
# The original Rmd built each Wang raster with read_ozone_raster_explicit() and
# then flipped it east to west. This script takes that function verbatim from
# archive/SchoolDistricts.Rmd, so the "original" version uses exactly the Rmd's
# ncdf4 read and raster construction. The "corrected" version is the same raster
# with the flip undone. Liu et al. serves as an independent reference.
#
# It maps one summer day (15 July 2013) and the July 2013 mean for all three
# versions, and it plots district means of each Wang version against Liu.
# Output: output/qa/ozone_orientation_check.png
# ============================================================

source(here::here("R", "00_config.R"))

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(terra)
  library(ncdf4)
  library(exactextractr)
})

qa_dir <- file.path(OUTPUT_DIR, "qa")
dir.create(qa_dir, recursive = TRUE, showWarnings = FALSE)
out_png <- file.path(qa_dir, "ozone_orientation_check.png")

UGM3_PER_PPB <- 1.96   # ozone at 25 C and 1 atm
conus <- terra::ext(-125, -66, 24, 50)
qa_day <- as.Date("2013-07-15")
qa_month <- "201307"

# ---------------- the Rmd's own read function ----------------
rmd <- readLines(here::here("archive", "SchoolDistricts.Rmd"))
start <- grep("^read_ozone_raster_explicit <- function", rmd)
end <- start + which(rmd[start:length(rmd)] == "}")[1] - 1
eval(parse(text = rmd[start:end]))
stopifnot(any(grepl("terra::flip(r, direction = \"horizontal\")", rmd[start:end], fixed = TRUE)))

wang_files <- list.files(OZONE_WANG_DIR, pattern = "^ozone-201307[0-9]{2}\\.nc$",
                         recursive = TRUE, full.names = TRUE)
wang_files <- sort(wang_files)
stopifnot(length(wang_files) == 31)

read_wang <- function(f) {
  orig <- read_ozone_raster_explicit(f, "O3")                     # exactly as in the Rmd
  corr <- terra::flip(orig, direction = "horizontal")             # flip undone
  list(orig = terra::crop(orig, conus) / UGM3_PER_PPB,
       corr = terra::crop(corr, conus) / UGM3_PER_PPB)
}

wang_day_file <- wang_files[basename(wang_files) == paste0("ozone-", format(qa_day, "%Y%m%d"), ".nc")]
wang_day <- read_wang(wang_day_file)

wang_all <- lapply(wang_files, read_wang)
wang_month <- list(
  orig = terra::mean(terra::rast(lapply(wang_all, `[[`, "orig")), na.rm = TRUE),
  corr = terra::mean(terra::rast(lapply(wang_all, `[[`, "corr")), na.rm = TRUE)
)

# ---------------- Liu et al. (independent reference, ppb) ----------------
liu_file <- file.path(OZONE_LIU_DIR, paste0("CONUS_O3_MDA8_p01_daily_", qa_month, ".nc"))
nc <- nc_open(liu_file)
llon <- ncvar_get(nc, "lon")
llat <- ncvar_get(nc, "lat")
liu_layer <- function(k) {
  v <- ncvar_get(nc, "O3", start = c(1, 1, k), count = c(-1, -1, 1))
  m <- t(v)
  if (llat[1] < llat[length(llat)]) m <- m[nrow(m):1, ]
  rx <- diff(range(llon)) / (length(llon) - 1)
  ry <- diff(range(llat)) / (length(llat) - 1)
  terra::rast(m, crs = "EPSG:4326",
              extent = terra::ext(min(llon) - rx / 2, max(llon) + rx / 2,
                                  min(llat) - ry / 2, max(llat) + ry / 2))
}
n_days <- nc$dim$time$len
liu_day <- liu_layer(as.integer(format(qa_day, "%d")))
liu_month <- terra::mean(terra::rast(lapply(seq_len(n_days), liu_layer)), na.rm = TRUE)
nc_close(nc)

# ---------------- district means (2013 districts, contiguous US) ----------------
load(DISTRICT_PANEL_RDATA)
d13 <- district_saipe_panel_final %>%
  filter(year == 2013, !(state_fips %in% c("02", "15", "60", "66", "69", "72", "78"))) %>%
  st_make_valid() %>%
  st_transform(4326)
rm(district_saipe_panel_final)

dist_means <- data.frame(
  join_id = d13$join_id,
  wang_orig = exact_extract(wang_month$orig, d13, "mean", progress = FALSE),
  wang_corr = exact_extract(wang_month$corr, d13, "mean", progress = FALSE),
  liu = exact_extract(liu_month, d13, "mean", progress = FALSE)
)
dist_means <- dist_means[complete.cases(dist_means), ]
r_orig <- cor(dist_means$wang_orig, dist_means$liu)
r_corr <- cor(dist_means$wang_corr, dist_means$liu)
write.csv(dist_means, file.path(qa_dir, "ozone_orientation_district_means_201307.csv"), row.names = FALSE)

# ---------------- figure ----------------
lim <- c(15, 75)
pal <- hcl.colors(60, "YlOrRd", rev = TRUE)
show_map <- function(r, title) {
  r <- terra::clamp(r, lim[1], lim[2])
  terra::plot(r, col = pal, range = lim, main = title, axes = FALSE, mar = c(1, 1, 2.5, 4),
              plg = list(title = "ppb"))
}
liu_day_plot <- terra::aggregate(liu_day, 10, mean, na.rm = TRUE)
liu_month_plot <- terra::aggregate(liu_month, 10, mean, na.rm = TRUE)

png(out_png, width = 3600, height = 3300, res = 250)
par(oma = c(0, 0, 3, 0))
layout(matrix(c(1, 1, 2, 2, 3, 3,
                4, 4, 5, 5, 6, 6,
                7, 7, 7, 8, 8, 8), nrow = 3, byrow = TRUE), heights = c(1, 1, 1.2))
show_map(wang_day$orig, "Wang, original Rmd (flipped)\n15 July 2013")
show_map(wang_day$corr, "Wang, corrected (no flip)\n15 July 2013")
show_map(liu_day_plot, "Liu et al. (reference)\n15 July 2013")
show_map(wang_month$orig, "Wang, original Rmd (flipped)\nJuly 2013 mean")
show_map(wang_month$corr, "Wang, corrected (no flip)\nJuly 2013 mean")
show_map(liu_month_plot, "Liu et al. (reference)\nJuly 2013 mean")

par(mar = c(5, 5, 3, 1))
sc <- function(x, title, r) {
  plot(dist_means$liu, x, pch = 16, cex = 0.3, col = adjustcolor("grey20", 0.25),
       xlab = "Liu et al., district mean MDA8 (ppb)", ylab = "Wang et al., district mean MDA8 (ppb)",
       main = sprintf("%s\nr = %.2f across %s districts", title, r, format(nrow(dist_means), big.mark = ",")),
       xlim = c(20, 75), ylim = c(20, 75))
  abline(0, 1, col = "firebrick", lty = 2)
}
sc(dist_means$wang_orig, "July 2013 district means, original Rmd (flipped)", r_orig)
sc(dist_means$wang_corr, "July 2013 district means, corrected (no flip)", r_corr)
mtext("Wang et al. ozone orientation check (Wang converted from ug/m3 to ppb at 1.96 ug/m3 per ppb)",
      outer = TRUE, cex = 1.1, font = 2)
dev.off()

cat(sprintf("July 2013 district means: r(original, Liu) = %.3f, r(corrected, Liu) = %.3f, n = %d\n",
            r_orig, r_corr, nrow(dist_means)))
cat(sprintf("15 July 2013, CONUS cells at 0.1 deg: r(original, Liu) = %.3f, r(corrected, Liu) = %.3f\n",
            cor(values(wang_day$orig), values(terra::resample(liu_day_plot, wang_day$orig)), use = "complete.obs"),
            cor(values(wang_day$corr), values(terra::resample(liu_day_plot, wang_day$corr)), use = "complete.obs")))
cat("Saved ", out_png, "\n", sep = "")
