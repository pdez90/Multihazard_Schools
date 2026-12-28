# ============================================================
# 02_prism_heat.R
# PRISM 800 m daily tmax -> district-day mean tmax, 2010-2023
#
# Notes:
#  - You can set test_months from the command line (Rscript R/02_prism_heat.R 2010-07),
#    and the year loop then covers only the years that contain those months.
#  - n_workers is capped at availableCores() - 2 and at 12, one worker per month. Setting
#    the PRISM_WORKERS environment variable lowers it further.
#  - The existing per-date tryCatch catches download errors such as throttling or a 404
#    and logs them in diagnostics/failed_dates_YYYY-MM.csv.
# ============================================================

source(here::here("R", "00_config.R"))
load(DISTRICT_PANEL_RDATA)

# ============================================================
# PRISM 800m DAILY MAXIMUM TEMPERATURE
# ALL YEARS 2010-2023
# - loops over years sequentially
# - processes months in parallel within each year
# - writes monthly CSVs + diagnostics
# ============================================================

library(sf)
library(dplyr)
library(stringr)
library(terra)
library(exactextractr)
library(readr)
library(future)
library(future.apply)
library(tibble)

options(timeout = 600)

# ---------------- USER INPUTS ----------------
years_to_run <- 2010:2023

base_output_dir <- PRISM_OUT_DIR
dir.create(base_output_dir, recursive = TRUE, showWarnings = FALSE)

# overwrite existing monthly CSVs if they already exist?
overwrite_existing_months <- FALSE

# if TRUE, clears old outputs for a year before rerunning that year
reset_year_outputs <- FALSE

# PRISM variables
vars_daily <- c("tmax")

# optional test mode:
# NULL = all months
# example: c("2023-01") or c("2010-01","2010-02")
test_months <- NULL
cmd_args <- commandArgs(trailingOnly = TRUE)
if (length(cmd_args) > 0) test_months <- cmd_args
if (!is.null(test_months)) {
  years_to_run <- intersect(years_to_run, as.integer(unique(substr(test_months, 1, 4))))
}

# parallel workers within each year
n_workers <- max(1, min(12, future::availableCores() - 2))
if (nzchar(Sys.getenv("PRISM_WORKERS"))) n_workers <- min(n_workers, as.integer(Sys.getenv("PRISM_WORKERS")))  # lets you lower the load on the PRISM server

# ---------------- CHECK REQUIRED OBJECT ----------------
stopifnot(exists("district_saipe_panel_final"))

# ---------------- URL BUILDERS ----------------
build_prism_daily_url <- function(var, date) {
  date <- as.Date(date)
  yyyy <- format(date, "%Y")
  ymd  <- format(date, "%Y%m%d")

  sprintf(
    "https://data.prism.oregonstate.edu/time_series/us/an/800m/%s/daily/%s/prism_%s_us_30s_%s.zip",
    var, yyyy, var, ymd
  )
}

build_prism_normal_url <- function(var, date) {
  date <- as.Date(date)
  md_template <- format(date, "2020%m%d")

  sprintf(
    "https://data.prism.oregonstate.edu/normals/us/800m/%s/daily/prism_%s_us_30s_%s_avg_30y.zip",
    var, var, md_template
  )
}

# ---------------- HELPERS ----------------
download_file_if_needed <- function(url, destfile, overwrite = FALSE) {
  if (!file.exists(destfile) || isTRUE(overwrite)) {
    suppressWarnings(download.file(url, destfile, mode = "wb", quiet = TRUE))
  }

  if (!file.exists(destfile) || file.info(destfile)$size <= 0) {
    stop("Download failed or empty file: ", url)
  }

  destfile
}

unzip_single_tif <- function(zip_path, exdir) {
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)

  zip_listing <- tryCatch(unzip(zip_path, list = TRUE), error = function(e) NULL)
  if (is.null(zip_listing) || nrow(zip_listing) == 0) {
    stop("Unreadable or empty zip: ", zip_path)
  }

  unzip(zip_path, exdir = exdir)
  tif <- list.files(exdir, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)

  if (length(tif) == 0) stop("No .tif found in ", zip_path)
  tif[1]
}

read_prism_from_zip <- function(zip_path, exdir) {
  tif_path <- unzip_single_tif(zip_path, exdir)
  terra::rast(tif_path)
}

cleanup_dir <- function(path) {
  if (dir.exists(path)) unlink(path, recursive = TRUE, force = TRUE)
}

extract_polygon_mean <- function(r, polys, value_name) {
  vals <- exactextractr::exact_extract(r, polys, "mean")
  tibble(
    join_id = polys$join_id,
    !!value_name := vals
  )
}

# ---------------- MONTH PROCESSOR ----------------
process_one_month <- function(month_string,
                              districts_sf,
                              vars_daily,
                              monthly_output_dir,
                              diagnostics_output_dir,
                              temp_root_dir,
                              overwrite_existing_months = FALSE) {

  final_csv <- file.path(monthly_output_dir, paste0("district_prism_daily_", month_string, ".csv"))
  month_csv <- paste0(final_csv, ".part")  # renamed to final_csv only when every day is there
  month_diag_csv <- file.path(diagnostics_output_dir, paste0("date_diag_", month_string, ".csv"))
  month_fail_csv <- file.path(diagnostics_output_dir, paste0("failed_dates_", month_string, ".csv"))

  if (cache_ok(final_csv, DISTRICT_PANEL_RDATA) && !overwrite_existing_months) {
    return(tibble(
      month = month_string,
      status = "skipped_existing",
      n_dates_attempted = NA_integer_,
      n_dates_succeeded = NA_integer_,
      n_dates_failed = NA_integer_,
      output_csv = final_csv
    ))
  }

  month_dates <- seq(
    as.Date(paste0(month_string, "-01")),
    as.Date(format(as.Date(paste0(month_string, "-01")) + 35, "%Y-%m-01")) - 1,
    by = "day"
  )
  month_dates <- month_dates[format(month_dates, "%Y-%m") == month_string]

  worker_temp_dir <- file.path(temp_root_dir, paste0("worker_", gsub("-", "", month_string)))
  dir.create(worker_temp_dir, recursive = TRUE, showWarnings = FALSE)

  if (file.exists(month_csv)) file.remove(month_csv)  # left by an interrupted run
  if (file.exists(month_diag_csv)) file.remove(month_diag_csv)
  if (file.exists(month_fail_csv)) file.remove(month_fail_csv)

  first_write <- TRUE
  date_diags <- vector("list", length(month_dates))
  failed_dates <- vector("list", length(month_dates))

  for (i in seq_along(month_dates)) {
    d <- month_dates[i]
    day_dir <- file.path(worker_temp_dir, format(d, "%Y%m%d"))
    dir.create(day_dir, recursive = TRUE, showWarnings = FALSE)

    ok <- TRUE
    err_msg <- NA_character_

    out_day <- tryCatch({

      extracted_list <- list()

      for (v in vars_daily) {
        daily_zip <- file.path(day_dir, paste0("daily_", v, ".zip"))
        daily_dir <- file.path(day_dir, paste0("daily_", v))
        daily_url <- build_prism_daily_url(v, d)

        download_file_if_needed(daily_url, daily_zip, overwrite = TRUE)
        r_daily <- read_prism_from_zip(daily_zip, daily_dir)

        daily_name <- paste0(v, "_daily")

        ext_daily <- extract_polygon_mean(r_daily, districts_sf, daily_name)

        extracted_list[[v]] <- ext_daily

        rm(r_daily, ext_daily)
        gc()
      }

      vals <- Reduce(function(x, y) left_join(x, y, by = "join_id"), extracted_list)

      out <- districts_sf %>%
        st_drop_geometry() %>%
        left_join(vals, by = "join_id") %>%
        mutate(
          date = as.Date(d)
        ) %>%
        select(
          year,
          date,
          join_id,
          district_id,
          district_name,
          state_fips,
          district_type,
          est_population_total,
          est_population_5_17,
          est_population_5_17_poverty,
          est_population_5_17_poverty_pct,
          est_population_5_17_pct,
          tmax_daily
        )

      out

    }, error = function(e) {
      ok <<- FALSE
      err_msg <<- conditionMessage(e)
      NULL
    })

    if (ok) {
      write_csv(out_day, month_csv, append = !first_write, col_names = first_write)
      first_write <- FALSE

      date_diags[[i]] <- tibble(
        month = month_string,
        date = as.Date(d),
        status = "success",
        n_rows = nrow(out_day),
        n_missing_tmax_daily = sum(is.na(out_day$tmax_daily))
      )
    } else {
      failed_dates[[i]] <- tibble(
        month = month_string,
        date = as.Date(d),
        error = err_msg
      )

      date_diags[[i]] <- tibble(
        month = month_string,
        date = as.Date(d),
        status = "failed",
        n_rows = NA_integer_,
        n_missing_tmax_daily = NA_integer_
      )
    }

    cleanup_dir(day_dir)
    gc()
  }

  date_diag_df <- bind_rows(date_diags)
  failed_df <- bind_rows(failed_dates)

  write_csv(date_diag_df, month_diag_csv)
  if (nrow(failed_df) > 0) write_csv(failed_df, month_fail_csv)

  cleanup_dir(worker_temp_dir)

  # A month with a failed day keeps its .part name, so the next run fetches it again and step 08 never reads it.
  complete <- nrow(failed_df) == 0 && nrow(date_diag_df) == length(month_dates)
  if (complete) file.rename(month_csv, final_csv)

  tibble(
    month = month_string,
    status = if (complete) "completed" else "incomplete",
    n_dates_attempted = nrow(date_diag_df),
    n_dates_succeeded = sum(date_diag_df$status == "success"),
    n_dates_failed = sum(date_diag_df$status == "failed"),
    output_csv = final_csv
  )
}

# ---------------- MASTER SUMMARY HOLDER ----------------
master_year_summary <- vector("list", length(years_to_run))

# ---------------- LOOP OVER YEARS ----------------
for (yy_i in seq_along(years_to_run)) {

  year_to_run <- years_to_run[yy_i]
  message("============================================================")
  message("STARTING YEAR ", year_to_run)
  message("============================================================")

  year_output_dir <- file.path(base_output_dir, paste0("prism_", year_to_run))
  monthly_output_dir <- file.path(year_output_dir, "monthly_csv")
  diagnostics_output_dir <- file.path(year_output_dir, "diagnostics")
  temp_root_dir <- file.path(year_output_dir, "temp_work")

  dir.create(year_output_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(monthly_output_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(diagnostics_output_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(temp_root_dir, recursive = TRUE, showWarnings = FALSE)

  if (isTRUE(reset_year_outputs)) {
    if (dir.exists(monthly_output_dir)) unlink(monthly_output_dir, recursive = TRUE, force = TRUE)
    if (dir.exists(diagnostics_output_dir)) unlink(diagnostics_output_dir, recursive = TRUE, force = TRUE)
    if (dir.exists(temp_root_dir)) unlink(temp_root_dir, recursive = TRUE, force = TRUE)

    dir.create(monthly_output_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(diagnostics_output_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(temp_root_dir, recursive = TRUE, showWarnings = FALSE)
  }

  districts_y <- district_saipe_panel_final %>%
    filter(year == year_to_run) %>%
    st_make_valid() %>%
    st_transform(4269) %>%
    mutate(
      join_id = as.character(join_id),
      district_id = as.character(district_id)
    ) %>%
    select(
      year,
      join_id,
      district_id,
      district_name,
      state_fips,
      district_type,
      est_population_total,
      est_population_5_17,
      est_population_5_17_poverty,
      est_population_5_17_poverty_pct,
      est_population_5_17_pct,
      geometry
    ) %>%
    group_by(join_id) %>%
    slice(1) %>%
    ungroup()

  district_diag <- tibble(
    year = year_to_run,
    n_districts = nrow(districts_y),
    n_unique_join_id = n_distinct(districts_y$join_id),
    crs_epsg = st_crs(districts_y)$epsg,
    bbox_xmin = unname(st_bbox(districts_y)[["xmin"]]),
    bbox_ymin = unname(st_bbox(districts_y)[["ymin"]]),
    bbox_xmax = unname(st_bbox(districts_y)[["xmax"]]),
    bbox_ymax = unname(st_bbox(districts_y)[["ymax"]])
  )

  write_csv(district_diag, file.path(diagnostics_output_dir, paste0("district_diag_", year_to_run, ".csv")))
  print(as.data.frame(district_diag), row.names = FALSE)

  date_start <- as.Date(sprintf("%d-01-01", year_to_run))
  date_end   <- as.Date(sprintf("%d-12-31", year_to_run))

  all_dates <- seq(date_start, date_end, by = "day")
  date_tbl <- tibble(
    date = all_dates,
    month = format(all_dates, "%Y-%m")
  )

  months_to_run <- unique(date_tbl$month)
  if (!is.null(test_months)) {
    months_to_run <- intersect(months_to_run, test_months)
  }

  future::plan(multisession, workers = n_workers)

  month_results <- future.apply::future_lapply(
    months_to_run,
    FUN = process_one_month,
    districts_sf = districts_y,
    vars_daily = vars_daily,
    monthly_output_dir = monthly_output_dir,
    diagnostics_output_dir = diagnostics_output_dir,
    temp_root_dir = temp_root_dir,
    overwrite_existing_months = overwrite_existing_months,
    future.seed = TRUE
  )

  future::plan(sequential)

  month_summary <- bind_rows(month_results)
  write_csv(month_summary, file.path(diagnostics_output_dir, paste0("month_summary_", year_to_run, ".csv")))
  print(month_summary)

  date_diag_files <- list.files(
    diagnostics_output_dir,
    pattern = "^date_diag_.*\\.csv$",
    full.names = TRUE
  )

  all_date_diag <- lapply(date_diag_files, read_csv, show_col_types = FALSE) %>%
    bind_rows()

  write_csv(
    all_date_diag,
    file.path(diagnostics_output_dir, paste0("all_date_diagnostics_", year_to_run, ".csv"))
  )

  overall_diag <- tibble(
    year = year_to_run,
    n_districts = nrow(districts_y),
    n_months_attempted = nrow(month_summary),
    n_months_completed = sum(month_summary$status == "completed"),
    n_dates_attempted = sum(month_summary$n_dates_attempted, na.rm = TRUE),
    n_dates_succeeded = sum(month_summary$n_dates_succeeded, na.rm = TRUE),
    n_dates_failed = sum(month_summary$n_dates_failed, na.rm = TRUE),
    n_month_csv_written = sum(file.exists(month_summary$output_csv))
  )

  write_csv(overall_diag, file.path(diagnostics_output_dir, paste0("overall_diag_", year_to_run, ".csv")))
  print(overall_diag)

  master_year_summary[[yy_i]] <- overall_diag

  cleanup_dir(temp_root_dir)
  gc()

  message("Done year ", year_to_run, ". Monthly outputs: ", monthly_output_dir)
  message("Diagnostics: ", diagnostics_output_dir)
}

# ---------------- MASTER SUMMARY ACROSS YEARS ----------------
master_year_summary_df <- bind_rows(master_year_summary)
write_csv(master_year_summary_df, file.path(base_output_dir, "master_year_summary_2010_2023.csv"))
print(master_year_summary_df)
if (sum(master_year_summary_df$n_dates_failed, na.rm = TRUE) > 0) {
  stop("Some days failed to download (see diagnostics/failed_dates_*.csv). Run this step again to fetch those months.")
}

message("============================================================")
message("ALL YEARS COMPLETE")
message("Base output directory: ", base_output_dir)
message("============================================================")
