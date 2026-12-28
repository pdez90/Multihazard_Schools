# ============================================================
# download_ozone.R
# Downloads the two ozone datasets into data/raw and checks each file
# against the MD5 checksum that the repository publishes.
#
#   Rscript R/download_ozone.R wang   # Wang et al. 2025, Zenodo, one zip per year
#   Rscript R/download_ozone.R liu    # Liu et al. 2026, Yale Dataverse, one NetCDF per month
#
# The script skips any file that is already present with the right checksum and
# resumes partial downloads with the curl R package, so you can stop and restart it safely.
# 05a_ozone_wang.R and 05b_ozone_liu.R call the same functions.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages(library(jsonlite))

md5_ok <- function(path, md5) {
  file.exists(path) && identical(unname(tools::md5sum(path)), md5)
}

# Downloads url to dest with resume and retries, then checks the MD5.
fetch_checked <- function(url, dest, md5, size = NA) {
  if (md5_ok(dest, md5)) {
    message(format(Sys.time()), "  ok (already complete): ", basename(dest))
    return(invisible(dest))
  }
  part <- paste0(dest, ".part")
  for (attempt in 1:5) {
    message(format(Sys.time()), "  downloading ", basename(dest), " (attempt ", attempt, ")")
    res <- tryCatch(curl::multi_download(url, part, resume = TRUE, progress = FALSE),
                    error = function(e) data.frame(success = FALSE, status_code = NA))
    # multi_download reports success for any HTTP reply, so check the status too. 206 is a
    # resumed download and 416 means the partial file was already complete.
    status <- if (isTRUE(res$success[1]) && isTRUE(res$status_code[1] %in% c(200, 206, 416))) 0L else 1L
    if (status == 0 && md5_ok(part, md5)) {
      file.rename(part, dest)
      message(format(Sys.time()), "  done: ", basename(dest),
              " (", round(file.info(dest)$size / 1e9, 2), " GB)")
      return(invisible(dest))
    }
    if (status == 0) {
      message("  checksum mismatch, restarting ", basename(dest))
      unlink(part)
    }
    Sys.sleep(60 * attempt)
  }
  stop("Could not download ", url)
}

# ---------------- Wang et al. (Zenodo) ----------------
wang_file_index <- function() {
  js <- jsonlite::fromJSON(sprintf("https://zenodo.org/api/records/%s", OZONE_WANG_ZENODO_RECORD),
                           simplifyVector = FALSE)
  idx <- data.frame(
    key = vapply(js$files, function(f) f$key, character(1)),
    md5 = vapply(js$files, function(f) sub("^md5:", "", f$checksum), character(1)),
    url = vapply(js$files, function(f) f$links$self, character(1)),
    stringsAsFactors = FALSE
  )
  idx$year <- as.integer(sub("\\.zip$", "", idx$key))
  idx[idx$year %in% OZONE_YEARS, ][order(idx$year[idx$year %in% OZONE_YEARS]), ]
}

# Two 2015 members (8 and 9 June 2015) pass the zip CRC check but contain only zero bytes,
# so they are not NetCDF files at all. This renames any such file to *.nc.badformat so
# that 05a treats the day as missing.
set_aside_non_netcdf <- function(year_dir) {
  files <- list.files(year_dir, pattern = "^ozone-[0-9]{8}\\.nc$", recursive = TRUE, full.names = TRUE)
  magic <- vapply(files, function(f) {
    con <- file(f, "rb"); on.exit(close(con))
    paste(as.character(readBin(con, "raw", 4)), collapse = "")
  }, character(1))
  ok <- startsWith(magic, "434446") | magic == "89484446"   # "CDF" classic or HDF5 (NetCDF-4)
  for (f in files[!ok]) {
    file.rename(f, paste0(f, ".badformat"))
    warning("Set aside ", basename(f), " because it is not a NetCDF file", call. = FALSE)
  }
  basename(files[!ok])
}

# Downloads one year's zip and unpacks it into ozone_wang/<year>/.
download_wang_year <- function(row) {
  dir.create(OZONE_WANG_DIR, recursive = TRUE, showWarnings = FALSE)
  zip_path <- file.path(OZONE_WANG_DIR, row$key)
  year_dir <- file.path(OZONE_WANG_DIR, row$year)
  done <- file.path(year_dir, ".unzipped")
  fetch_checked(row$url, zip_path, row$md5)
  if (!file.exists(done)) {
    message(format(Sys.time()), "  unzipping ", row$key)
    unlink(year_dir, recursive = TRUE)
    # R's internal unzip stopped part way through the 2017 zip and only warned, so use the
    # system unzip. The 2017.zip on Zenodo matches its published MD5 but holds three members
    # with bad CRCs (8, 16 and 17 September 2017). We set those days aside as *.nc.badcrc so
    # that 05a treats them as missing rather than trusting possibly damaged values.
    unzip_out <- suppressWarnings(system2("unzip", c("-oq", shQuote(zip_path), "-d", shQuote(year_dir)),
                                          stdout = TRUE, stderr = TRUE))
    bad_lines <- grep("bad CRC|invalid compressed data", unzip_out, value = TRUE)
    bad <- unique(regmatches(bad_lines, regexpr("ozone-[0-9]{8}\\.nc", bad_lines)))
    for (b in bad) {
      f <- list.files(year_dir, pattern = paste0("^", b, "$"), recursive = TRUE, full.names = TRUE)
      file.rename(f, paste0(f, ".badcrc"))
      warning("Set aside ", b, " from ", row$key, " because of a bad CRC", call. = FALSE)
    }
    bad <- c(bad, set_aside_non_netcdf(year_dir))
    n_days <- length(list.files(year_dir, pattern = "^ozone-[0-9]{8}\\.nc$", recursive = TRUE))
    expected <- if (row$year %% 4 == 0) 366 else 365
    if (n_days + length(bad) != expected) {
      stop("Unzipping ", row$key, " gave ", n_days, " daily files, expected ", expected)
    }
    file.create(done)
  }
  invisible(year_dir)
}

# ---------------- Liu et al. (Yale Dataverse) ----------------
liu_file_index <- function() {
  url <- sprintf("%s/api/datasets/:persistentId/?persistentId=%s", OZONE_LIU_DATAVERSE, OZONE_LIU_DOI)
  files <- jsonlite::fromJSON(url, simplifyVector = FALSE)$data$latestVersion$files
  idx <- data.frame(
    id = vapply(files, function(f) format(f$dataFile$id, scientific = FALSE), character(1)),
    filename = vapply(files, function(f) f$dataFile$filename, character(1)),
    md5 = vapply(files, function(f) if (is.null(f$dataFile$md5)) NA_character_ else f$dataFile$md5, character(1)),
    size = vapply(files, function(f) as.numeric(f$dataFile$filesize), numeric(1)),
    stringsAsFactors = FALSE
  )
  idx <- idx[grepl("^CONUS_O3_MDA8_p01_daily_[0-9]{6}\\.nc$", idx$filename), ]
  idx$ym <- sub(".*_([0-9]{6})\\.nc$", "\\1", idx$filename)
  idx$year <- as.integer(substr(idx$ym, 1, 4))
  idx <- idx[idx$year %in% OZONE_LIU_YEARS, ]
  idx[order(idx$ym), ]
}

download_liu_month <- function(row) {
  dir.create(OZONE_LIU_DIR, recursive = TRUE, showWarnings = FALSE)
  fetch_checked(sprintf("%s/api/access/datafile/%s", OZONE_LIU_DATAVERSE, row$id),
                file.path(OZONE_LIU_DIR, row$filename), row$md5, row$size)
}

# ---------------- command line ----------------
if (sys.nframe() == 0L) {
  which <- commandArgs(trailingOnly = TRUE)[1]
  if (identical(which, "wang")) {
    idx <- wang_file_index()
    message("Wang et al.: ", nrow(idx), " yearly zips")
    for (i in seq_len(nrow(idx))) download_wang_year(idx[i, ])
  } else if (identical(which, "liu")) {
    idx <- liu_file_index()
    message("Liu et al.: ", nrow(idx), " monthly files, ", round(sum(idx$size) / 1e9, 1), " GB")
    for (i in seq_len(nrow(idx))) download_liu_month(idx[i, ])
  } else {
    stop("Usage: Rscript R/download_ozone.R wang|liu")
  }
  message(format(Sys.time()), "  all files complete")
}
