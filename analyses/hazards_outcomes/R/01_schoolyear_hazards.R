# ============================================================
# 01_schoolyear_hazards.R -- re-count the main run's daily hazard indicators by school year.
#
# Input : the district-day file of the main run (fst), one row per district and day,
#         with 0/1 indicators for each hazard, each combination and each hazard count.
# Output: data/derived/district_schoolyear_hazards.fst (and .csv), one row per district and
#         school year, with days over the whole school year (1 July - 30 June) and days in
#         September-May ("_insession").
# The file has about 68 million rows, so it is read in steps of rows and only the columns
# needed are read. Checks at the end: every district-day is counted once, and summed over
# years the counts equal the main panel's calendar-year totals for every district.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
suppressPackageStartupMessages(library(fst))
log_file <- file.path(LOG_DIR, "01_schoolyear_hazards.log"); unlink(log_file)

stopifnot(file.exists(DAILY_FST))
meta <- fst::metadata_fst(DAILY_FST)
all_cols <- meta$columnNames
n_rows <- meta$nrOfRows
say("daily file: ", DAILY_FST, " (", format(n_rows, big.mark = ",", scientific = FALSE), " rows)", log = log_file)

# Columns to count: the five hazards, smoke > 5 ug/m3, every primary combination
# (pairs ... all five) and the primary hazard-count indicators.
combo_cols <- grep("^primary_.*__and__", all_cols, value = TRUE)
count_cols <- c(paste0("primary_exactly_", 0:5, "_hazards"), paste0("primary_atleast_", 2:5, "_hazards"),
                "any_primary_hazard")
use_cols <- c(unname(HAZARDS), "smoke_gt5", combo_cols, count_cols)
missing <- setdiff(use_cols, all_cols)
if (length(missing)) stop("columns not in the daily file: ", paste(missing, collapse = ", "))

# Short names: heat_smoke, heat_smoke_ozone, ..., exactly_1, atleast_2, any_hazard
short <- function(x) {
  x <- sub("^primary_", "", x)
  for (h in names(HAZARDS)) x <- gsub(HAZARDS[[h]], h, x, fixed = TRUE)
  x <- gsub("__and__", "_", x, fixed = TRUE)
  x <- sub("^(exactly|atleast)_(\\d)_hazards$", "\\1_\\2", x)
  x <- sub("^any_primary_hazard$", "any_hazard", x)
  x <- sub("^smoke_gt5$", "smoke_gt5", x)
  x
}
short_names <- setNames(short(use_cols), use_cols)
stopifnot(!anyDuplicated(short_names))

# Sets unknown hazards to 0 and works out the combination and count columns of those days again from the five hazards
fill_unknown <- function(d, hazards, combos) {
  i <- which(rowSums(is.na(d[, unname(hazards), with = FALSE])) > 0)
  if (length(i)) {
    m <- as.matrix(d[i, unname(hazards), with = FALSE]); m[is.na(m)] <- 0; n <- rowSums(m)
    for (h in colnames(m)) set(d, i, h, as.integer(m[, h]))
    for (v in combos) set(d, i, v, as.integer(rowSums(m[, strsplit(sub("^primary_", "", v), "__and__", fixed = TRUE)[[1]], drop = FALSE] == 0) == 0))
    for (k in 0:5) set(d, i, paste0("primary_exactly_", k, "_hazards"), as.integer(n == k))
    for (k in 2:5) set(d, i, paste0("primary_atleast_", k, "_hazards"), as.integer(n >= k))
    set(d, i, "any_primary_hazard", as.integer(n >= 1))
  }
  invisible(d)
}

CHUNK <- as.numeric(Sys.getenv("CHUNK_ROWS", "5e6"))
starts <- seq(1, n_rows, by = CHUNK)
parts <- vector("list", length(starts))
for (i in seq_along(starts)) {
  from <- starts[i]; to <- min(n_rows, from + CHUNK - 1)
  d <- fst::read_fst(DAILY_FST, columns = c("join_id", "state_fips", "date", use_cols),
                     from = from, to = to, as.data.table = TRUE)
  d[, date := as.IDate(date)]
  d[, `:=`(m = month(date), y = year(date))]
  d[, sy := fifelse(m >= 7L, y + 1L, y)]
  d[, ins := m >= 9L | m <= 5L]
  # The daily file marks a hazard as missing where its data are missing. Step 03 needs day types that add up to all days, so here
  # an unknown hazard counts as absent, and step 03 sets the affected districts to missing (heat without a PRISM baseline).
  n_na <- d[, sum(vapply(.SD, function(v) sum(is.na(v)), numeric(1))), .SDcols = use_cols]
  fill_unknown(d, HAZARDS, combo_cols)
  full <- d[, c(list(n_days = .N), lapply(.SD, function(v) sum(v, na.rm = TRUE))),
            by = .(join_id, state_fips, sy), .SDcols = use_cols]
  insn <- d[ins == TRUE, c(list(n_days = .N), lapply(.SD, function(v) sum(v, na.rm = TRUE))),
            by = .(join_id, state_fips, sy), .SDcols = use_cols]
  setnames(insn, c("n_days", use_cols), paste0(c("n_days", use_cols), "_insession"))
  parts[[i]] <- merge(full, insn, by = c("join_id", "state_fips", "sy"), all.x = TRUE)
  say(sprintf("chunk %d/%d rows %s-%s, NA values %s", i, length(starts),
              format(from, big.mark = ",", scientific = FALSE), format(to, big.mark = ",", scientific = FALSE), n_na), log = log_file)
  rm(d, full, insn); gc(verbose = FALSE)
}
sy <- rbindlist(parts, use.names = TRUE)
# a district-school year can straddle two steps: sum the pieces
val_cols <- setdiff(names(sy), c("join_id", "state_fips", "sy"))
for (v in val_cols) set(sy, which(is.na(sy[[v]])), v, 0)
sy <- sy[, lapply(.SD, sum), by = .(join_id, state_fips, sy), .SDcols = val_cols]

# ---- checks ----
stopifnot(sum(sy$n_days) == n_rows)
say("check 1: every district-day counted once (", format(sum(sy$n_days), big.mark = ","), ")", log = log_file)
if (Sys.getenv("SKIP_CAL_CHECK") != "1") {
panel <- fst::read_fst(PANEL_FST, columns = c("join_id", "year", "days_heat_eh_paper", "days_smoke_gt0",
                         "days_ozone_ge140_ugm3", "days_tc_storm_or_hurricane", "days_wildfire_burn_any"),
                       as.data.table = TRUE)
cal <- panel[, .(heat = sum(days_heat_eh_paper, na.rm = TRUE), smoke = sum(days_smoke_gt0, na.rm = TRUE),
                 ozone = sum(days_ozone_ge140_ugm3, na.rm = TRUE), storm = sum(days_tc_storm_or_hurricane),
                 burn = sum(days_wildfire_burn_any)), by = join_id]
mine <- sy[, .(heat = sum(heat_eh_paper), smoke = sum(smoke_gt0), ozone = sum(ozone_ge140_ugm3),
               storm = sum(tc_storm_or_hurricane), burn = sum(wildfire_burn_any)), by = join_id]
cmp <- merge(cal, mine, by = "join_id", suffixes = c("_cal", "_sy"))
for (h in names(HAZARDS)) {
  bad <- cmp[abs(get(paste0(h, "_cal")) - get(paste0(h, "_sy"))) > 0.5]
  say(sprintf("check 2: %s days, districts whose school-year total differs from the calendar total: %d",
              h, nrow(bad)), log = log_file)
  # heat: the main panel sets heat to NA where there is no PRISM baseline, and the daily file
  # codes those days 0, so both totals are 0 there and still agree.
  stopifnot(nrow(bad) == 0)
}
}

setnames(sy, "join_id", "leaid")
old <- c(use_cols, paste0(use_cols, "_insession"))
new <- c(paste0("days_", short_names[use_cols]), paste0("days_", short_names[use_cols], "_insession"))
setnames(sy, old, new)
setorder(sy, leaid, sy)
fst::write_fst(sy, file.path(DERIVED_DIR, "district_schoolyear_hazards.fst"), compress = 75)
fwrite(sy, file.path(DERIVED_DIR, "district_schoolyear_hazards.csv"))
say("wrote ", nrow(sy), " district-school years, ", ncol(sy), " columns", log = log_file)
