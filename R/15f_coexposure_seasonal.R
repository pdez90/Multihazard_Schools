# ============================================================
# 15f_coexposure_seasonal.R
# Do hazards co-occur more often than chance once shared seasonality is removed?
#
# Compares observed days with 2+ and 3+ hazards with three expectations:
#   (a) annual independence (as in R/15 section D): each hazard falls on random days of the
#       district-year, with probability days_h / days in the year.
#   (b) within-month independence: each hazard falls on random days of the district-month,
#       with probability days_h / days in that month. Shared seasonality cancels out, so any
#       excess left reflects hazards that fall on the same days within a month.
#   (c) within-month circular shifts: each hazard's daily series is rotated by a random
#       offset within each district-month, independently for each hazard and district. This keeps
#       each hazard's monthly count and most of its runs of consecutive days. It splits a run that
#       the rotation carries past the end of the month, and it cuts runs that cross from one month
#       to the next. It also moves neighbouring districts independently, so it does not keep the
#       regional pattern of hazards, and the spread across replicates is narrower than it would be
#       if whole regions moved together. In expectation (c) equals (b), because a uniform random
#       shift makes each day equally likely to carry the hazard, so (c) mainly checks (b). The
#       permutation p values compare with this null only.
#
# Uses the main hazard set and analysis window of R/00_config.R and the district-years with
# heat data, as R/15 section D does.
#
# Outputs, in output/revision/seasonal_coexposure/:
#   seasonal_obs_vs_expected.csv        national and by-year ratios under (a), (b) and (c)
#   seasonal_obs_vs_expected_region.csv the same by Census region (all years)
#   seasonal_obs_vs_expected_pairs.csv  pair ratios under (a) and (b)
#   seasonal_shift_replicates.csv       national counts in each shift replicate
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "coexposure_helpers.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
})
setDTthreads(4)

N_REPS <- as.integer(Sys.getenv("SEASONAL_REPS", "50"))
set.seed(20261216)
out_dir <- file.path(OUTPUT_DIR, "revision", "seasonal_coexposure")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}
CONUS_FIPS <- c("01","04","05","06","08","09","10","11","12","13","16","17","18","19","20","21","22","23","24","25",
                "26","27","28","29","30","31","32","33","34","35","36","37","38","39","40","41","42","44","45","46",
                "47","48","49","50","51","53","54","55","56")
region_of <- function(st) {
  fifelse(st %in% c("09","23","25","33","44","50","34","36","42"), "Northeast",
  fifelse(st %in% c("17","18","26","39","55","19","20","27","29","31","38","46"), "Midwest",
  fifelse(st %in% c("10","11","12","13","24","37","45","51","54","01","21","28","47","05","22","40","48"), "South",
  fifelse(st %in% c("04","08","16","30","32","35","49","56","06","41","53"), "West", NA_character_))))
}

day_cols <- c(heat = "heat_eh_paper", ozone = "ozone_ge140_ugm3", smoke = "smoke_gt0",
              tc = "tc_storm_or_hurricane", burn = "wildfire_burn_any")
H <- length(day_cols)

# ---------------- District-years with heat data (as in R/15 section D) ----------------
pan <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
                              columns = c("join_id", "year", "days_heat_eh_paper")))
pan[, join_id := std_join_id(join_id)]
keep <- pan[year %in% ANALYSIS_YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS & !is.na(days_heat_eh_paper), paste(join_id, year)]
rm(pan); gc()

# ---------------- Daily hazard indicators ----------------
dd <- as.data.table(read_fst(file.path(COEXP_DIR, sprintf("district_day_%d_%d_hazards_coexposures.fst", 2010, 2023)),
                             columns = c("join_id", "date", "year", unname(day_cols))))
dd[, join_id := std_join_id(join_id)]
dd <- dd[year %in% ANALYSIS_YEARS]
dd <- dd[paste(join_id, year) %in% keep]
fill_flags_checked(dd, unname(day_cols), heat_known = keep)  # stops if a missing value would be counted as no hazard
dd[, date := as.IDate(date)]
dd[, month := month(date)]
setkey(dd, join_id, date)
dd[, region := region_of(substr(join_id, 1, 2))]
dd[, n_haz := Reduce(`+`, .SD), .SDcols = unname(day_cols)]
message("District-days: ", format(nrow(dd), big.mark = ","), ", district-years: ", length(keep))
gc()

# ---------------- Poisson-binomial expectation for a group ----------------
pb_expect <- function(g) {
  pm <- lapply(day_cols, function(cc) g[[cc]] / g$n_days)
  q <- lapply(pm, function(p) 1 - p)
  prodq <- function(skip = integer()) Reduce(`*`, q[setdiff(seq_len(H), skip)], accumulate = FALSE)
  p0 <- prodq()
  p1 <- Reduce(`+`, lapply(seq_len(H), function(k) pm[[k]] * prodq(k)))
  pairs <- combn(H, 2, simplify = FALSE)
  p2 <- Reduce(`+`, lapply(pairs, function(i) pm[[i[1]]] * pm[[i[2]]] * prodq(i)))
  out <- data.table(exp_2plus = g$n_days * (1 - p0 - p1), exp_3plus = g$n_days * (1 - p0 - p1 - p2))
  for (i in pairs) out[, (paste0("exp_pair_", names(day_cols)[i[1]], "_", names(day_cols)[i[2]])) := g$n_days * pm[[i[1]]] * pm[[i[2]]]]
  out
}
pair_names <- sapply(combn(H, 2, simplify = FALSE), function(i) paste0(names(day_cols)[i[1]], "_", names(day_cols)[i[2]]))
for (k in seq_along(pair_names)) {
  i <- combn(H, 2, simplify = FALSE)[[k]]
  dd[, (paste0("pair_", pair_names[k])) := as.integer(get(day_cols[[i[1]]]) == 1L & get(day_cols[[i[2]]]) == 1L)]
}
agg_cols <- c(unname(day_cols), paste0("pair_", pair_names))

# (a) annual independence
dy <- dd[, c(list(n_days = .N, obs_2plus = sum(n_haz >= 2L), obs_3plus = sum(n_haz >= 3L)), lapply(.SD, sum)),
         by = .(join_id, year, region), .SDcols = agg_cols]
dy <- cbind(dy, pb_expect(dy))
# (b) within-month independence, summed to the district-year
dm <- dd[, c(list(n_days = .N), lapply(.SD, sum)), by = .(join_id, year, month), .SDcols = unname(day_cols)]
dm <- cbind(dm[, .(join_id, year)], pb_expect(dm))
dmy <- dm[, lapply(.SD, sum), by = .(join_id, year), .SDcols = setdiff(names(dm), c("join_id", "year"))]
setnames(dmy, setdiff(names(dmy), c("join_id", "year")), paste0(setdiff(names(dmy), c("join_id", "year")), "_month"))
dy <- merge(dy, dmy, by = c("join_id", "year"))
rm(dm, dmy); gc()

# ---------------- (c) within-month circular shifts ----------------
dd[, grp := .GRP, by = .(join_id, year, month)]
dd[, `:=`(pos = seq_len(.N) - 1L, len = .N), by = grp]
dd[, start := .I[1L], by = grp]
yr_idx <- dd$year - min(ANALYSIS_YEARS) + 1L
n_years <- length(ANALYSIS_YEARS)
n_grp <- max(dd$grp)
glen <- dd[, .N, by = grp][order(grp), N]
X <- lapply(day_cols, function(cc) dd[[cc]])
pos <- dd$pos; len <- dd$len; start <- dd$start; grp <- dd$grp
dd[, c("pos", "len", "start") := NULL]
gc()
reps <- vector("list", N_REPS)
for (r in seq_len(N_REPS)) {
  n_shift <- integer(length(pos))
  for (h in seq_len(H)) {
    off <- floor(runif(n_grp) * glen)                     # offset for each district-month, uniform on 0..len-1
    src <- start + (pos - off[grp]) %% len               # day the shifted value comes from
    n_shift <- n_shift + X[[h]][src]
  }
  reps[[r]] <- data.table(rep = r, year = ANALYSIS_YEARS,
                          shift_2plus = tabulate(yr_idx[n_shift >= 2L], n_years),
                          shift_3plus = tabulate(yr_idx[n_shift >= 3L], n_years))
  if (r %% 10 == 0) { message("shift replicate ", r, " of ", N_REPS); gc() }
}
reps <- rbindlist(reps)
fwrite(reps, file.path(out_dir, "seasonal_shift_replicates.csv"))
rm(X, pos, len, start, grp, yr_idx); gc()

# ---------------- Summaries ----------------
summ <- function(d) {
  d[, .(district_years = .N, obs_2plus = mean(obs_2plus), obs_3plus = mean(obs_3plus),
        exp_2plus_annual = mean(exp_2plus), exp_3plus_annual = mean(exp_3plus),
        exp_2plus_month = mean(exp_2plus_month), exp_3plus_month = mean(exp_3plus_month))]
}
by_year <- dy[, summ(.SD), by = year][order(year)]
nat <- cbind(year = NA_integer_, summ(dy))
res <- rbind(cbind(scope = paste("CONUS", WINDOW_LABEL), nat), cbind(scope = "CONUS", by_year))
# shift expectation: mean over replicates of the per-district-year count
ny <- dy[, .N, by = year]
rep_year <- merge(reps, ny, by = "year")[, `:=`(s2 = shift_2plus / N, s3 = shift_3plus / N)]
rep_all <- reps[, .(s2 = sum(shift_2plus) / nrow(dy), s3 = sum(shift_3plus) / nrow(dy)), by = rep]
shift_year <- rep_year[, .(exp_2plus_shift = mean(s2), exp_3plus_shift = mean(s3), sd_2plus_shift = sd(s2), sd_3plus_shift = sd(s3)), by = year]
shift_all <- rep_all[, .(year = NA_integer_, exp_2plus_shift = mean(s2), exp_3plus_shift = mean(s3), sd_2plus_shift = sd(s2), sd_3plus_shift = sd(s3))]
res <- merge(res, rbind(shift_all, shift_year), by = "year", all.x = TRUE, sort = FALSE)
res[, `:=`(ratio_2plus_annual = obs_2plus / exp_2plus_annual, ratio_3plus_annual = obs_3plus / exp_3plus_annual,
           ratio_2plus_month = obs_2plus / exp_2plus_month, ratio_3plus_month = obs_3plus / exp_3plus_month,
           ratio_2plus_shift = obs_2plus / exp_2plus_shift, ratio_3plus_shift = obs_3plus / exp_3plus_shift)]
# share of shift replicates with at least as many 2+ days as observed (one-sided permutation p)
obs_all <- sum(dy$obs_2plus); obs_all3 <- sum(dy$obs_3plus)
res[is.na(year), `:=`(perm_p_2plus = (1 + sum(reps[, sum(shift_2plus), by = rep]$V1 >= obs_all)) / (N_REPS + 1),
                      perm_p_3plus = (1 + sum(reps[, sum(shift_3plus), by = rep]$V1 >= obs_all3)) / (N_REPS + 1),
                      shift_replicates = N_REPS)]
setcolorder(res, c("scope", "year"))
fwrite(res[order(!is.na(year), year)], file.path(out_dir, "seasonal_obs_vs_expected.csv"))

reg <- dy[!is.na(region), summ(.SD), by = region]
reg[, `:=`(ratio_2plus_annual = obs_2plus / exp_2plus_annual, ratio_3plus_annual = obs_3plus / exp_3plus_annual,
           ratio_2plus_month = obs_2plus / exp_2plus_month, ratio_3plus_month = obs_3plus / exp_3plus_month)]
fwrite(reg, file.path(out_dir, "seasonal_obs_vs_expected_region.csv"))

pr <- rbindlist(lapply(pair_names, function(p) data.table(
  pair = gsub("_", " + ", p), observed_days = mean(dy[[paste0("pair_", p)]]),
  expected_annual = mean(dy[[paste0("exp_pair_", p)]]), expected_month = mean(dy[[paste0("exp_pair_", p, "_month")]]))))
pr[, `:=`(ratio_annual = observed_days / expected_annual, ratio_month = observed_days / expected_month)]
fwrite(pr, file.path(out_dir, "seasonal_obs_vs_expected_pairs.csv"))

options(width = 200)
print(res[, .(scope, year, obs_2plus, ratio_2plus_annual, ratio_2plus_month, ratio_2plus_shift, ratio_3plus_annual, ratio_3plus_month, ratio_3plus_shift)], digits = 3)
print(pr, digits = 3)
message("15f_coexposure_seasonal.R done. Outputs in ", out_dir)
