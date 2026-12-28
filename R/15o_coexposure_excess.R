# 15o: absolute co-exposure burden
#
# For every district-year, observed days with 2+ and 3+ hazards and the days expected if each hazard
# fell independently on random days within each month (the within-month Poisson-binomial expectation
# of R/15f), over the calendar year and over September-May (January-May and September-December).
# Excess = observed - expected. Summaries:
#   coexposure_excess_means.csv       mean observed, expected and excess per district-year, by window
#   coexposure_excess_top_districts.csv  districts ranked by their 2010-2023 mean observed 2+ days:
#                                     means for all districts and for the top 10% and top 5%, with
#                                     the share of top districts in each Census region and state
#   coexposure_excess_district.csv    district means (hazard counts only)
#   share_3plus_2012.csv              share of districts with at least one 3+ hazard day, by year
#
# Run from the repository root:  Rscript R/15o_coexposure_excess.R

source(here::here("R", "00_config.R"))
source(here::here("R", "coexposure_helpers.R"))
suppressPackageStartupMessages({ library(data.table); library(fst) })
setDTthreads(4)
out_dir <- file.path(OUTPUT_DIR, "revision", "seasonal_coexposure")
std_join_id <- function(x) { x <- gsub("[^0-9]", "", as.character(x)); ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x) }
CONUS_FIPS <- c("01","04","05","06","08","09","10","11","12","13","16","17","18","19","20","21","22","23","24","25",
                "26","27","28","29","30","31","32","33","34","35","36","37","38","39","40","41","42","44","45","46",
                "47","48","49","50","51","53","54","55","56")
day_cols <- c("heat_eh_paper", "ozone_ge140_ugm3", "smoke_gt0", "tc_storm_or_hurricane", "wildfire_burn_any")
H <- length(day_cols)
region_of <- function(st) fcase(st %in% c("09","23","25","33","34","36","42","44","50"), "Northeast",
                                st %in% c("17","18","19","20","26","27","29","31","38","39","46","55"), "Midwest",
                                st %in% c("01","05","10","11","12","13","21","22","24","28","37","40","45","47","48","51","54"), "South",
                                default = "West")

pan <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
                              columns = c("join_id", "year", "days_heat_eh_paper", "primary_days_atleast_3_hazards")))
pan[, join_id := std_join_id(join_id)]
pan <- pan[year %in% ANALYSIS_YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS & !is.na(days_heat_eh_paper)]
s3 <- pan[, .(districts = .N, share_any_3plus = mean(primary_days_atleast_3_hazards > 0)), by = year][order(year)]
fwrite(s3, file.path(out_dir, "share_3plus_by_year.csv"))
keys <- pan[, paste(join_id, year)]

dd <- as.data.table(read_fst(file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst"),
                             columns = c("join_id", "date", "year", day_cols)))
dd[, join_id := std_join_id(join_id)]
dd <- dd[paste(join_id, year) %in% keys]
fill_flags_checked(dd, unname(day_cols), heat_known = keys)  # stops if a missing value would be counted as no hazard
dd[, m := month(as.IDate(date))]
dd[, n_haz := Reduce(`+`, .SD), .SDcols = day_cols]

pb <- function(g) {
  pm <- lapply(day_cols, function(cc) g[[cc]] / g$n_days); q <- lapply(pm, function(p) 1 - p)
  prodq <- function(skip = integer()) Reduce(`*`, q[setdiff(seq_len(H), skip)])
  p0 <- prodq(); p1 <- Reduce(`+`, lapply(seq_len(H), function(k) pm[[k]] * prodq(k)))
  p2 <- Reduce(`+`, lapply(combn(H, 2, simplify = FALSE), function(i) pm[[i[1]]] * pm[[i[2]]] * prodq(i)))
  list(e2 = g$n_days * (1 - p0 - p1), e3 = g$n_days * (1 - p0 - p1 - p2))
}
res <- rbindlist(lapply(c(calendar = "calendar", sep_may = "sep_may"), function(w) {
  x <- if (w == "calendar") dd else dd[!m %in% 6:8]
  mm <- x[, c(list(n_days = .N, o2 = sum(n_haz >= 2L), o3 = sum(n_haz >= 3L)), lapply(.SD, sum)), by = .(join_id, year, m), .SDcols = day_cols]
  e <- pb(mm); mm[, `:=`(e2 = e$e2, e3 = e$e3)]
  mm[, .(obs_2plus = sum(o2), exp_2plus = sum(e2), obs_3plus = sum(o3), exp_3plus = sum(e3)), by = .(join_id, year)][, window := w]
}))
rm(dd); gc()
res[, `:=`(excess_2plus = obs_2plus - exp_2plus, excess_3plus = obs_3plus - exp_3plus)]
means <- res[, .(district_years = .N, obs_2plus = mean(obs_2plus), exp_2plus = mean(exp_2plus), excess_2plus = mean(excess_2plus),
                 obs_3plus = mean(obs_3plus), exp_3plus = mean(exp_3plus), excess_3plus = mean(excess_3plus)), by = window]
means[, `:=`(ratio_2plus = obs_2plus / exp_2plus, ratio_3plus = obs_3plus / exp_3plus)]
fwrite(means, file.path(out_dir, "coexposure_excess_means.csv"))

dm <- res[, .(years = .N, obs_2plus = mean(obs_2plus), exp_2plus = mean(exp_2plus), excess_2plus = mean(excess_2plus)), by = .(join_id, window)]
dm[, st := substr(join_id, 1, 2)][, region := region_of(st)]
fwrite(dm[, .(join_id, window, years, obs_2plus, exp_2plus, excess_2plus)], file.path(out_dir, "coexposure_excess_district.csv"))
top <- rbindlist(lapply(c("calendar", "sep_may"), function(w) {
  x <- dm[window == w][order(-obs_2plus)]
  rbindlist(lapply(c(all = 1, top10 = 0.10, top5 = 0.05), function(p) {
    y <- x[seq_len(ceiling(p * nrow(x)))]
    reg <- y[, .N, by = region][, share := N / sum(N)]
    sts <- y[, .N, by = st][order(-N)][1:5]
    data.table(window = w, group = names(which(c(all = 1, top10 = 0.10, top5 = 0.05) == p))[1], districts = nrow(y),
               min_obs_2plus = min(y$obs_2plus), obs_2plus = mean(y$obs_2plus), exp_2plus = mean(y$exp_2plus),
               excess_2plus = mean(y$excess_2plus), ratio_2plus = mean(y$obs_2plus) / mean(y$exp_2plus),
               share_west = reg[region == "West", sum(share)], share_south = reg[region == "South", sum(share)],
               share_midwest = reg[region == "Midwest", sum(share)], share_northeast = reg[region == "Northeast", sum(share)],
               top_states = paste(sprintf("%s (%d)", sts$st, sts$N), collapse = ", "))
  }))
}))
fwrite(top, file.path(out_dir, "coexposure_excess_top_districts.csv"))
print(means); print(top); print(s3)
