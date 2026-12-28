# Build app/data/validation.rds: how the pollution datasets compare with each other and with
# EPA's regulatory data (design values, nonattainment areas and exceptional events)
#
# Reads the tables written by
#   R/15v_product_validation.R        data/derived/validation/pm25_*, no2_*
#   R/15w_naaqs_design_values.R       data/derived/validation/naaqs/
#   R/15x_exceptional_events_smoke.R  data/derived/validation/exceptional_events/
#
# NACR is limited to research use and the Anenberg NO2 files carry no stated licence, so this
# script drops every row that involves either product. The site shows national summaries only.
#
# Run from the repository root:  Rscript R/22_build_validation_app_data.R

suppressPackageStartupMessages(library(data.table))

VAL <- Sys.getenv("VALIDATION_DIR", file.path("data", "derived", "validation"))
APP_DIR <- file.path("app", "data")
rd <- function(...) {
  p <- file.path(VAL, ...)
  if (!file.exists(p)) stop("Missing ", p, ". Run R/15v, R/15w and R/15x first.")
  fread(p, keepLeadingZeros = TRUE)
}

DROP <- c("nacr", "anenberg")
keep <- function(d, cols = intersect(c("product", "a", "b"), names(d))) {
  for (cc in cols) d <- d[!get(cc) %in% DROP]
  d
}

# EPA's rounding rules for comparing a value with a standard (same as R/15w)
RND <- list(pm25_daily = function(x) floor(x + 0.5), no2_daily = function(x) floor(x + 0.5),
            o3 = function(x) floor(x + 1e-9), pm25_annual = function(x) floor(x * 10 + 0.5 + 1e-9) / 10,
            no2_annual = function(x) floor(x + 0.5))
LIMITS <- data.table(std = c("pm25_daily", "o3", "o3", "pm25_annual", "pm25_annual", "pm25_annual"),
                     limit = c(35, 75, 70, 15, 12, 9))

check_cols <- c("std", "limit", "product", "place", "n", "mean_product", "mean_epa", "r", "bias", "rmse",
                "n_epa_over", "n_product_over", "n_both", "sensitivity", "specificity", "ppv", "kappa")
site <- keep(rbind(rd("naaqs", "site_check_daily.csv"), rd("naaqs", "site_check_annual.csv"), fill = TRUE))
site <- site[scope == "all" & sample == "own years", ..check_cols]
county <- keep(rbind(rd("naaqs", "county_check_daily.csv"), rd("naaqs", "county_check_annual.csv"), fill = TRUE))
county <- county[scope == "all", ..check_cols]

# County agreement classes, following Acker et al. (2026): both above the standard, both at or
# below it, the dataset above while EPA is not, and EPA above while the dataset is not.
# The dataset's county value is its highest district in the county, by district mean or highest cell.
cp <- keep(rbind(rd("naaqs", "county_pairs_daily.csv"), rd("naaqs", "county_pairs_annual.csv"), fill = TRUE))
cp <- cp[std %in% LIMITS$std]
county_class <- rbindlist(lapply(seq_len(nrow(LIMITS)), function(i) {
  s <- LIMITS$std[i]; l <- LIMITS$limit[i]
  cp[std == s, {
    a <- RND[[s]](v) > l; b <- dv > l
    .(limit = l, n = .N, both_above = sum(a & b), both_below = sum(!a & !b),
      product_only = sum(a & !b), epa_only = sum(!a & b))
  }, by = .(std, product, place)]
}))
county_pairs <- cp[, .(std, product, place, county, year, dv, v = round(v, 2))]

# Nonattainment areas: how well each value separates districts inside them from the rest
na_cols <- c("standard", "limit", "product", "place", "districts", "n_nonattainment", "auc",
             "share_nonattainment_over", "share_attainment_over")
nonatt <- keep(rbind(rd("naaqs", "nonattainment_daily.csv"), rd("naaqs", "nonattainment_annual.csv"), fill = TRUE))
nonatt <- nonatt[level == "all years" & sample == "all districts", ..na_cols]
designation <- keep(rd("nonattainment_vs_products_at_designation.csv"))[naa_rule == "naa_any"]

# Datasets against each other, 2010-2016 (the years SEDAC covers)
pm_pairs <- keep(rd("pm25_agreement_district_year.csv"))[scope == "all", .(a, b, n, r, rmse, bias)]
pm_days  <- keep(rd("pm25_agreement_exceedance_days.csv"))[scope == "all", .(a, b, cut, kappa, sensitivity, ppv)]
pm_monitor <- keep(rd("pm25_monitor_check_daily_2010_2016.csv"))
no2_monitor <- keep(rd("no2_monitor_check.csv"))[sample == "own years"]
no2_pairs <- keep(rd("no2_agreement_district_year.csv"))[scope == "all"]

# Exceptional events and wildfire smoke
ev_a <- rd("exceptional_events", "a_flagged_days_vs_smoke.csv")
ev_a <- ev_a[group %in% c("wildfire code (any)", "prescribed fire code", "no event flag")]
ev_b <- rd("exceptional_events", "b_high_days_flag_vs_smoke.csv")[scope == "all"]
ev_d <- rd("exceptional_events", "d_epa_concurred_summary.csv")

stopifnot(!any(unlist(lapply(list(site, county, county_class, county_pairs, nonatt, designation, pm_monitor, no2_monitor),
                             function(d) d$product)) %in% DROP),
          !any(c(pm_pairs$a, pm_pairs$b, pm_days$a, pm_days$b, no2_pairs$a, no2_pairs$b) %in% DROP))

out <- list(site = site, county = county, county_class = county_class, county_pairs = county_pairs,
            nonattainment = nonatt, designation = designation,
            pm_pairs = pm_pairs, pm_days = pm_days, pm_monitor = pm_monitor,
            no2_monitor = no2_monitor, no2_pairs = no2_pairs,
            events_flagged = ev_a, events_high = ev_b, events_concurred = ev_d)
dir.create(APP_DIR, showWarnings = FALSE, recursive = TRUE)
saveRDS(out, file.path(APP_DIR, "validation.rds"))
cat("Wrote", file.path(APP_DIR, "validation.rds"), "\n")
