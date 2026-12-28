# ============================================================
# 15c_smoke_metrics_casey.R
# Supplementary analysis: five long-term wildfire smoke PM2.5 metrics from Casey et al.
# (2024), PNAS 121(8), e2306729121, for every district-year 2010-2023 (built by
# R/03b_smoke_metrics.R). For each metric this script fits the main models of the paper:
#   - national mean by year, and Spearman correlations among the metrics
#   - trend: metric ~ year | district, SE clustered by state (as Table S4, step 11)
#   - race: metric ~ race shares + log(pop density) | state-year, SE clustered by state (step 12, main spec)
#   - race x year: metric ~ race shares * year | state (step 12, gap trends)
#   - race by census region and NCES place type: + log(pop density + 1) | state-year (step 12)
#   - finance: outcome ~ metric + log pop density + urbanicity | state + year, 2020 dollars,
#     2010-2020 (step 14)
# Benjamini-Hochberg q-values are computed within each family, where a family is one model
# type (trend, race, race x year, stratified race, finance) across the five metrics and all
# of that model type's terms.
# Days with smoke PM2.5 above 0 (metric 2) is the paper's main smoke measure, so its rows
# should match the main results. The script prints that check.
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
  library(ggplot2)
})

# Helpers, copied from step 11
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

state_from_join_id <- function(join_id) {
  lookup <- c(
    "01"="AL","02"="AK","04"="AZ","05"="AR","06"="CA","08"="CO","09"="CT","10"="DE","11"="DC","12"="FL",
    "13"="GA","15"="HI","16"="ID","17"="IL","18"="IN","19"="IA","20"="KS","21"="KY","22"="LA","23"="ME",
    "24"="MD","25"="MA","26"="MI","27"="MN","28"="MS","29"="MO","30"="MT","31"="NE","32"="NV","33"="NH",
    "34"="NJ","35"="NM","36"="NY","37"="NC","38"="ND","39"="OH","40"="OK","41"="OR","42"="PA","44"="RI",
    "45"="SC","46"="SD","47"="TN","48"="TX","49"="UT","50"="VT","51"="VA","53"="WA","54"="WV","55"="WI","56"="WY",
    "72"="PR"
  )
  unname(lookup[substr(std_join_id(join_id), 1, 2)])
}

region_from_state <- function(st) {
  st <- toupper(as.character(st))
  northeast <- c("CT","ME","MA","NH","RI","VT","NJ","NY","PA")
  midwest   <- c("IL","IN","MI","OH","WI","IA","KS","MN","MO","NE","ND","SD")
  south     <- c("DE","DC","FL","GA","MD","NC","SC","VA","WV","AL","KY","MS","TN","AR","LA","OK","TX")
  west      <- c("AZ","CO","ID","MT","NV","NM","UT","WY","CA","OR","WA")
  fifelse(
    st %in% northeast, "Northeast",
    fifelse(st %in% midwest, "Midwest",
            fifelse(st %in% south, "South",
                    fifelse(st %in% west, "West", NA_character_)))
  )
}


rev_dir <- file.path(OUTPUT_DIR, "revision", "smoke_metrics_casey2024")
dir.create(rev_dir, recursive = TRUE, showWarnings = FALSE)
panel_f <- file.path(DERIVED_DIR, "coexposure_outputs_liu", "final_analytic_panel",
                     "district_year_final_analytic_panel_directory_dcd.fst")
metrics_f <- file.path(DERIVED_DIR, "district_year_smoke_metrics_casey2024.fst")
require_input(metrics_f, "Run R/03b_smoke_metrics.R first.")

METRICS <- c(
  weeks_smoke_gt5 = "Weeks with mean smoke PM2.5 > 5 ug/m3",
  days_smoke_gt0 = "Days with smoke PM2.5 > 0",
  peak_week_smoke_mean = "Peak-week mean smoke PM2.5 (ug/m3)",
  n_smoke_waves = "Smoke waves (2+ consecutive days > 15 ug/m3)",
  mean_smoke_pm = "Annual mean smoke PM2.5 (ug/m3)"
)
RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")
RACE_LAB <- c(race_hispanic = "Hispanic", race_black = "Black", race_asian = "Asian",
              race_aian = "American Indian and Alaska Native")
FIN <- c(rev_total_pp = "Total revenue per pupil", rev_local_pp = "Local revenue per pupil",
         rev_local_prop_tax_pp = "Local property tax revenue per pupil", rev_state_pp = "State revenue per pupil",
         rev_fed_pp = "Federal revenue per pupil", outlay_capital_total_pp = "Capital outlay per pupil")

# ---------------- Panel, built as in steps 12 and 14 ----------------
dt <- as.data.table(read_fst(panel_f))
setnames(dt, names(dt), tolower(names(dt)))
dt[, join_id := std_join_id(join_id)]
dt[, year := as.integer(year)]
dt[, state_fips := substr(join_id, 1, 2)]
dt[, state := state_from_join_id(join_id)]
dt <- dt[!is.na(join_id) & year %in% MAIN_YEARS & !(state_fips %in% c("02", "15", "72")) & !(state %in% c("AK", "HI", "PR"))]
m <- as.data.table(read_fst(metrics_f))
m[, join_id := std_join_id(join_id)]
dt[, days_smoke_gt0_panel := days_smoke_gt0]
drop <- intersect(c("weeks_smoke_gt5", "peak_week_smoke_mean", "n_smoke_waves", "mean_smoke_pm"), names(dt))
if (length(drop)) dt[, (drop) := NULL]
dt <- merge(dt, m[, .(join_id, year, weeks_smoke_gt5, peak_week_smoke_mean, n_smoke_waves, mean_smoke_pm,
                      days_smoke_gt0_casey = days_smoke_gt0)], by = c("join_id", "year"), all.x = TRUE)
cat("Check: days_smoke_gt0 in the panel equals the R/03b count for",
    round(100 * dt[, mean(days_smoke_gt0_panel == days_smoke_gt0_casey, na.rm = TRUE)], 2), "% of district-years\n")
dt[, days_smoke_gt0 := days_smoke_gt0_panel]

dt[, region := factor(region_from_state(state), levels = c("Northeast", "Midwest", "South", "West"))]
dt[, state_year := paste0(state, "_", year)]
dt[, year_centered := year - min(MAIN_YEARS)]
std_n <- function(x) {
  y <- tolower(trimws(as.character(x)))
  factor(fcase(grepl("city", y), "City", grepl("suburb", y), "Suburb", grepl("town", y), "Town", grepl("rural", y), "Rural"),
         levels = c("City", "Suburb", "Town", "Rural"))
}
nces_col <- intersect(c("nces_urbanicity_4cat", "nces_locale_group4", "nces_urbanicity", "locale_4cat"), names(dt))[1]
dt[, nces_urbanicity := std_n(get(nces_col))]
dt[, nces_urbanicity_4cat := as.character(nces_urbanicity)]
for (r in c("hispanic", "black", "asian", "aian")) {
  v <- as.numeric(dt[[paste0("pct_", r)]])
  if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
  dt[, (paste0("race_", r)) := v]
}
dt[, log_pop_density := as.numeric(log_pop_density)]
dt[, log_pop_density_plus1 := log_pop_density]
for (v in intersect(names(FIN), names(dt))) {
  dt[, (v) := as.numeric(get(v))]
  if (FINANCE_DOLLARS == "2020") dt[, (v) := get(v) * to_2020_factor(year)]
}

tidy <- function(mod, keep, family, metric, extra = list()) {
  if (is.null(mod)) return(NULL)
  ct <- as.data.table(coeftable(mod), keep.rownames = "term")
  setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct <- ct[term %in% keep]
  if (!nrow(ct)) return(NULL)
  ct[, `:=`(family = family, metric = metric, metric_label = METRICS[[metric]], n_obs = nobs(mod))]
  for (k in names(extra)) ct[, (k) := extra[[k]]]
  ct[]
}
fit <- function(f, d, cl = NAT_CL) tryCatch(feols(f, data = d, cluster = cl, warn = FALSE, notes = FALSE), error = model_failed)

# ---------------- National series and correlations ----------------
series <- melt(dt[, lapply(.SD, mean, na.rm = TRUE), by = year, .SDcols = names(METRICS)],
               id.vars = "year", variable.name = "metric", value.name = "national_mean")
series[, metric_label := METRICS[as.character(metric)]]
setorder(series, metric, year)
fwrite(series, file.path(rev_dir, "Table_SI_smoke_metrics_national_by_year.csv"))
cm <- cor(dt[, names(METRICS), with = FALSE], method = "spearman", use = "pairwise.complete.obs")
cm_dt <- as.data.table(round(cm, 3), keep.rownames = "metric")
fwrite(cm_dt, file.path(rev_dir, "Table_SI_smoke_metrics_spearman_correlations.csv"))

# ---------------- Models ----------------
res <- list()
for (v in names(METRICS)) {
  res[[length(res) + 1]] <- tidy(fit(as.formula(paste0(v, " ~ year_centered | join_id")), dt), "year_centered", "trend", v)
  res[[length(res) + 1]] <- tidy(fit(as.formula(paste0(v, " ~ ", paste(RACE, collapse = " + "), " + log_pop_density_plus1 | state_year")), dt),
                                 RACE, "race", v)
  res[[length(res) + 1]] <- tidy(fit(as.formula(paste0(v, " ~ ", paste(paste0(RACE, " * year_centered"), collapse = " + "), " | state")), dt),
                                 c(paste0(RACE, ":year_centered"), paste0("year_centered:", RACE)), "race_x_year", v)
  for (sv in c("region", "nces_urbanicity")) for (g in na.omit(unique(as.character(dt[[sv]])))) {
    dd <- dt[as.character(get(sv)) == g]
    if (nrow(dd) < 100 || uniqueN(dd$join_id) < 25) next
    res[[length(res) + 1]] <- tidy(fit(as.formula(paste0(v, " ~ ", paste(RACE, collapse = " + "), " + log_pop_density_plus1 | state_year")), dd),
                                   RACE, "race_stratified", v, list(group = paste(if (sv == "region") "Region" else "Place type", g, sep = ": ")))
  }
  for (y in intersect(names(FIN), names(dt))) {
    z <- dt[is.finite(get(y)) & is.finite(get(v)) & !is.na(log_pop_density) & !is.na(nces_urbanicity_4cat) & year %in% FINANCE_YEARS]
    res[[length(res) + 1]] <- tidy(fit(as.formula(paste0(y, " ~ ", v, " + log_pop_density + i(nces_urbanicity_4cat) | state_fips + year")), z),
                                   v, "finance", v, list(outcome = y, outcome_label = FIN[[y]]))
  }
}
res <- rbindlist(res, fill = TRUE)
res[, term := sub("^year_centered:(.*)$", "\\1:year_centered", term)]
res[, group_term := fifelse(grepl("^race_", term), RACE_LAB[sub(":year_centered", "", term)], NA_character_)]
res[, q_bh := p.adjust(p, "BH"), by = family]
res[, stars := fcase(p < 0.001, "***", p < 0.01, "**", p < 0.05, "*", default = "")]
res[, cell := sprintf("%s (%s)%s", formatC(estimate, digits = 3, format = "fg", flag = "#"),
                      formatC(se, digits = 2, format = "fg", flag = "#"), stars)]
fwrite(res, file.path(rev_dir, "Table_SI_smoke_metrics_models_long.csv"))

# Side-by-side SI table: rows are results, columns are the five metrics
res[, row_label := fcase(
  family == "trend", "Annual change (district FE)",
  family == "race", paste0(group_term, " share (state-year FE + log density)"),
  family == "race_x_year", paste0(group_term, " share x year (state FE)"),
  family == "finance", paste0(outcome_label, ", 2020 dollars per unit of the metric"),
  default = NA_character_)]
side <- dcast(res[!is.na(row_label)], family + row_label ~ metric_label, value.var = "cell")
setcolorder(side, c("family", "row_label", unname(METRICS)[unname(METRICS) %in% names(side)]))
fwrite(side, file.path(rev_dir, "Table_SI_smoke_metrics_side_by_side.csv"))
strat <- dcast(res[family == "race_stratified"], group + group_term ~ metric_label, value.var = "cell")
fwrite(strat, file.path(rev_dir, "Table_SI_smoke_metrics_race_by_region_place.csv"))
writeLines(c(
  "Smoke metrics following Casey et al. (2024), contiguous US school districts, 2010-2023 (finance 2010-2020, 2020 dollars).",
  "Daily smoke PM2.5 is from Childs et al. (2022). Each district takes the 10 km grid cell that contains its centroid, the same assignment as the main smoke measure.",
  "Weeks are ISO 8601 weeks (Monday to Sunday) assigned to the ISO year. Smoke waves are runs of 2 or more consecutive days above 15 ug/m3 within a calendar year.",
  "Cells show the estimate with its standard error clustered by state. * p < 0.05, ** p < 0.01, *** p < 0.001. Benjamini-Hochberg q-values are in the long table, computed within each model type across the five metrics.",
  "Race shares run from 0 to 1, so a race coefficient compares an all-group district with a district with none of that group."),
  file.path(rev_dir, "Table_SI_smoke_metrics_notes.txt"))

# Figure: national mean by year, one panel per metric
p <- ggplot(series, aes(year, national_mean)) + geom_line(color = "#1f5f8b") + geom_point(color = "#1f5f8b", size = 1.2) +
  facet_wrap(~ metric_label, scales = "free_y", ncol = 3, labeller = label_wrap_gen(28)) +
  labs(x = NULL, y = "Mean per district", title = "Five wildfire smoke metrics, contiguous US school districts, 2010-2023",
       caption = "Metrics follow Casey et al. (2024). Smoke PM2.5 from Childs et al. (2022).") +
  theme_minimal(base_size = 11)
ggsave(file.path(rev_dir, "Figure_SI_smoke_metrics_by_year.png"), p, width = 10, height = 6, dpi = 300, bg = "white")
ggsave(file.path(rev_dir, "Figure_SI_smoke_metrics_by_year.pdf"), p, width = 10, height = 6, bg = "white")

print(cm_dt)
print(series[year %in% c(2010, 2023)])
print(side, nrows = 100)
