# ============================================================
# 02b_campus_schoolyear_pm25.R -- daily total PM2.5 at each campus point, by school year.
#
# Input: one daily file per PM2.5 product at the 1,455 campus points (R/00_config.R,
# pm25_file()), columns ncessch, date, pm25 (ug/m3). Products found are used; missing ones are
# skipped with a message.
#   ushighpm25      USHighPM2.5 (main), Wei et al. 2023 Lancet Planet Health 7:e963-e975;
#                   Zenodo doi:10.5281/zenodo.7884640
#   nacr            GMU NACR1.0 daily reanalysis, doi:10.13021/ORC2020/PME0RX
#   globalhighpm25  GlobalHighPM2.5, Wei et al. 2023 Nat Commun 14:8349; Zenodo 21975240
#
# Per product, campus, school year and window (same windows as R/02):
#   pm25_gt35  days with 24-hour PM2.5 above 35 ug/m3, the level of the EPA 24-hour NAAQS
#   pm25_gt15  days above 15 ug/m3, the WHO 2021 24-hour air quality guideline level
#   pm25_mean  mean daily PM2.5 over the window
# These count single days above a level; they are not tests of compliance with either
# standard, which use the 98th (EPA, 3-year average) or 99th (WHO) percentile of a year.
# Total PM2.5 includes wildfire smoke, so these exposures are kept apart from the hazard
# counts and co-occurrence measures. Only school years whose whole window is in the file
# (no missing days) are kept.
#
# Output: data/derived/campus_schoolyear_pm25.csv (column product) and
#         output/Table_CO_campus_pm25_days_by_window.csv
# ============================================================
source(file.path(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"), "R", "00_config.R"))
log_file <- file.path(LOG_DIR, "02b_campus_schoolyear_pm25.log"); unlink(log_file)
out_file <- file.path(DERIVED_DIR, "campus_schoolyear_pm25.csv")

s_md <- as.integer(sub("-", "", WIN_START)); e_att <- as.integer(sub("-", "", WIN_END_ATT)); e_test <- as.integer(sub("-", "", WIN_END_TEST))
n_expected <- function(sy, last) vapply(sy, function(s) length(seq(as.IDate(sprintf("%d-%s", s - 1, WIN_START)),
                                                                   as.IDate(sprintf("%d-%s", s, last)), by = 1)), integer(1))
summarise_window <- function(pm, sel, win, last, wkday_only = FALSE) {
  x <- pm[sel, .(n_obs = sum(!is.na(pm25)), n_all = .N,
                 pm25_gt35 = sum(pm25 > 35, na.rm = TRUE), pm25_gt15 = sum(pm25 > 15, na.rm = TRUE),
                 pm25_mean = mean(pm25, na.rm = TRUE)), by = .(ncessch, sy)]
  # complete = every calendar day of the window present and non-missing
  if (!wkday_only) x[, full := n_obs == n_expected(sy, last)] else x[, full := n_obs == n_all]
  x[, window := win][, c("n_obs", "n_all") := NULL][]
}

out <- list()
for (p in PM25_PRODUCTS) {
  f <- pm25_file(p)
  if (!file.exists(f)) { say(p, ": file not found (", f, "), skipped", log = log_file); next }
  pm <- if (grepl("\\.fst$", f)) fst::read_fst(f, columns = c("ncessch", "date", "pm25"), as.data.table = TRUE) else
    fread(f, select = c("ncessch", "date", "pm25"), colClasses = list(character = "ncessch"))
  pm[, `:=`(ncessch = formatC(as.numeric(ncessch), width = 12, flag = "0", format = "f", digits = 0), date = as.IDate(date))]
  pm <- unique(pm, by = c("ncessch", "date"))
  say(p, ": ", uniqueN(pm$ncessch), " campus points, ", format(min(pm$date)), " to ", format(max(pm$date)),
      ", missing values ", sum(is.na(pm$pm25)), log = log_file)
  pm[, `:=`(m = month(date), d = mday(date), y = year(date))]
  pm[, sy := fifelse(m >= 7L, y + 1L, y)]
  md <- pm$m * 100L + pm$d
  pm[, `:=`(in_att = md >= s_md | md <= e_att, in_test = md >= s_md | md <= e_test, wkday = wday(date) %in% 2:6)]
  x <- rbind(summarise_window(pm, pm$in_att, "att", WIN_END_ATT),
             summarise_window(pm, pm$in_test, "test", WIN_END_TEST))
  # weekday windows: kept for the school years whose all-day window is complete
  wk <- rbind(summarise_window(pm, pm$in_att & pm$wkday, "att_wkday", WIN_END_ATT, TRUE)[, full := NULL],
              summarise_window(pm, pm$in_test & pm$wkday, "test_wkday", WIN_END_TEST, TRUE)[, full := NULL])
  wk[, base := sub("_wkday", "", window)]
  wk <- merge(wk, x[, .(ncessch, sy, base = window, full)], by = c("ncessch", "sy", "base"))[, base := NULL]
  x <- rbind(x, wk, use.names = TRUE)
  n_part <- x[full == FALSE, .N]
  x <- x[full == TRUE][, full := NULL][, product := p]
  say(p, ": campus school-years kept (complete windows) ", nrow(x), "; partial dropped ", n_part,
      "; school years ", paste(range(x$sy), collapse = "-"), log = log_file)
  out[[p]] <- x
  rm(pm); gc()
}
if (!length(out)) {
  say("no PM2.5 product files found under ", PM25_DIR, ": PM2.5 models are skipped.", log = log_file)
  unlink(out_file); quit(save = "no", status = 0)
}
sy_pm <- rbindlist(out, use.names = TRUE)
setcolorder(sy_pm, c("product", "ncessch", "sy", "window"))
fwrite(sy_pm, out_file)
summ <- sy_pm[, .(campus_years = .N, gt35 = round(mean(pm25_gt35), 2), gt15 = round(mean(pm25_gt15), 2),
                  mean_pm25 = round(mean(pm25_mean), 2)), by = .(product, window, sy)][order(product, window, sy)]
fwrite(summ, file.path(OUT_DIR, "Table_CO_campus_pm25_days_by_window.csv"))
print(summ[window == "att"])

# Agreement between products: correlation of campus school-year values (attendance window) over
# the school years both products cover
prods <- unique(sy_pm$product)
if (length(prods) > 1) {
  a <- sy_pm[window == "att"]
  cors <- rbindlist(lapply(combn(prods, 2, simplify = FALSE), function(pp) {
    w <- merge(a[product == pp[1]], a[product == pp[2]], by = c("ncessch", "sy"), suffixes = c("_1", "_2"))
    rbindlist(lapply(c("pm25_gt35", "pm25_gt15", "pm25_mean"), function(v)
      data.table(product_1 = pp[1], product_2 = pp[2], measure = v, school_years = paste(range(w$sy), collapse = "-"), n = nrow(w),
                 mean_1 = mean(w[[paste0(v, "_1")]]), mean_2 = mean(w[[paste0(v, "_2")]]),
                 pearson = cor(w[[paste0(v, "_1")]], w[[paste0(v, "_2")]]),
                 spearman = cor(w[[paste0(v, "_1")]], w[[paste0(v, "_2")]], method = "spearman"))))
  }))
  fwrite(cors, file.path(OUT_DIR, "Table_CO_campus_pm25_product_agreement.csv"))
  print(cors)
}
