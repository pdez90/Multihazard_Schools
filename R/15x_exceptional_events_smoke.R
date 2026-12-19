# ============================================================
# 15x_exceptional_events_smoke.R -- do EPA exceptional-event flags agree with our wildfire smoke data?
#
# PART (env var, comma separated):
#   hourly   fire qualifier codes by monitor-day from AQS hourly files (PARAMS picks parameters, YEARS years)
#   days     one row per monitor site and day: value, event flags, fire codes, our smoke data
#   compare  tables (a) flagged days vs smoke, (b) days above 35 ug/m3 or 70 ppb, (c) kappa
#   concur   (d) monitor-days EPA concurred were fire events, checked against our smoke data
# Outputs: data/derived/validation/exceptional_events/. Existing files are never replaced.
# Run 15w_naaqs_design_values.R PART=sites first.
#
# What the flags are
# - AQS daily files: "Event Type" = None / Included / Excluded. "Included" follows request-exclusion codes (any kind:
#   fire, dust, fireworks ...), not information-only codes. But about half of the monitor-years that have any such day
#   show "Included" on EVERY day of the year, so the raw flag does not mark days there. A monitor-year with more than
#   half its days "Included" is treated as blanket: its daily flag is ignored, and only its hourly codes are used.
#   "event" is therefore: an hourly event code, or "Included" in a monitor-year that is not blanket. It is missing
#   where a site has only blanket monitors and no hourly data. "event_raw" keeps the flag as published.
# - AQS hourly files carry the qualifier code, so fire days can be told apart, but only for monitors that
#   report hourly. 24-hour filter samples have an event flag with no kind. Each hour keeps one code.
# - Codes: request exclusion RF RG RM RT (and old RU, E); information only IF IG IM IT (and old IU).
#   Fireworks (RH, IH) and structural fire (RP, IP, F) are not counted as fire here.
# - States flag a day mainly when it could change an attainment decision, so many smoke days have no flag.
# - EPA's final decisions (concurrence) are not in the files. They were read from EPA's letters and
#   technical support documents (links in reference/epa_exceptional_event_document_links.tsv) into
#   reference/epa_concurred_fire_monitor_days.csv.
# ============================================================
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(fst) })
setDTthreads(8)
part <- strsplit(Sys.getenv("PART", "days,compare,concur"), ",")[[1]]
VAL <- file.path(DERIVED_DIR, "validation"); NQ <- file.path(VAL, "naaqs"); OUT <- file.path(VAL, "exceptional_events"); dir.create(file.path(OUT, "hourly_flags"), showWarnings = FALSE, recursive = TRUE)
put <- function(x, f) { p <- file.path(OUT, f); if (file.exists(p)) stop("exists, not replaced: ", p); if (grepl("fst$", f)) write_fst(x, p) else fwrite(x, p); cat("wrote", f, nrow(x), "\n") }
EV <- file.path(RAW_DIR, "aqs_events"); uz <- function(p) paste("unzip -p", shQuote(p))
sid <- function(s, c, n) sprintf("%02d%03d%04d", as.integer(s), as.integer(c), as.integer(n))
WILD_R <- c("RT", "RF", "RG", "RU", "E"); WILD_I <- c("IT", "IF", "IG", "IU"); PRES_R <- "RM"; PRES_I <- "IM"
EPA <- list(`1` = c("09","23","25","33","44","50"), `2` = c("34","36"), `3` = c("10","11","24","42","51","54"), `4` = c("01","12","13","21","28","37","45","47"), `5` = c("17","18","26","27","39","55"),
            `6` = c("05","22","35","40","48"), `7` = c("19","20","29","31"), `8` = c("08","30","38","46","49","56"), `9` = c("04","06","32"), `10` = c("16","41","53"))
REG <- setNames(rep(names(EPA), lengths(EPA)), unlist(EPA))

if ("hourly" %in% part) for (p in strsplit(Sys.getenv("PARAMS", "88101,88502,44201"), ",")[[1]]) for (y in eval(parse(text = Sys.getenv("YEARS", "2010:2023")))) {
  fo <- file.path(OUT, "hourly_flags", sprintf("%s_%d.fst", p, y)); if (file.exists(fo)) next
  x <- fread(cmd = uz(file.path(EV, sprintf("hourly_%s_%d.zip", p, y))), select = c("State Code", "County Code", "Site Num", "Date Local", "Qualifier"), colClasses = "character")
  setnames(x, c("s", "c", "n", "date", "q")); x <- x[s %in% names(REG)]
  h <- x[, .(hours = .N, wild_req = sum(q %in% WILD_R), wild_inf = sum(q %in% WILD_I), pres_req = sum(q == PRES_R), pres_inf = sum(q == PRES_I), other_event = sum(grepl("^[RI][A-Z]$", q) & !(q %in% c(WILD_R, WILD_I, PRES_R, PRES_I)))), by = .(s, c, n, date)]
  h[, `:=`(site = sid(s, c, n), date = as.IDate(date), s = NULL, c = NULL, n = NULL)]
  write_fst(h, fo); cat(p, y, nrow(h), "site-days; wildfire-coded", h[wild_req + wild_inf > 0, .N], "prescribed", h[pres_req + pres_inf > 0, .N], "\n")
}

if ("days" %in% part) {
  one <- function(p, y) {
    f <- file.path(if (p == "88101") file.path(RAW_DIR, "aqs") else EV, sprintf("daily_%s_%d.zip", p, y))
    x <- fread(cmd = uz(f), select = c("State Code", "County Code", "Site Num", "POC", "Sample Duration", "Pollutant Standard", "Date Local", "Event Type", "Observation Percent", "Arithmetic Mean", "1st Max Value"),
               colClasses = list(character = c("State Code", "County Code", "Site Num")))
    setnames(x, c("s", "c", "n", "poc", "dur", "std", "date", "event", "obs", "mean", "max")); x <- x[s %in% names(REG)]
    x[, site := sid(s, c, n)]
    x <- if (p == "44201") x[grepl("2015", std)][, v := max * 1000] else x[grepl("^24", dur)][, v := mean]        # ppb; ug/m3
    x[, blanket := uniqueN(date[event != "None"]) > 0.5 * uniqueN(date), by = .(site, poc, dur)]
    cat(p, y, "monitor-years with any flagged day", uniqueN(x[event != "None", paste(site, poc, dur)]), "blanket", uniqueN(x[blanket == TRUE, paste(site, poc, dur)]), "\n")
    # value with event data kept in; the flag is on if any monitor at the site shows an event that day
    x[, .(day_flag = any(event != "None" & !blanket), only_blanket = all(blanket), v = if (any(event != "Excluded")) max(v[event != "Excluded"]) else max(v), event_raw = any(event != "None"), filter_only = all(dur == "24 HOUR")), by = .(site, date = as.IDate(date))][, `:=`(par = p, year = y)]
  }
  D <- rbindlist(lapply(c("88101", "88502", "44201"), function(p) rbindlist(lapply(2010:2023, function(y) one(p, y))))); print(D[, .(days = .N, flagged_raw = sum(event_raw), day_flag = sum(day_flag)), by = par])
  H <- rbindlist(lapply(list.files(file.path(OUT, "hourly_flags"), "fst$", full.names = TRUE), function(f) read_fst(f, as.data.table = TRUE)[, par := substr(basename(f), 1, 5)])); stopifnot(uniqueN(H[, .(par, year(date))]) == 42)
  D <- merge(D, H, by = c("par", "site", "date"), all.x = TRUE); D[, has_hourly := !is.na(hours)]
  for (k in c("wild_req", "wild_inf", "pres_req", "pres_inf", "other_event")) D[is.na(get(k)), (k) := 0L]
  D[, event := day_flag | wild_req + pres_req > 0 | wild_inf + pres_inf + other_event > 0]; D[only_blanket & !has_hourly & !event, event := NA]
  print(D[, .(days = .N, event = sum(event, na.rm = TRUE), unknown = sum(is.na(event))), by = par])
  j <- fread(file.path(NQ, "monitor_site_district_year.csv"), colClasses = c(site = "character", join_id = "character"))
  D <- merge(D, j, by = c("site", "year")); D[, region := REG[substr(site, 1, 2)]]
  ids <- unique(D$join_id)
  g <- read_fst(file.path(DERIVED_DIR, "coexposure_outputs_liu/district_day_2010_2023_hazards_coexposures.fst"), columns = c("join_id", "date", "smoke_gt0", "smoke_gt5"), as.data.table = TRUE)[join_id %in% ids]; g[, date := as.IDate(date)]
  D <- merge(D, unique(g, by = c("join_id", "date")), by = c("join_id", "date"), all.x = TRUE); rm(g); gc()
  for (a in c("childs", "hu_gfed", "hu_qfed", "wilkins", "hms")) {
    z <- rbindlist(lapply(list.files(file.path(DERIVED_DIR, "smoke_alt", a), "^\\d{4}\\.fst$", full.names = TRUE), function(f) read_fst(f, as.data.table = TRUE)[join_id %in% ids])); z[, date := as.IDate(date)]
    if (a == "hms") setnames(z, c("plume_any", "plume_density"), c("hms_any", "hms_density")) else setnames(z, "pm", paste0("pm_", a))
    D <- merge(D, unique(z, by = c("join_id", "date")), by = c("join_id", "date"), all.x = TRUE)
  }
  cat("rows", nrow(D), "smoke_gt0 missing", D[, mean(is.na(smoke_gt0))], "smoke_gt0 == (childs > 0):", D[, mean((pm_childs > 0) == (smoke_gt0 == 1), na.rm = TRUE)], "\n")
  put(D, "monitor_day_flags_smoke.fst")
}

kap <- function(a, b) { k <- !is.na(a) & !is.na(b); a <- a[k]; b <- b[k]; if (!length(a)) return(NA_real_); po <- mean(a == b); pe <- mean(a) * mean(b) + (1 - mean(a)) * (1 - mean(b)); (po - pe) / (1 - pe) }
SM <- list(`main smoke > 0` = quote(smoke_gt0 == 1), `main smoke > 5` = quote(smoke_gt5 == 1), `Hu GFED > 5` = quote(pm_hu_gfed > 5), `Hu QFED > 5` = quote(pm_hu_qfed > 5), `Wilkins > 5 (2010-18)` = quote(pm_wilkins > 5),
           `NOAA plume overhead` = quote(hms_any == 1), `NOAA plume, medium or heavy` = quote(hms_density >= 2))
if ("compare" %in% part) {
  D <- read_fst(file.path(OUT, "monitor_day_flags_smoke.fst"), as.data.table = TRUE)
  D[, `:=`(fire = wild_req + wild_inf > 0, fire_request = wild_req > 0, prescribed = pres_req + pres_inf > 0 & wild_req + wild_inf == 0, hi = if (par[1] == "44201") floor(v) > 70 else round(v) > 35), by = par]
  D[, pol := fifelse(par == "44201", "ozone", "PM2.5")]
  # what the daily flag means, at sites with hourly codes
  put(D[has_hourly == TRUE, .(site_days = .N, with_wildfire_code = sum(fire), with_request_code = sum(fire_request), with_prescribed = sum(prescribed), with_other_event_code = sum(other_event > 0)), by = .(par, year, daily_flag_raw = event_raw, daily_flag_not_blanket = day_flag)], "flag_meaning_daily_vs_hourly.csv")
  S <- D[!is.na(smoke_gt0)]
  grp <- list(`wildfire code (any)` = quote(has_hourly & fire), `wildfire code, request exclusion` = quote(has_hourly & fire_request), `wildfire code, information only` = quote(has_hourly & fire & !fire_request),
              `prescribed fire code` = quote(has_hourly & prescribed), `other event code` = quote(has_hourly & other_event > 0 & !fire & !prescribed), `daily event flag, kind unknown (filter)` = quote(event & !has_hourly), `no event flag` = quote(!event & !fire & !prescribed))
  qs <- function(x) as.list(setNames(quantile(x, c(.1, .25, .5, .75, .9), na.rm = TRUE), c("p10", "p25", "p50", "p75", "p90")))
  shr <- function(d) lapply(SM, function(e) d[, mean(eval(e), na.rm = TRUE)])
  A <- rbindlist(lapply(names(grp), function(g) S[which(eval(grp[[g]]))][, c(list(group = g, n = .N, value_median = median(v), smoke_pm_mean = mean(pm_childs, na.rm = TRUE)), qs(pm_childs), shr(.SD)), by = par]), fill = TRUE); setorder(A, par)
  put(A, "a_flagged_days_vs_smoke.csv"); print(A)
  by2 <- rbindlist(lapply(c("year", "region"), function(k) S[has_hourly & fire][, c(list(n = .N, smoke_pm_median = median(pm_childs, na.rm = TRUE)), shr(.SD)), by = .(par, level = as.character(get(k)))][, by := k])); put(by2, "a_flagged_days_vs_smoke_by_year_region.csv")
  B <- function(S, keys) S[hi == TRUE][, c(list(n_high = .N, n_hourly = sum(has_hourly), any_event_flag = mean(event, na.rm = TRUE), n_event_unknown = sum(is.na(event)), wildfire_code_hourly = mean(fire[has_hourly])), shr(.SD),
      list(flagged_given_smoke = mean(event[smoke_gt0 == 1], na.rm = TRUE), smoke_given_flagged = mean(smoke_gt0[event %in% TRUE]), smoke_no_flag = mean(smoke_gt0 == 1 & !event, na.rm = TRUE), flag_no_smoke = mean(smoke_gt0 == 0 & event, na.rm = TRUE))), by = keys]
  b <- rbind(B(S, "par")[, `:=`(scope = "all", level = "2010-2023")], B(S, c("par", "year"))[, `:=`(scope = "year", level = as.character(year), year = NULL)], B(S, c("par", "region"))[, `:=`(scope = "region", level = region, region = NULL)], use.names = TRUE)
  setcolorder(b, c("par", "scope", "level")); put(b, "b_high_days_flag_vs_smoke.csv"); print(b[scope == "all"])
  K <- function(d) rbindlist(lapply(names(SM), function(s) { z <- d[, eval(SM[[s]])]; rbind(d[, .(flag = "any event flag", smoke = s, n = sum(!is.na(z) & !is.na(event)), kappa = kap(event, z), sens_smoke_for_flag = mean(z[event %in% TRUE], na.rm = TRUE), share_smoke_days_flagged = mean(event[z %in% TRUE], na.rm = TRUE))],
      d[, { h <- has_hourly; .(flag = "wildfire code", smoke = s, n = sum(h & !is.na(z)), kappa = kap(fire[h], z[h]), sens_smoke_for_flag = mean(z[h & fire], na.rm = TRUE), share_smoke_days_flagged = mean(fire[h & z %in% TRUE])) }]) }))
  KK <- rbindlist(lapply(unique(S$par), function(p) rbindlist(lapply(c("all days", "days above the limit"), function(w) { d <- S[par == p & (w == "all days" | hi)]
    rbind(K(d)[, `:=`(scope = "all", level = "2010-2023")], rbindlist(lapply(2010:2023, function(y) K(d[year == y])[, `:=`(scope = "year", level = as.character(y))])), rbindlist(lapply(names(EPA), function(r) K(d[region == r])[, `:=`(scope = "region", level = r)])))[, `:=`(par = p, days = w)] }))))
  setcolorder(KK, c("par", "days", "scope", "level", "flag")); put(KK, "c_kappa_flag_vs_smoke.csv"); print(KK[scope == "all"])
}

if ("concur" %in% part) {
  C <- fread(here::here("reference", "epa_concurred_fire_monitor_days.csv"), colClasses = c(site = "character")); C[, date := as.IDate(date)]
  D <- read_fst(file.path(OUT, "monitor_day_flags_smoke.fst"), as.data.table = TRUE)[site %in% C$site]
  D <- D[, p := fifelse(par == "44201", "ozone", "PM2.5")][order(par)][!duplicated(paste(site, date, p))]
  M <- merge(C, D[, .(site, date, pollutant = p, join_id, value = v, event, fire_codes = wild_req + wild_inf, smoke_gt0, smoke_gt5, pm_childs, pm_hu_gfed, pm_hu_qfed, pm_wilkins, hms_any, hms_density)], by = c("site", "date", "pollutant"), all.x = TRUE)
  # where the monitor has no daily row or no district that day, say so
  put(M, "d_epa_concurred_days_vs_smoke.csv")
  s <- M[, .(monitor_days = .N, in_a_district = sum(!is.na(smoke_gt0)), smoke_gt0 = mean(smoke_gt0, na.rm = TRUE), smoke_gt5 = mean(smoke_gt5, na.rm = TRUE), median_smoke_pm = median(pm_childs, na.rm = TRUE), hu_gfed_gt5 = mean(pm_hu_gfed > 5, na.rm = TRUE), hu_qfed_gt5 = mean(pm_hu_qfed > 5, na.rm = TRUE), noaa_plume = mean(hms_any, na.rm = TRUE)), by = .(event_name, pollutant)]
  s <- rbind(s, M[, .(event_name = "ALL", monitor_days = .N, in_a_district = sum(!is.na(smoke_gt0)), smoke_gt0 = mean(smoke_gt0, na.rm = TRUE), smoke_gt5 = mean(smoke_gt5, na.rm = TRUE), median_smoke_pm = median(pm_childs, na.rm = TRUE), hu_gfed_gt5 = mean(pm_hu_gfed > 5, na.rm = TRUE), hu_qfed_gt5 = mean(pm_hu_qfed > 5, na.rm = TRUE), noaa_plume = mean(hms_any, na.rm = TRUE)), by = pollutant], use.names = TRUE)
  put(s, "d_epa_concurred_summary.csv"); print(s); print(M[, .(event_name, site, date, value, event, smoke_gt0, pm_childs, hms_any)])
}
cat("done:", part, "\n")
