# Figure 1, national half, data. Same district-years, weights and hazard flags as hazards_compound_scores/R/12_final_summer_calendar.R,
# which kept shares by part of the year only. Months come from its district-by-month counts, and the run stops unless they add up to its published table.
source(file.path(Sys.getenv("HCP_DIR", "~/Downloads/hazards_calendar_paper"), "R", "00_config.R")); source(file.path(DIR, "R", "theme_calendar.R"))
for (e in parse(file.path(HCS, "R", "00_config.R"))) if (is.call(e) && identical(e[[2]], quote(NOT_SPRING))) eval(e)      # the list of states that did not test in spring
HZ <- c(H = "Extreme heat", S = "Wildfire smoke", HS = "Heat with smoke", O = "High ozone", TC = "Tropical storm", BZ = "Wildfire burn zone")
d <- read_fst(file.path(HCS, "data/derived/district_month.fst"), columns = c("leaid", "state_fips", "sy", "m", "n", names(HZ)), as.data.table = TRUE)[sy %in% 2011:2023]
d[NOT_SPRING, fs := i.first_spring, on = "state_fips"]; d <- d[is.na(fs) | sy >= fs]
d <- d[d[, .(days = sum(n)), by = .(leaid, sy)][days >= 365, .(leaid, sy)], on = c("leaid", "sy"), nomatch = NULL]
e <- unique(read_fst(PANEL, columns = c("join_id", "year", "enrollment"), as.data.table = TRUE)[enrollment > 0, .(leaid = join_id, sy = as.integer(year) + 1L, enrollment)], by = c("leaid", "sy"))
d[e, w := i.enrollment, on = c("leaid", "sy")]; d[e[, .(w2 = mean(enrollment)), by = leaid], w2 := i.w2, on = "leaid"]; d[is.na(w), w := w2]
u <- unique(d[, .(leaid, sy, state_fips, w)]); cat("district-years", nrow(u), "| without enrollment", u[is.na(w), .N], "| districts", uniqueN(u$leaid), "| states", uniqueN(u$state_fips), "\n")
smp <- data.table(district_years = nrow(u), district_years_without_enrollment = u[is.na(w), .N], districts = uniqueN(u$leaid), states_incl_dc = uniqueN(u$state_fips), school_years = "2010-11 to 2022-23")
fwrite(smp, file.path(DAT, "figure1_national_sample.csv"))
l <- melt(d, id.vars = c("leaid", "sy", "m", "w"), measure.vars = names(HZ), variable.name = "hz", value.name = "days")[!is.na(w) & !is.na(days)]
a <- l[, .(v = sum(days * w), hazard_district_days = sum(days)), by = .(hz, month = m)]; a[, `:=`(share = v / sum(v), hazard = HZ[as.character(hz)]), by = hz]
a <- a[order(match(hazard, HZ), match(month, MONTHS)), .(hazard, month, month_name = month.name[month], period = gsub("\n", ", ", period_of(month)), share, hazard_district_days)]
b <- a[, .(share = sum(share), hazard_district_days = sum(hazard_district_days)), by = .(hazard, period)]
# check against the published table
r <- fread(file.path(HCS, "output/final_summer_calendar_shares.csv"))[weighting == "enrollment-weighted"]; r[hazard == "Heat and smoke, same day", hazard := "Heat with smoke"]
key <- c("before testing, Sep-Mar" = 1, "Apr-May" = 2, "June" = 3, "Jul-Aug" = 4); r <- r[period %in% names(key)][, period := gsub("\n", ", ", PERIODS[key[period]])]
k <- merge(b, r[, .(hazard, period, published = share, days = hazard_district_days)], by = c("hazard", "period")); stopifnot(nrow(k) == 24, k[, max(abs(share - published))] < 1e-9, b[, sum(hazard_district_days), by = hazard][unique(r[, .(hazard, hazard_district_days)]), on = "hazard"][, all(V1 == hazard_district_days)])
cat("shares equal final_summer_calendar_shares.csv, largest difference", k[, max(abs(share - published))], "\n")
fwrite(a, file.path(DAT, "figure1_national_a_months.csv")); fwrite(b, file.path(DAT, "figure1_national_b_periods.csv"))
print(dcast(a, hazard ~ factor(month, MONTHS), value.var = "share")[, lapply(.SD, function(x) if (is.numeric(x)) round(100 * x, 1) else x)]); print(dcast(b, hazard ~ period, value.var = "share"))
