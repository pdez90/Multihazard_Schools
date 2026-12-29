# Monthly counts, then district x school-year counts for each window, plus the pieces for step 3.
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R"))
d <- read_fst(file.path(DER, "district_day.fst"), as.data.table = TRUE)
p95 <- fread(file.path(DER, "p95.csv"), colClasses = list(character = "leaid"))
d[p95, thr := pmax(i.p95, (90 - 32) / 1.8), on = "leaid"]
cat("heat flag reproduced from tmax:", d[!is.na(thr) & !is.na(tmax), mean((tmax >= thr) == (h == 1))], "\n")
d[, `:=`(hs = h * s, wd = !(wday(date) %in% c(1, 7)), f = tmax * 1.8 + 32, dd = fifelse(h == 1L, tmax - thr, 0))]
d[, cls := h + 2L * s]                                   # 0 neither, 1 heat only, 2 smoke only, 3 both
# episode length: consecutive days of the same kind (heat, smoke, both)
for (v in c("h", "s", "hs")) { d[, r := rleid(leaid, get(v))]; d[, (paste0("ep_", v)) := .N, by = r] }; d[, r := NULL]
d[, `:=`(y = year(date), m = month(date))]; d[, sy := y + (m >= 7L)]
br <- c(-Inf, 40, 50, 60, 70, 80, 90, 100, Inf); d[, bin := findInterval(f, br)]
mo <- d[, c(.(n = .N, H = sum(h), S = sum(s), O = sum(o), TC = sum(tc), BZ = sum(bz), HS = sum(hs), HSO = sum(hs * o), HO = sum(h * o), SO = sum(s * o),
             DD = sum(dd), PM = sum(pm), PMwd = sum(pm * wd), VH = sum(f >= 100, na.rm = TRUE), HP = sum(pm > 15), S5 = sum(pm > 5), HS5 = sum(h * (pm > 5)),
             DDHS = sum(dd * s), PMHS = sum(pm * h)),
          setNames(lapply(seq_len(8), function(k) sum(bin == k, na.rm = TRUE)), paste0("T", 1:8))), by = .(leaid, state_fips, sy, m)]
write_fst(mo, file.path(DER, "district_month.fst"), compress = 75); cat("district-months", nrow(mo), "\n")
# day-level description of the four classes, for step 3
cl <- c("neither", "heat only", "smoke only", "both")
q <- function(x) as.list(setNames(round(c(mean(x, na.rm = TRUE), quantile(x, c(.1, .5, .9, .99), na.rm = TRUE)), 2), c("mean", "p10", "p50", "p90", "p99")))
win <- d[m %in% c(9:12, 1:3)]
ds <- rbindlist(lapply(list("A Jul-Jun" = d, "D Sep-Mar" = win), function(x) rbind(
  cbind(measure = "tmax_F", x[, c(.(days = .N), q(f)), by = cls]), cbind(measure = "smoke_PM25", x[, c(.(days = .N), q(pm)), by = cls]),
  cbind(measure = "degrees_C_above_threshold", x[h == 1, c(.(days = .N), q(dd)), by = cls]),
  cbind(measure = "heat_episode_days", x[h == 1, c(.(days = .N), q(as.numeric(ep_h))), by = cls]),
  cbind(measure = "smoke_episode_days", x[s == 1, c(.(days = .N), q(as.numeric(ep_s))), by = cls]),
  cbind(measure = "compound_episode_days", x[cls == 3, c(.(days = .N), q(as.numeric(ep_hs))), by = cls]),
  cbind(measure = "share_with_ozone", x[, .(days = .N, mean = round(mean(o), 4)), by = cls]), fill = TRUE)), idcol = "window")
ds <- ds[!is.na(cls)]; ds[, day_class := cl[cls + 1]][, cls := NULL]; save_csv(ds[order(window, measure, day_class)], "step3_day_class_description.csv")
sg <- d[!is.na(cls), .(days = .N), by = .(state_fips, cls, win = m %in% c(9:12, 1:3))]; save_csv(sg, "step3_day_class_by_state.csv")
set.seed(1); write_fst(d[cls > 0][, .SD[sample(.N, min(.N, 2e5))], by = cls, .SDcols = c("f", "pm")], file.path(DER, "class_sample.fst"))
# windows
hv <- setdiff(names(mo), c("leaid", "state_fips", "sy", "m"))
out <- unique(mo[, .(leaid, sy)])
add <- function(x, w) { x <- x[, lapply(.SD, sum), by = .(leaid, sy), .SDcols = hv]; setnames(x, hv, paste0(hv, "_", w)); out <<- merge(out, x, by = c("leaid", "sy"), all.x = TRUE) }
for (w in names(WINDOWS)) add(mo[m %in% WINDOWS[[w]]], w)
fi <- mo[m %in% 7:8]; fi[, sy := sy - 1L]; add(fi, "I")   # July-August after the school year
write_fst(out, file.path(DER, "district_schoolyear_windows.fst"), compress = 75); cat("district-school years", nrow(out), "\n")
chk <- merge(out[sy %in% 2011:2023], read_fst(file.path(HO, "data/derived/district_schoolyear_hazards.fst"), columns = c("leaid", "sy", "days_heat", "days_smoke", "days_heat_smoke", "days_heat_smoke_insession"), as.data.table = TRUE), by = c("leaid", "sy"))
cat("windows equal hazards_outcomes counts:", chk[, all(H_A == days_heat & S_A == days_smoke & HS_A == days_heat_smoke, na.rm = TRUE)], chk[!is.na(HS_B), all(HS_B == days_heat_smoke_insession)], "rows", nrow(chk), "\n")
# overlap days by month (share of all compound days, district-days)
save_csv(mo[, .(HS = sum(HS, na.rm = TRUE), H = sum(H, na.rm = TRUE), S = sum(S, na.rm = TRUE)), by = m][, `:=`(share_HS = HS / sum(HS), share_H = H / sum(H), share_S = S / sum(S))][order(m)], "step1_overlap_by_month.csv")
