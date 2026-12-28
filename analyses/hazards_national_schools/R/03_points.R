# ============================================================
# 03_points.R -- one location per school and year, and the district polygon that contains it.
#
# Coordinates: CCD directory of the fall of the school year. A school whose coordinates move by less
# than 1 km between years keeps its median location (geocoding noise would otherwise look like a change in
# exposure under school fixed effects); a school that moves 1 km or more uses each year's own location.
# District: the district polygon (SchoolDistricts panel boundaries of each calendar year) holding the
# point. Where an elementary and a secondary district overlap, the CCD district of the school wins, then
# unified, elementary, secondary. Points outside every polygon take the nearest one within 5 km.
# Writes derived/school_points.fst (ncessch, sy, pid), points.fst (pid, lon, lat), point_district.fst (pid, year, join_id)
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(sf); library(fst); library(parallel) }); sf_use_s2(FALSE)
lg <- file.path(LOG_DIR, "03_points.log"); unlink(lg)
d <- rbindlist(lapply(CCD_FALLS, function(y) fread(file.path(RAW_DIR, "ccd", sprintf("directory_%d.csv", y)),
       select = c("year", "ncessch", "leaid", "latitude", "longitude"), colClasses = list(character = c("ncessch", "leaid")))))
d[, `:=`(ncessch = pad(ncessch, 12), leaid = pad(leaid, 7), sy = year + 1L)]
bad <- d[, !(is.finite(latitude) & is.finite(longitude) & latitude > 10 & latitude < 72 & longitude < -60)]
say("school-years in the CCD directory: ", nrow(d), "; without usable coordinates: ", sum(bad), log = lg)
d <- d[!bad]
d[, `:=`(mlat = median(latitude), mlon = median(longitude)), by = ncessch]
d[, km := 111.2 * sqrt((latitude - mlat)^2 + ((longitude - mlon) * cos(mlat * pi / 180))^2)]
d[, moved := max(km) >= 1, by = ncessch]
say("schools: ", uniqueN(d$ncessch), "; with a move of 1 km or more: ", uniqueN(d[moved == TRUE]$ncessch), log = lg)
d[, `:=`(lat = round(fifelse(moved, latitude, mlat), 4), lon = round(fifelse(moved, longitude, mlon), 4))]
d[, pid := .GRP, by = .(lon, lat)]
P <- unique(d[, .(pid, lon, lat)])[order(pid)]; stopifnot(identical(P$pid, seq_len(nrow(P))))
say("distinct school locations: ", nrow(P), log = lg)
S <- st_as_sf(P, coords = c("lon", "lat"), crs = 4326)
own <- unique(d[, .(pid, leaid)])
e <- new.env(); load(DISTRICT_RDATA, envir = e); D <- e$district_saipe_panel_final[, c("year", "join_id", "district_type")]; rm(e)
D$join_id <- pad(gsub("[^0-9]", "", D$join_id), 7)
one <- function(y) {
  g <- D[D$year == y, ]; g <- st_transform(st_make_valid(g), 4326); g <- g[!duplicated(g$join_id), ]
  h <- suppressMessages(st_intersects(S, g)); x <- data.table(pid = rep(P$pid, lengths(h)), k = unlist(h))
  x[, `:=`(join_id = g$join_id[k], type = g$district_type[k])]
  x <- merge(x, own[, .(pid, join_id = leaid, own = TRUE)], by = c("pid", "join_id"), all.x = TRUE)
  x[, rk := fifelse(own %in% TRUE, 0L, match(type, c("unified", "elementary", "secondary")))]
  setorder(x, pid, rk, join_id); r <- x[, .(join_id = join_id[1], n_hit = .N), by = pid]
  miss <- setdiff(P$pid, r$pid)
  if (length(miss)) {
    n <- suppressMessages(st_nearest_feature(S[miss, ], g)); km <- as.numeric(st_distance(st_transform(S[miss, ], 5070), st_transform(g[n, ], 5070), by_element = TRUE)) / 1000
    r <- rbind(r, data.table(pid = miss, join_id = fifelse(km <= 5, g$join_id[n], NA_character_), n_hit = 0L))
  }
  r[, year := y]; r
}
r <- mclapply(2010:2023, one, mc.cores = WORKERS); stopifnot(all(vapply(r, is.data.table, TRUE))); r <- rbindlist(r)
print(r[, .(points = .N, nearest = sum(n_hit == 0 & !is.na(join_id)), no_district = sum(is.na(join_id)), overlaps = sum(n_hit > 1)), by = year])
write_fst(P, file.path(DERIVED_DIR, "points.fst")); write_fst(r[order(pid, year), .(pid, year, join_id)], file.path(DERIVED_DIR, "point_district.fst"))
write_fst(d[, .(ncessch, sy, pid, moved)], file.path(DERIVED_DIR, "school_points.fst"))
say("points without a district polygon in any year: ", r[, all(is.na(join_id)), by = pid][, sum(V1)], log = lg)
