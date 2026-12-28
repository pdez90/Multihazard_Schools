# 03_buildings.R -- cooling and ventilation at each campus, from CDE's statewide HVAC inventory,
# linked to CDE schools by name within district.
#   central_cooling   a chiller, rooftop AC, DX condensing unit, cooling tower, heat pump, furnace
#                     with AC or 4-pipe fan coils (computer-room cooling is not counted)
#   room_cooling      only window, through-wall or mini-split units
#   evap_only         evaporative cooling and no central refrigerated cooling
#   substantial       central cooling other than small rooftop units (<10 ton) or lone DX units
#   cool_psf          replacement cost of all central and room cooling equipment per square foot. Main
#                     measure: "little or no cooling" = under $2 per square foot. "Any cooling" is too
#                     loose: one small unit counts. The $2 line was set on Denver's published lists of
#                     schools without air conditioning, before any outcome was examined (see the end).
#   ducted_air        central air handlers or rooftop units that move air through ducts, the
#                     systems that can hold filters. The inventory has NO filter ratings (MERV),
#                     so this stands in for "could filter", not "does filter".
#   cooling_year      earliest installation year among the central cooling systems present
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R")); library(readxl)
pad4 <- function(x) { v <- suppressWarnings(as.integer(x)); ifelse(is.na(v), as.character(x), formatC(v, width = 4, flag = "0")) }
h <- as.data.table(read_excel(file.path(STATE_DIR, "261211-State_HVAC_Systems.xlsx"), col_types = "text"))
setnames(h, gsub("^(System|Asset|Campus|District/BOCES) - ", "", names(h)))
h <- h[, .(district = `District/BOCES Name`, campus = `Campus Name`, sys = `System Name`, inst = suppressWarnings(as.numeric(`Year Installed`)), modeled = `Modeled?`, cost = as.numeric(`Replacement Cost`))]
g <- function(p, x) grepl(p, x, ignore.case = TRUE)
h[, comp := g("computer room|server|data room|IDF|MDF", sys)]
# A unit is heating-only if its name gives gas heat and no cooling. "Cooling w/Gas Heat" is an air conditioner.
h[, heat_only := g("steam|exhaust|heating only", sys) | (g("gas heat|heater", sys) & !g("cooling|\\bAC\\b", sys))]
h[, central := !comp & !heat_only & g("chiller|rooftop|RTU|DX condens|condensing unit|unitary AC|packaged DX|packaged compressor|cooling tower|heat pump|VRF|VRV|furnace with AC|4 pipe|four pipe|cooling - DX|DX cooling|packaged cooling|split-system air|cooling systems - (air|water)", sys)]
h[, small := central & g("< 10 ton|less than 25|0 to (5|10) ton|residential|condensing unit|split-system|furnace", sys)]
h[, room := !comp & g("window|thru-?wall|through-?wall|mini.?split", sys)]
h[, evap := g("evaporative|swamp", sys)]
h[, ducted := !g("exhaust|fan coil|radon|gas service", sys) & (g("central AHU|air.handling|rooftop unitary|RTU|all air heating|ERV|DOAS|make-?up air", sys))]
b <- h[, .(central_cooling = as.integer(any(central)), substantial = as.integer(any(central & !small)), room_any = as.integer(any(room)), evap_any = as.integer(any(evap)),
           ducted_air = as.integer(any(ducted)), cooling_year = suppressWarnings(min(inst[central], na.rm = TRUE)), newest_cooling = suppressWarnings(max(inst[central], na.rm = TRUE)),
           any_modeled = as.integer(any(modeled == "Yes")), cool_cost = sum(cost[central | room], na.rm = TRUE), n_systems = .N), by = .(district, campus)]
for (v in c("cooling_year", "newest_cooling")) b[!is.finite(get(v)), (v) := NA]
b[, `:=`(room_only = as.integer(room_any == 1 & central_cooling == 0), evap_only = as.integer(evap_any == 1 & central_cooling == 0))]
f <- as.data.table(read_excel(file.path(STATE_DIR, "260212-Statewide_School_Results.xlsx"), col_types = "text"))
f <- f[, .(district = `District/BOCES Name`, campus = `Campus Name`, code = `Campus Code`, sqft = as.numeric(`Campus Area (SF)`), fci = as.numeric(`Campus FCI`), built = as.numeric(`Year Constructed`), assessed = as.IDate(as.numeric(`Date of Most Recent Assessment`), origin = "1899-12-30"))]
m <- merge(b, f, by = c("district", "campus")); m[, cool_psf := cool_cost / sqft]
cat("inventory campuses", nrow(b), "| matched to facility workbook", nrow(m), "| with a school code", sum(!is.na(m$code)), "\n")
print(b[, .(campuses = .N, central = mean(central_cooling), substantial = mean(substantial), room_only = mean(room_only), evap_only = mean(evap_only), ducted = mean(ducted_air), modeled = mean(any_modeled))])
# ---- school -> campus, by name within district. The facility workbook's "Campus Code" column is NOT
# used: from partway down it is out of step with the campus names (e.g. Ashley ES in Denver carries
# 4474, which is Jordahl Elementary in another district). Names come from CDE's own attendance files.
std <- function(z) { z <- tolower(iconv(z, to = "ASCII//TRANSLIT")); z <- gsub("&", " and ", z); z <- gsub("['.]", "", z)
  z <- gsub("\\bmt\\b", "mount", z); z <- gsub("\\bst\\b", "saint", z); z <- gsub("\\bctr\\b", "center", z); z <- gsub("\\bacad\\b", "academy", z); z }
LV <- "\\b(es|ms|hs|jr|sr|elementary|middle|high|junior|senior|school|schools|k ?-? ?8|pk ?-? ?8|k ?-? ?12|pk ?-? ?12|p ?-? ?8|ece ?-? ?8|ece|prek|pk|the|of|at|for|and|a|campus|charter|public|building|main)\\b"
core <- function(z) { k <- strsplit(trimws(gsub("[^a-z0-9 ]", " ", gsub(LV, " ", std(z)))), " +"); lapply(k, function(v) unique(v[nzchar(v)])) }
lev <- function(z) { z <- std(z); wide <- grepl("k ?-? ?(8|12)|p ?-? ?(8|12)|ece ?-? ?8|k-", z)
  paste0(ifelse(wide | grepl("\\bes\\b|elementary|primary", z), "E", ""), ifelse(wide | grepl("\\bms\\b|middle|\\bjr\\b|junior|intermediate", z), "M", ""), ifelse(grepl("k ?-? ?12|p ?-? ?12", z) | grepl("\\bhs\\b|\\bhigh\\b|\\bsr\\b|senior", z), "H", "")) }
sc <- unique(rbindlist(lapply(2023:2026, function(y) { fn <- file.path(CDE_DIR, if (y == 2026) "attendance_workbook_2026.xlsx" else sprintf("attendance_by_school_%d.xlsx", y))
  z <- as.data.table(read_excel(fn, sheet = if (y == 2026) 2 else 1, skip = 1, col_types = "text", .name_repair = ~ make.unique(tolower(trimws(gsub("\\s+", " ", .x))))))
  z[, .(sy = y, cde_dist = pad4(`district code`), dname = `district name`, cde_sch = pad4(`school code`), school_name = `school name`)] }))[!is.na(school_name) & grepl("^\\d{4}$", cde_sch)][order(-sy)], by = c("cde_dist", "cde_sch"))
dk <- function(z) gsub("[^a-z0-9]", "", tolower(gsub("reorganized|school district|joint", "", z, ignore.case = TRUE)))
m[, dkey := dk(district)]; sc[, dkey := dk(dname)]
cat("districts in outcome files", uniqueN(sc$dkey), "| found in facility files", sum(unique(sc$dkey) %in% m$dkey), "\n"); print(setdiff(sc$dkey, m$dkey)[1:20])
cand <- merge(sc, m, by = "dkey", allow.cartesian = TRUE)
parts <- lapply(strsplit(cand$campus, "/| - |:|\\("), function(v) core(c(v, paste(v, collapse = " "))))
sco <- mapply(function(t, P) { if (!length(t)) return(0); max(vapply(P, function(q) if (!length(q)) 0 else length(intersect(t, q)) / length(union(t, q)), 0)) }, core(cand$school_name), parts)
l1 <- lev(cand$school_name); l2 <- lev(cand$campus)
clash <- nchar(l1) > 0 & nchar(l2) > 0 & !mapply(function(a, b) any(strsplit(a, "")[[1]] %in% strsplit(b, "")[[1]]), l1, l2)
cand[, score := ifelse(clash, 0, sco)]
# among equal names, prefer the campus of the same level (Highland Elementary is not Highland High)
cand[, same_level := mapply(function(a, b) { a <- strsplit(a, "")[[1]]; b <- strsplit(b, "")[[1]]; if (!length(union(a, b))) 0 else length(intersect(a, b)) / length(union(a, b)) }, l1, l2)]
# partial matches read one by one: these pair different schools that share a network or place name
WRONG <- c("0180-4385", "0180-5751", "8001-1387", "8001-9679", "0880-7973", "0880-8085", "0880-9336", "0880-9389", "0880-9639", "0880-9735", "0130-1429", "0900-3980", "0880-2129")
cand[score < 1 & paste(cde_dist, cde_sch, sep = "-") %in% WRONG, score := 0]
x <- cand[score >= 0.6][order(cde_dist, cde_sch, -score, -same_level, -sqft)][, .SD[1], by = .(cde_dist, cde_sch)]
x[, school_id := paste(cde_dist, cde_sch, sep = "-")]
cat("schools in outcome files", nrow(sc), "| linked to a building", nrow(x), "| exact name", sum(x$score == 1), "\n")
set.seed(1); print(x[score < 1][sample(.N, min(.N, 25)), .(school_name, campus, dname, score = round(score, 2))])
ccd <- rbindlist(lapply(list.files(file.path(RAW_DIR, "ccd"), full.names = TRUE), fread, colClasses = list(character = c("ncessch", "seasch", "state_leaid"))), fill = TRUE)[order(-year)]
ccd <- unique(ccd, by = "ncessch")[, `:=`(cde_dist = pad4(sub("-.*", "", seasch)), cde_sch = pad4(sub(".*-", "", seasch)))]
ccd <- ccd[order(-year)][!duplicated(paste(cde_dist, cde_sch))]
x <- merge(x[, .(cde_dist, cde_sch, school_id, school_name, dname, campus, district, score, sqft, fci, built, assessed, cool_psf, central_cooling, substantial, room_only, evap_only, ducted_air, cooling_year, newest_cooling, any_modeled)],
           ccd[, .(cde_dist, cde_sch, ncessch, latitude, longitude, charter, virtual, school_level, enrollment, frl = free_or_reduced_price_lunch, county_code)], by = c("cde_dist", "cde_sch"))
cat("... and located by NCES:", nrow(x), "\n")
# Denver cooling dates from news lists (Chalkbeat 2023-08-18; KDVR 2023; Denver7 2024-08-19): 11 buildings
# cooled by the start of 2023-24 and 13 more by the start of 2024-25. Matched by name below.
d23 <- "^ashley|^fairview|^force |^hallett|^smith|^valverde|grant beacon|^merrill|montessori junior|denver online|^manual|^west (high|middle)|west leadership|west early"
d24 <- "^carson|^columbine|^cowell|denison|^knapp|polaris|sabin|stedman|^steele|green school southeast|mcauliffe international|kipp denver collegiate|thomas jefferson"
x[, dps_cooled_sy := fcase(cde_dist == "0880" & g(d23, school_name), 2024L, cde_dist == "0880" & g(d24, school_name), 2025L, default = NA_integer_)]
un29 <- "^asbury|^bradley|^cory |^ellis|^hamilton|stephen knight|^lincoln el|^slavens|^university park|^doull|^godsman|^goldrick|^gust|^johnson|^traylor|^brown int|^bryant|^edison|^skinner|^mcmeen|^montclair|^park hill|^steck|^denver language|robert f smith|university prep|^teller"
x[, dps_uncooled_2024 := as.integer(cde_dist == "0880" & g(un29, school_name))]            # Denver7 2024-08-19
x[cde_dist == "0880" & g("^doull|^ellis", school_name), dps_cooled_sy := 2026L]              # cooled summer 2025
known <- x[cde_dist == "0880"][, known := !is.na(dps_cooled_sy) | dps_uncooled_2024 == 1]
val <- rbindlist(lapply(list(`Any central cooling in inventory` = quote(central_cooling == 0), `Under $1 per sq ft` = quote(cool_psf < 1), `Under $2 per sq ft (main)` = quote(cool_psf < 2), `Under $3 per sq ft` = quote(cool_psf < 3)), function(e)
  known[, .(schools_known_without_ac = sum(known), flagged_uncooled_pct = 100 * mean(eval(e)[known]), other_dps_schools = sum(!known), other_flagged_pct = 100 * mean(eval(e)[!known]))]), idcol = "rule")
print(val); fwrite(val, file.path(OUT_DIR, "Table_cooling_measure_validation_denver.csv"))
print(x[, .(n = .N, any_central = mean(central_cooling), little_cooling = mean(cool_psf < 2), ducted = mean(ducted_air), denver = sum(cde_dist == "0880"))])
fwrite(x, file.path(DER_DIR, "school_buildings.csv"))
