# Windows from a testing calendar: E school-year start to the day before testing, F testing dates, G day after testing to June 30.
# Usage: windows_from_calendar("calendar.csv") with columns state, spring_year, subject, earliest_start, latest_end, season, source
# (state = two-letter code or FIPS). Not used yet, because no calendar is available. Returns one row per district, school year and subject.
windows_from_calendar <- function(csv) {
  cal <- fread(csv, colClasses = "character"); need <- c("state", "spring_year", "subject", "earliest_start", "latest_end", "season", "source")
  if (length(setdiff(need, names(cal)))) stop("Calendar lacks: ", paste(setdiff(need, names(cal)), collapse = ", "))
  fips <- c(AL="01",AZ="04",AR="05",CA="06",CO="08",CT="09",DE="10",DC="11",FL="12",GA="13",ID="16",IL="17",IN="18",IA="19",KS="20",KY="21",LA="22",ME="23",MD="24",MA="25",MI="26",MN="27",MS="28",MO="29",MT="30",NE="31",NV="32",NH="33",NJ="34",NM="35",NY="36",NC="37",ND="38",OH="39",OK="40",OR="41",PA="42",RI="44",SC="45",SD="46",TN="47",TX="48",UT="49",VT="50",VA="51",WA="53",WV="54",WI="55",WY="56")
  cal[, `:=`(state_fips = fifelse(state %in% names(fips), fips[state], state), sy = as.integer(spring_year), a = as.IDate(earliest_start), b = as.IDate(latest_end))]
  stopifnot(!anyNA(cal$a), !anyNA(cal$b), all(cal$a <= cal$b))
  d <- read_fst(file.path(DER, "district_day.fst"), columns = c("leaid", "date", "state_fips", "h", "s"), as.data.table = TRUE)[month(date) %in% c(9:12, 1:6)]
  d[, sy := year(date) + (month(date) >= 7L)]
  rbindlist(lapply(unique(cal$subject), function(sb) {
    x <- merge(d, cal[subject == sb, .(state_fips, sy, a, b, season)], by = c("state_fips", "sy"))
    x[, w := fifelse(date < a, "E", fifelse(date <= b, "F", "G"))]
    x[, .(subject = sb, n = .N, H = sum(h), S = sum(s), HS = sum(h * s)), by = .(leaid, sy, season, w)]
  }))
}
