# New York City is one district (3620580) in the EDGE boundaries and in the finance survey, but the Common Core of Data reports its
# students under 32 geographic districts and leaves the citywide code empty, or with a handful of students. nyc_to_city()
# gives those 32 the citywide code, so that later sums by district and year hold the whole city. The codes are the same in every year
# from 2010 to 2023.
NYC_CITYWIDE <- "3620580"
NYC_GEOGRAPHIC <- sprintf("%07d", c(3600076:3600079, 3600081, 3600083:3600088, 3600090:3600092, 3600094:3600103, 3600119:3600123,
                                    3600151:3600153))
stopifnot(length(NYC_GEOGRAPHIC) == 32)

# dt has join_id (7 digits); `count` is the enrollment column. Changes dt in place. Negative values are missing-value codes, and
# must not be added to the city's sum.
nyc_to_city <- function(dt, count) {
  dt[join_id %chin% c(NYC_GEOGRAPHIC, NYC_CITYWIDE) & get(count) < 0, (count) := NA]
  dt[join_id %chin% NYC_GEOGRAPHIC, join_id := NYC_CITYWIDE]
  dt[]
}
