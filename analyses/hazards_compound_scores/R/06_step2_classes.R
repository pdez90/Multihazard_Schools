# Step 2: four exclusive day classes, then compound days split by ozone.
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R"))
D <- read_fst(file.path(DER, "model_panel.fst"), as.data.table = TRUE)
r4 <- list(); oz <- list(); vc <- list(); eq <- list()
for (smp in c("spring-testing", "all states")) for (o in names(YS)) for (w in c("A", "D")) {
  y <- YS[[o]]; d <- if (smp == "all states") copy(D) else D[spring == TRUE]; g <- function(v) d[[paste0(v, "_", w)]]
  d[, `:=`(Ho = g("H") - g("HS"), So = g("S") - g("HS"), Bo = g("HS"), H = g("H"), S = g("S"), HS = g("HS"), O = g("O"), HO = g("HO"), SO = g("SO"), HSO = g("HSO"))]
  r <- fit(d, y, c("Ho", "So", "Bo"), list(`heat only` = c(Ho = 1), `smoke only` = c(So = 1), `both (total)` = c(Bo = 1), `excess: both - heat only - smoke only` = c(Bo = 1, Ho = -1, So = -1)), full = TRUE)
  m <- attr(r, "model"); V <- vcov(m, cluster = ~state_fips)[c("Ho", "So", "Bo"), c("Ho", "So", "Bo")]
  vc[[length(vc) + 1]] <- cbind(sample = smp, outcome = o, window = WLAB[[w]], row = rownames(V), as.data.table(V)); attr(r, "model") <- NULL
  r4[[length(r4) + 1]] <- cbind(sample = smp, outcome = o, window = WLAB[[w]], r)
  a <- fit(d, y, c("H", "S", "HS"), hsx()); eq[[length(eq) + 1]] <- data.table(sample = smp, outcome = o, window = WLAB[[w]], excess_classes = r[4, estimate], adjusted_coefficient = a[term == "excess", estimate], difference = r[4, estimate] - a[term == "excess", estimate])
  all7 <- c("H", "S", "O", "HS", "HO", "SO", "HSO"); one <- function(...) { k <- c(...); setNames(rep(1, length(k)), k) }
  oz[[length(oz) + 1]] <- cbind(sample = smp, outcome = o, window = WLAB[[w]], days_without_ozone = d[!is.na(HS), sum(HS - HSO)], days_with_ozone = d[!is.na(HS), sum(HSO)],
    fit(d, y, all7, list(`heat only, no ozone` = one("H"), `smoke only, no ozone` = one("S"), `ozone only` = one("O"), `heat + ozone (total)` = one("H", "O", "HO"), `smoke + ozone (total)` = one("S", "O", "SO"),
      `heat + smoke, no ozone (total)` = one("H", "S", "HS"), `heat + smoke + ozone (total)` = one(all7), `excess of heat + smoke, no ozone` = one("HS"), `excess of heat + smoke on ozone days` = one("HS", "HSO"), `difference in excess (ozone - none)` = one("HSO"))))
}
save_csv(rbindlist(r4), "step2_four_classes.csv"); save_csv(rbindlist(vc), "step2_covariance_state_clustered.csv"); save_csv(rbindlist(eq), "step2_equivalence.csv"); save_csv(rbindlist(oz), "step2_by_ozone.csv")
options(width = 200); s <- function(x) x[, .(sample = substr(sample, 1, 6), outcome, window, term, e = round(1000 * estimate, 2), lo = round(1000 * ci_low, 2), hi = round(1000 * ci_high, 2), ps = signif(p_state, 2), pd = signif(p_district, 2), n)]
print(s(rbindlist(r4)), nrows = 200); print(rbindlist(eq)); print(s(rbindlist(oz)[sample == "spring-testing"]), nrows = 200)
