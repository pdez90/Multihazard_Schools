# ============================================================
# 05_combinations_counts.R -- combinations of hazards, and days by number of hazards.
#
# A. Co-occurrence days (output/assoc_combinations.csv)
#    For each combination of 2+ hazards, the days on which all of them occurred together
#    (whatever else happened that day). Two models per combination:
#      "combination alone"        y ~ days_combination
#      "adjusted for components"  y ~ days_combination + days of each component hazard
#    In the second model the coefficient is the extra association of a day on which the
#    hazards coincide, beyond the sum of the single-hazard associations (an interaction).
#
# B. Mutually exclusive day types (output/assoc_day_types.csv)
#    Every day is one type: no hazard (reference), heat only, smoke only, ..., heat + smoke
#    only, ... All types enter one model, so each coefficient is "one more day of this type
#    in place of a day with no hazard". Types below MIN_SHARE are pooled as "other".
#
# C. Days by number of hazards (output/assoc_hazard_counts.csv)
#    "one count per model": exactly 1, exactly 2, 2+, 3+, any hazard, each on its own.
#    "counts in one model": exactly 1 + exactly 2 + 3+ together (reference: no-hazard days).
#
# A combination or type is only modelled if at least MIN_SHARE of district-years in the
# sample have one or more such days; the rest are listed with their frequency and no estimate.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
MIN_SHARE <- as.numeric(Sys.getenv("MIN_SHARE", "0.01"))
P <- load_panels(); sc <- P$scores; ab <- P$absence[sy %in% ABS_MAIN_YEARS]
hn <- names(HAZARDS)
subsets <- unlist(lapply(2:5, function(k) combn(hn, k, simplify = FALSE)), recursive = FALSE)
jobs <- list(list(d = sc, y = "cs_mn_avg_mth_ol", lab = OUTCOMES_SCORES[[1]]),
             list(d = sc, y = "cs_mn_avg_rla_ol", lab = OUTCOMES_SCORES[[2]]),
             list(d = ab, y = "chronic_abs_pct",  lab = OUTCOMES_ABSENCE[[1]]))

# ---------------- A. co-occurrence days ----------------
resA <- list()
for (J in jobs) for (S in subsets) {
  x <- paste(S, collapse = "_")
  sh <- share_exposed(J$d, J$y, x)
  if (sh < MIN_SHARE) {
    resA[[length(resA) + 1]] <- data.table(outcome = J$lab, model = "not modelled (too rare)", exposure = x,
                                           label = label_of(x), n_hazards = length(S), share_districtyears_exposed = sh)
    next
  }
  for (w in c("", "_insession")) {
    spec <- if (w == "") "main" else "September-May days"
    if (share_exposed(J$d, J$y, x, w) < MIN_SHARE) next
    resA[[length(resA) + 1]] <- cbind(data.table(outcome = J$lab, spec = spec, model = "combination alone", n_hazards = length(S)),
                                      fit_fe(J$d, J$y, x, window = w))
    resA[[length(resA) + 1]] <- cbind(data.table(outcome = J$lab, spec = spec, model = "adjusted for components", n_hazards = length(S)),
                                      fit_fe(J$d, J$y, c(x, S), window = w, report = x))
  }
}
A <- rbindlist(resA, fill = TRUE)
A[spec == "main" & model != "not modelled (too rare)", q_bh := p.adjust(p, method = "BH"), by = model]
fwrite(A, file.path(OUT_DIR, "assoc_combinations.csv"))

# ---------------- B. mutually exclusive day types ----------------
all_sets <- unlist(lapply(1:5, function(k) combn(hn, k, simplify = FALSE)), recursive = FALSE)
types <- paste0("only_", vapply(all_sets, paste, "", collapse = "_"))
resB <- list()
for (J in jobs) {
  d <- copy(J$d)
  sh <- vapply(types, function(x) share_exposed(d, J$y, x), numeric(1))
  keep <- types[sh >= MIN_SHARE]; rare <- types[sh < MIN_SHARE]
  for (w in c("", "_insession")) d[, (paste0("days_only_other", w)) := rowSums(.SD), .SDcols = paste0("days_", rare, w)]
  r <- fit_fe(d, J$y, c(keep, "only_other"))
  resB[[length(resB) + 1]] <- cbind(data.table(outcome = J$lab, spec = "main", model = "all day types in one model"), r)
  resB[[length(resB) + 1]] <- data.table(outcome = J$lab, model = "pooled into 'other' (too rare)", exposure = rare,
                                         label = vapply(rare, label_of, ""), share_districtyears_exposed = sh[rare])
}
B <- rbindlist(resB, fill = TRUE)
B[spec == "main", q_bh := p.adjust(p, method = "BH")]
fwrite(B, file.path(OUT_DIR, "assoc_day_types.csv"))

# ---------------- C. days by number of hazards ----------------
resC <- list()
for (J in jobs) {
  for (w in c("", "_insession")) {
    spec <- if (w == "") "main" else "September-May days"
    for (x in c("exactly_1", "exactly_2", "atleast_2", "atleast_3", "any_hazard"))
      resC[[length(resC) + 1]] <- cbind(data.table(outcome = J$lab, spec = spec, model = "one count per model"), fit_fe(J$d, J$y, x, window = w))
    resC[[length(resC) + 1]] <- cbind(data.table(outcome = J$lab, spec = spec, model = "counts in one model"),
                                      fit_fe(J$d, J$y, c("exactly_1", "exactly_2", "atleast_3"), window = w))
  }
  resC[[length(resC) + 1]] <- cbind(data.table(outcome = J$lab, spec = "cluster by state", model = "counts in one model"),
                                    fit_fe(J$d, J$y, c("exactly_1", "exactly_2", "atleast_3"), cluster = "state_fips"))
}
C <- rbindlist(resC, fill = TRUE)
C[spec == "main", q_bh := p.adjust(p, method = "BH"), by = model]
fwrite(C, file.path(OUT_DIR, "assoc_hazard_counts.csv"))

show <- function(x) print(x[, .(outcome, model, label, per_days, estimate = signif(estimate, 3), p = signif(p, 3),
                               q_bh = signif(q_bh, 3), share = round(share_districtyears_exposed, 3))])
cat("\n== A. co-occurrence days (main) ==\n"); show(A[spec == "main"])
cat("\n== B. mutually exclusive day types ==\n"); show(B[spec == "main"])
cat("\n== C. days by number of hazards (main) ==\n"); show(C[spec == "main"])
