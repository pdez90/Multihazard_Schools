# ============================================================
# site_intervals.R
# State clusters and 95% intervals for the companion site's tables. Sourced by R/17 and R/21.
#
# Standard errors on the site are clustered by state, so an interval uses the t distribution with
# clusters - 1 degrees of freedom. The result tables do not store the number of clusters, but the p value
# came from that same distribution, so estimate, se and p give the number back. This is the calculation of
# ci_mult() in R/00_config.R, except that it returns the count and never falls back on a guess.
# ============================================================

# Degrees of freedom of each row, NA where the p value cannot tell them apart (p near 0 or 1, or no match)
t_df <- function(est, se, p) mapply(function(t, p) {
  if (is.na(t) || is.na(p) || p < 1e-280 || t < 1e-3) return(NA_real_)
  k <- 2:120
  e <- abs(log(2 * pt(-t, k)) - log(p))
  s <- sort(e)
  if (s[1] < 1e-7 && s[2] > 20 * s[1]) k[which.min(e)] else NA_real_
}, abs(est / se), p)

# Adds state_clusters, and recomputes ci_low and ci_high where the table has them. `same_sample` lists sets
# of columns that identify models on the same sample. A row that cannot be told apart takes the count of the
# others in its set when they all agree. Rows without a standard error (model not run) keep NA.
add_state_clusters <- function(d, name, est, se, p, same_sample) {
  need <- c(est, se, p, unlist(same_sample))
  if (!all(need %in% names(d))) stop(name, " lacks the columns ", paste(setdiff(need, names(d)), collapse = ", "), call. = FALSE)
  d <- copy(d)
  df <- t_df(d[[est]], d[[se]], d[[p]])
  for (g in same_sample) {
    key <- do.call(paste, c(d[, ..g], sep = "|"))
    one <- tapply(df, key, function(v) { v <- unique(v[!is.na(v)]); if (length(v) == 1) v else NA_real_ })
    df <- ifelse(is.na(df), one[key], df)
  }
  bad <- which(is.na(df) & !is.na(d[[se]]))
  if (length(bad)) stop("Cannot determine the number of state clusters for ", length(bad), " of ", nrow(d), " rows of ", name,
                        " (rows ", paste(head(bad, 5), collapse = ", "), "). Are the errors clustered by state?", call. = FALSE)
  df[is.na(d[[se]])] <- NA
  d[, state_clusters := as.integer(unname(df) + 1L)]
  if (all(c("ci_low", "ci_high") %in% names(d))) {
    half <- qt(0.975, d$state_clusters - 1) * d[[se]]
    d[, `:=`(ci_low = d[[est]] - half, ci_high = d[[est]] + half)]
  }
  d[]
}
