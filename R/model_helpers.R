# Helpers shared by the model scripts.

# Fits a fixest model and returns one row for each requested term. A model that fails, or a term that fixest drops as
# collinear, keeps its row with missing estimates and the reason in `error`, so no test disappears from a table or from
# a multiple-testing family without a trace. Warnings are kept in `warning`.
fit_or_record <- function(fml, data, terms, cluster, vcov = NULL) {
  labs <- if (is.null(names(terms))) terms else names(terms)
  warn <- character()
  empty <- function(msg) data.table::data.table(term = labs, estimate = NA_real_, se = NA_real_, p = NA_real_, n_obs = NA_integer_,
                                                warning = paste(unique(warn), collapse = " | "), error = msg)
  m <- tryCatch(withCallingHandlers(fixest::feols(fml, data = data, cluster = cluster, notes = FALSE),
                                    warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") }),
                error = function(e) conditionMessage(e))
  if (is.character(m)) return(empty(m))
  tidy_or_record(m, terms, vcov, warn)
}

# The same for a model that is already fitted, under another variance estimator.
tidy_or_record <- function(m, terms, vcov = NULL, warn = character()) {
  labs <- if (is.null(names(terms))) terms else names(terms)
  s <- if (is.null(vcov)) m else tryCatch(summary(m, vcov = vcov), error = function(e) conditionMessage(e))
  if (is.character(s)) return(data.table::data.table(term = labs, estimate = unname(stats::coef(m)[terms]), se = NA_real_, p = NA_real_,
                                                     n_obs = stats::nobs(m), warning = paste(unique(warn), collapse = " | "), error = s))
  ct <- fixest::coeftable(s); i <- match(terms, rownames(ct))
  data.table::data.table(term = labs, estimate = ct[i, 1], se = ct[i, 2], p = ct[i, 4], n_obs = stats::nobs(m),
                         warning = paste(unique(warn), collapse = " | "),
                         error = ifelse(is.na(i), "term dropped as collinear", NA_character_))
}

# Numbers stored as text. Commas and a trailing percent sign are removed. Anything else that is not a number is an error,
# apart from the usual missing-value words, so a coded or malformed value is never turned into a number.
parse_number_strict <- function(x, name = "value", missing = c("", "NA", "NaN", "N/A", "NULL", ".")) {
  if (is.numeric(x)) { out <- as.numeric(x); out[!is.finite(out)] <- NA_real_; return(out) }
  s <- trimws(as.character(x)); s[s %in% missing] <- NA_character_
  num <- suppressWarnings(as.numeric(sub("%$", "", gsub(",", "", s))))
  bad <- !is.na(s) & !is.finite(num)
  if (any(bad)) stop(name, ": ", sum(bad), " values are not numbers, for example ", paste(utils::head(unique(s[bad]), 5), collapse = ", "), call. = FALSE)
  num
}

# For scripts that skip a model that cannot be fitted: use as `error = model_failed`. The model is still left out of the
# table, but the failure is printed and added to logs/model_failures.csv, which run_all.R and run_sensitivities.R report.
MODEL_FAILURE_LOG <- file.path(LOG_DIR, "model_failures.csv")
note_model_problem <- function(problem, detail, model) {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)); script <- if (length(script)) basename(script[1]) else "interactive"
  row <- data.table::data.table(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), script = script, setting = basename(RESULTS_DIR),
                                problem = problem, model = substr(gsub("\\s+", " ", paste(model, collapse = " ")), 1, 300), detail = gsub("\\s+", " ", detail))
  data.table::fwrite(row, MODEL_FAILURE_LOG, append = file.exists(MODEL_FAILURE_LOG))
  message(problem, ": ", row$model, "\n  ", row$detail)
}
model_failed <- function(e) { note_model_problem("model failed", conditionMessage(e), deparse(conditionCall(e))); NULL }

# Complete within-between (Mundlak) model for an unbalanced panel. `z` holds the columns join_id, st, year, ld (log density)
# and urb (City, Suburb, Town, Rural). Exposure `h`, density, urbanicity and the year indicators all get a district mean, taken
# over the rows used, so `hw` (the yearly deviation) equals the estimate with district and year fixed effects and the same
# controls, and `hm` is the between-district association. Splitting only the exposure leaves between-district variation in the
# controls inside the yearly estimate. `between` can name another district-level exposure column to use for `hm`.
within_between_data <- function(z, h, between = NULL, urbanicity = TRUE) {
  w <- data.table::copy(z)
  data.table::set(w, j = ".h", value = as.numeric(w[[h]]))
  w[, hw := .h - mean(.h), by = join_id]
  if (is.null(between)) w[, hm := mean(.h), by = join_id] else data.table::set(w, j = "hm", value = as.numeric(w[[between]]))
  reg <- "ld"
  if (urbanicity) for (u in c("Suburb", "Town", "Rural")) { data.table::set(w, j = paste0("u_", u), value = as.numeric(w$urb == u)); reg <- c(reg, paste0("u_", u)) }
  yrs <- sort(unique(w$year))[-1]
  for (yy in yrs) data.table::set(w, j = paste0("y_", yy), value = as.numeric(w$year == yy))
  reg_all <- c(reg, if (length(yrs)) paste0("y_", yrs))
  w[, paste0(reg_all, "_m") := lapply(.SD, mean), by = join_id, .SDcols = reg_all]
  data.table::setattr(w, "wb_rhs", paste(c("hm", "hw", reg, paste0(reg_all, "_m")), collapse = " + "))
  w[]
}
within_between_formula <- function(w, y, fe = "st + year") stats::as.formula(paste(y, "~", attr(w, "wb_rhs"), "|", fe))
