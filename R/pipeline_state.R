# Decides which steps of run_all.R have to run.
#
# After a step finishes and its outputs pass the step's check, a stamp is written with
#   code      the step's script and the helper files it reads, without comments and spacing
#   config    the settings that the step depends on
#   inputs    size and time of raw input files
#   upstream  the run id of every step it reads from
#   outputs   size and time of its key outputs
# A step runs again when any of these has changed, or when a step it reads from runs again. Each finished run gets a new
# run id, so forcing one step makes everything downstream of it out of date, also in later runs and in the
# sensitivity folders. Stamps of steps 01-07 are shared; stamps of steps 08-10 are kept per co-exposure setting.

STATE_DIR <- file.path(DERIVED_DIR, "pipeline_state")

# Folder of the scripts. Helpers and scripts given with a full path are read from there instead.
if (!exists("STEP_CODE_DIR")) STEP_CODE_DIR <- here::here("R")
step_code <- function(f) ifelse(startsWith(f, "/"), f, file.path(STEP_CODE_DIR, f))

`%||%` <- function(a, b) if (is.null(a)) b else a
hash_text <- function(x) { f <- tempfile(); on.exit(unlink(f)); writeLines(as.character(x), f, useBytes = TRUE); unname(tools::md5sum(f)) }
code_text <- function(files) unlist(lapply(files, function(f) vapply(parse(f, keep.source = FALSE), function(e) paste(deparse(e), collapse = "\n"), "")))
file_signature <- function(files) {
  if (!length(files)) return("none")
  i <- file.info(files); hash_text(paste(basename(files), i$size, format(i$mtime, "%Y-%m-%d %H:%M:%OS3", tz = "UTC")))
}
newest <- function(files) max(file.info(files)$mtime)
oldest <- function(files) min(file.info(files)$mtime)

# A step: id, script, deps, outputs, and optionally helpers (files in R/), config, inputs, check (returns problems as text),
# shared (steps 01-07), adoptable (FALSE: outputs without a record of how they were made are always rebuilt).
#
# Outputs without a stamp are rebuilt, because their content cannot show which code or settings made them. To keep outputs whose
# origin you have checked yourself, for example months of downloaded PRISM files, name the steps in ADOPT_STEPS. They must still pass
# their check, and the stamp says that they were kept on request. The storm steps cannot be kept this way.
new_step <- function(id, script, deps = character(), outputs = character(), helpers = character(), config = list(),
                     inputs = character(), check = function() character(), shared = TRUE, adoptable = shared, always = FALSE)
  list(id = id, script = script, deps = deps, outputs = outputs, helpers = helpers, config = config, inputs = inputs,
       check = check, shared = shared, adoptable = adoptable, always = always)

stamp_file <- function(s, ext = ".rds") {
  d <- file.path(STATE_DIR, if (s$shared) "shared" else COEXP_SUBDIR); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  file.path(d, paste0("step_", s$id, ext))
}
read_stamp <- function(s) { f <- stamp_file(s); if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) }
save_atomic <- function(x, f) { saveRDS(x, paste0(f, ".part")); invisible(file.rename(paste0(f, ".part"), f)) }

step_now <- function(s, stamps) list(
  code = hash_text(code_text(step_code(c(s$script, s$helpers)))), config = hash_text(deparse(s$config)),
  inputs = file_signature(s$inputs), upstream = hash_text(vapply(s$deps, function(d) paste(d, stamps[[d]]$run_id), "")))

output_problems <- function(s) {
  gone <- s$outputs[!file.exists(s$outputs)]
  if (length(gone)) return(paste("missing output:", paste(basename(utils::head(gone, 3)), collapse = ", ")))
  if (any(file.info(s$outputs)$size == 0)) return("empty output file")
  tryCatch(s$check(), error = function(e) paste("check failed:", conditionMessage(e)))
}

write_stamp <- function(s, stamps, how = "run") {
  st <- c(step_now(s, stamps), list(outputs = file_signature(s$outputs), finished = Sys.time(), how = how))
  st$run_id <- hash_text(c(s$id, unlist(st[c("code", "config", "inputs", "upstream", "outputs")]), format(st$finished, "%Y-%m-%d %H:%M:%OS6")))
  save_atomic(st, stamp_file(s)); unlink(stamp_file(s, ".pending"))
  st
}

# "" when the step is up to date, otherwise the reason it has to run. `stamps` holds the stamps of the up-to-date steps.
why_run <- function(s, stamps, steps, adopt = character(), dry_run = FALSE) {
  if (s$always) return("analysis step, always run")
  late <- setdiff(s$deps, names(stamps))
  if (length(late)) return(paste("step", paste(late, collapse = ", "), "is not up to date"))
  st <- read_stamp(s)
  if (!is.null(st) && startsWith(as.character(st$how), "kept: made before run records")) st <- NULL   # kept without anyone asking, by an earlier version of this file
  if (is.null(st)) {
    if (!all(file.exists(s$outputs))) return("no output yet")
    if (file.exists(stamp_file(s, ".pending"))) return("the last run did not finish")
    if (!(s$adoptable && s$id %in% adopt)) return("output has no record of how it was made")
    up <- unlist(lapply(steps[s$deps], `[[`, "outputs"))
    if (length(up) && oldest(s$outputs) < newest(up)) return("output is older than the step it reads from")
    bad <- output_problems(s); if (length(bad)) return(paste(bad, collapse = "; "))
    if (!dry_run) write_stamp(s, stamps, "kept on request (ADOPT_STEPS): origin not recorded, passed its check")
    return("")
  }
  now <- step_now(s, stamps)
  labels <- c(code = "code changed", config = "settings changed", inputs = "raw input changed", upstream = "a step it reads from ran again")
  ch <- names(labels)[vapply(names(labels), function(k) !identical(st[[k]], now[[k]]), NA)]
  if (length(ch)) return(paste(labels[ch], collapse = ", "))
  if (!all(file.exists(s$outputs)) || !identical(st$outputs, file_signature(s$outputs))) return("output is missing or was changed since the step ran")
  ""
}

# Scripts that resume part way (02, 05b) keep only pieces made after the time in PIPELINE_REBUILD_SINCE (see cache_ok in
# R/00_config.R). The time is kept in a file until the step finishes, so an interrupted rebuild resumes where it stopped.
rebuild_since <- function(s) {
  f <- stamp_file(s, ".pending")
  if (!file.exists(f)) save_atomic(Sys.time(), f)
  as.character(as.numeric(readRDS(f)))
}

# Goes through the steps in order. `runner(step, env)` runs one script and stops on failure.
run_steps <- function(steps, force = character(), only = character(), dry_run = FALSE, runner, adopt = character()) {
  stamps <- list(); ran <- character()   # stamps of the steps that are up to date; ids of the steps that ran
  for (s in steps) {
    why <- if (s$id %in% force) "forced" else why_run(s, stamps, steps, adopt, dry_run)
    if (why == "") {
      message(sprintf("[%s] %s: up to date, skipping", s$id, s$script)); stamps[[s$id]] <- read_stamp(s) %||% list(run_id = "kept in a dry run")
      next
    }
    if (length(only) && !(s$id %in% only)) next
    if (dry_run) { message(sprintf("[%s] %s: would run (%s)", s$id, s$script, why)); next }
    late <- setdiff(s$deps, names(stamps))
    if (length(late)) stop("Step ", s$id, " reads from step ", paste(late, collapse = ", "),
                           ", which is out of date. Add it to ONLY_STEPS or run the whole pipeline.", call. = FALSE)
    message(sprintf("[%s] %s: running (%s)", s$id, s$script, why))
    t0 <- Sys.time()
    if (!s$always) { since <- rebuild_since(s); unlink(stamp_file(s)) }   # no stamp while the outputs are being rewritten
    runner(s, if (s$always) character() else paste0("PIPELINE_REBUILD_SINCE=", since))
    message(sprintf("[%s] finished in %.1f min", s$id, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    if (!s$always) {
      bad <- output_problems(s)
      if (length(bad)) stop("Step ", s$id, " finished but its output failed the check: ", paste(utils::head(bad, 5), collapse = "; "), call. = FALSE)
      stamps[[s$id]] <- write_stamp(s, stamps)
    }
    ran <- c(ran, s$id)
  }
  invisible(ran)
}

# ---------------- Content checks ----------------
# Every storm in the tracks near the districts needs one result, and a failed storm is not a storm without exposure
check_storm_models <- function(log_csv, exposure_csv) {
  l <- data.table::fread(log_csv); bad <- l[!status %in% c("ok", "ok_no_overlap")]
  e <- unique(data.table::fread(exposure_csv, select = "storm_uid")$storm_uid)
  c(if (!nrow(l)) "no storm was modelled", if (anyDuplicated(l$storm_uid)) "storms with more than one result",
    if (nrow(bad)) paste(nrow(bad), "storms failed:", paste(utils::head(bad$storm_uid, 3), collapse = ", ")),
    if (!setequal(e, l[status == "ok"]$storm_uid)) "the storms with exposure are not the storms that ran")
}
# The file itself shows which rule made it: with the storm-strength rule it holds the storm's own wind on every day
check_storm_days <- function(file, rule) {
  d <- data.table::fread(file); has <- "storm_wind" %in% names(d)
  c(if (!nrow(d)) "no storm days", if (rule != "none" && !has) "storm days were made without the storm-strength rule",
    if (rule == "none" && has) "storm days were made with the storm-strength rule",
    if (rule != "none" && has && (anyNA(d$storm_wind) || any(d$storm_wind < 18 - 1e-6) || any(d$hours_33 > 0 & d$storm_wind < 33 - 1e-6))) "storm days from storms below the threshold")
}
NOT_LOWER48 <- c("02", "15", "60", "66", "69", "72", "78")
pad_id <- function(x) sprintf("%07d", as.integer(x))

check_daily <- function(d, days, value, label) {   # d: join_id, date and one value column
  bad <- character()
  if (!setequal(as.character(unique(d$date)), as.character(days))) bad <- c(bad, paste(label, "does not hold every day"))
  if (anyDuplicated(d, by = c("join_id", "date"))) bad <- c(bad, paste(label, "has repeated district-days"))
  if (nrow(d) != data.table::uniqueN(d$join_id) * length(days)) bad <- c(bad, paste(label, "has districts without every day"))
  n <- sum(is.na(d[[value]]) & !substr(pad_id(d$join_id), 1, 2) %in% NOT_LOWER48)
  if (n) bad <- c(bad, paste(label, "has", n, "missing values in the lower 48 states"))
  bad
}
month_days <- function(ym) { a <- as.Date(paste0(ym, "-01")); seq(a, seq(a, by = "month", length.out = 2)[2] - 1, by = "day") }

prism_months <- function() format(seq(as.Date("2010-01-01"), as.Date("2023-12-01"), by = "month"), "%Y-%m")
prism_month_files <- function() { m <- prism_months()
  file.path(PRISM_OUT_DIR, paste0("prism_", substr(m, 1, 4)), "monthly_csv", paste0("district_prism_daily_", m, ".csv")) }
check_prism <- function() {
  m <- prism_months(); f <- prism_month_files(); bad <- character(); ids <- NULL
  for (i in seq_along(m)) {
    d <- data.table::fread(f[i], select = c("join_id", "date", "tmax_daily"), colClasses = list(character = "join_id"))
    bad <- c(bad, check_daily(d, month_days(m[i]), "tmax_daily", paste("PRISM", m[i])))
    now <- sort(unique(d$join_id))
    if (substr(m[i], 6, 7) != "01" && !identical(now, ids)) bad <- c(bad, paste("PRISM", m[i], "has other districts than the month before"))
    ids <- now
  }
  bad
}
check_ozone_liu <- function() {
  d <- data.table::fread(file.path(DERIVED_DIR, "district_ozone_liu_daily_mean.csv"), select = c("join_id", "date", "mean_ozone"), colClasses = list(character = "join_id"))
  yr <- data.table::year(d$date)
  unlist(lapply(OZONE_LIU_YEARS, function(y) check_daily(d[yr == y], seq(as.Date(paste0(y, "-01-01")), as.Date(paste0(y, "-12-31")), by = "day"), "mean_ozone", paste("Liu ozone", y))))
}
check_district_year <- function(fst_file, years = MAIN_YEARS) {
  k <- data.table::as.data.table(fst::read_fst(fst_file, columns = c("join_id", "year")))
  c(if (anyDuplicated(k)) "repeated district-years", if (anyNA(k)) "district-years without an id or year", if (!setequal(k$year, years)) "not every year is there")
}
