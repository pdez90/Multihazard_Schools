# Runs the steps of a follow-on analysis (analyses/<name>/R/run_all.R) with the rules of the main pipeline (R/pipeline_state.R):
# a step is skipped only if neither its code, its settings, its input files nor a step it reads from has changed since it ran.
# The caller has sourced its own 00_config.R, which sets DERIVED_DIR and LOG_DIR. Run records are kept in DERIVED_DIR/pipeline_state.
#   DRY_RUN=1             only say which steps would run, and why
#   FORCE=1               run everything again;  FORCE_STEPS="03"  rebuild these steps and everything that uses them
#   ONLY_STEPS="04,05"    run only these steps, if they are out of date
#   ADOPT_STEPS="01"      keep outputs that no record describes (only downloads and grid extractions allow this)

COEXP_SUBDIR <- "analysis"
source(here::here("R", "pipeline_state.R"))

# args and env go to the script. Files in `inputs` come from outside the analysis, for example the daily hazard file.
analysis_step <- function(id, script, ..., helpers = character(), config = list(), args = character(), env = character(), adoptable = FALSE)
  c(new_step(id, script, ..., helpers = unique(c("00_config.R", helpers)), config = c(config, list(args, env)), adoptable = adoptable),
    list(args = args, env = env))

run_analysis <- function(steps) {
  names(steps) <- vapply(steps, `[[`, "", "id"); stopifnot(!anyDuplicated(names(steps)))
  ids <- function(x) { v <- trimws(strsplit(Sys.getenv(x, ""), ",")[[1]]); bad <- setdiff(v, names(steps))
    if (length(bad)) stop(x, " names an unknown step: ", paste(bad, collapse = ", "), call. = FALSE); v }
  force <- if (Sys.getenv("FORCE") == "1") names(steps) else ids("FORCE_STEPS")
  run_steps(steps, force, ids("ONLY_STEPS"), Sys.getenv("DRY_RUN") == "1", adopt = ids("ADOPT_STEPS"), runner = function(s, env) {
    log <- file.path(LOG_DIR, paste0(paste(c(sub("\\.R$", "", s$script), s$args, sub(".*=", "", s$env)), collapse = "_"), "_console.txt"))
    st <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(step_code(s$script)), s$args), stdout = log, stderr = log, env = c(env, s$env))
    if (st != 0) stop("step ", s$id, " failed; see ", log, call. = FALSE)
  })
}
