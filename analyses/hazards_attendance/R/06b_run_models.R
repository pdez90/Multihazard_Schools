# 06b_run_models.R -- runs the independent parts of 06_models.R side by side, each in its own R process.
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
jobs <- expand.grid(part = c("main", "lags", "datefe", "checks", "loo", "perm"), place = c("NYC", "RI"), stringsAsFactors = FALSE)
st <- unlist(parallel::mclapply(seq_len(nrow(jobs)), function(i) system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HA_DIR, "R", "06_models.R")), jobs$place[i], jobs$part[i]),
  stdout = file.path(LOG_DIR, sprintf("06_%s_%s.txt", jobs$place[i], jobs$part[i])), stderr = file.path(LOG_DIR, sprintf("06_%s_%s.txt", jobs$place[i], jobs$part[i]))), mc.cores = 12, mc.preschedule = FALSE))
print(cbind(jobs, status = st)); if (any(st != 0)) stop("a model part failed; see logs/06_*.txt")
fwrite(data.table(jobs, status = st), file.path(OUT_DIR, "parts", "models_complete.csv"))
