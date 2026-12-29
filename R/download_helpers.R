# download_helpers.R: small functions shared by the three download_*.R scripts. Each file is written under a temporary name
# and takes its final name only after it passes its check, so a file with the final name is complete.

suppressPackageStartupMessages(library(curl))

zip_ok <- function(f) file.exists(f) && file.size(f) > 0 && tryCatch(nrow(utils::unzip(f, list = TRUE)) > 0, error = function(e) FALSE, warning = function(w) FALSE) &&
  identical(suppressWarnings(system2("unzip", c("-tqq", shQuote(f)), stdout = FALSE, stderr = FALSE)), 0L)   # the second test reads every byte

say <- function(...) message(format(Sys.time(), "%Y-%m-%d %H:%M:%S "), ...)

# Downloads url to dest unless dest exists. `check` takes the path of the temporary file and returns TRUE when it is complete.
# `handle` makes a new curl handle for each try. Returns TRUE when dest is there at the end.
fetch <- function(url, dest, check = zip_ok, handle = curl::new_handle, tries = 4, wait = 10) {
  if (file.exists(dest)) return(TRUE)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  part <- paste0(dest, ".part"); on.exit(unlink(part))
  for (i in seq_len(tries)) {
    got <- tryCatch({ curl::curl_download(url, part, handle = handle(), quiet = TRUE); TRUE }, error = function(e) { say("try ", i, " failed: ", conditionMessage(e)); FALSE })
    if (got && isTRUE(check(part))) {
      if (!file.rename(part, dest)) stop("Cannot write ", dest)
      say("ok ", dest, " (", file.size(dest), " bytes)"); return(TRUE)
    }
    if (got) say("try ", i, ": ", basename(dest), " is incomplete")
    if (i < tries) Sys.sleep(wait * i)
  }
  say("FAILED ", dest); FALSE
}

finish <- function(ok, what) { if (!all(ok)) stop(sum(!ok), " of ", length(ok), " files failed for ", what, ". Run the script again."); say("finished ", what, ": ", length(ok), " files") }
