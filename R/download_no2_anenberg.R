# download_no2_anenberg.R: annual 1 km surface NO2 (ppb), 2010-2020, from Mohegh and Anenberg, figshare
# 10.6084/m9.figshare.12968114.v4. File ids and MD5 values come from the figshare API, and every file must match its MD5.

source(here::here("R", "download_helpers.R"))

out <- here::here("data", "raw", "no2_anenberg")
info <- jsonlite::fromJSON("https://api.figshare.com/v2/articles/12968114")$files
info <- info[substr(info$name, 1, 4) %in% 2010:2020, ]
if (nrow(info) != 11) stop("Expected 11 yearly files, 2010 to 2020, and figshare lists ", nrow(info))
ok <- mapply(function(name, id, md5) {
  same <- function(p) identical(unname(tools::md5sum(p)), md5)
  dest <- file.path(out, name)
  if (file.exists(dest) && !same(dest)) { say(name, " does not match its MD5 and is downloaded again"); unlink(dest) }
  fetch(paste0("https://ndownloader.figshare.com/files/", id), dest, check = same)
}, info$name, info$id, info$computed_md5)
finish(ok, "annual NO2")
