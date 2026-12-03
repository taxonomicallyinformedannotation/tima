start <- Sys.time()

library(tima)

.log_trace <- getFromNamespace("log_trace", "tima")
.log_success <- getFromNamespace("log_success", "tima")

.log_trace(
  "This script downloads HMDB structures in silico fragmented."
)
.log_trace("Authors: AR")
.log_trace("Contributors: ...")

## HMDB does not publish static MD5 checksums for rolling archive URLs.
.log_trace("Downloading HMDB (might be long)")
paths <- getFromNamespace("get_default_paths", "tima")()
get_file(
  url = paths$urls$hmdb$spectra$predicted,
  export = paths$data$source$libraries$spectra$is$hmdb
)

end <- Sys.time()

.log_success("Script finished in %s", format(end - start))
