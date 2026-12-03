start <- Sys.time()

library(tima)

.log_trace <- getFromNamespace("log_trace", "tima")
.log_success <- getFromNamespace("log_success", "tima")

paths <- getFromNamespace("get_default_paths", "tima")()

.log_trace(
  "This script downloads HMDB structures."
)
.log_trace("Authors: AR")
.log_trace("Contributors: ...")

## HMDB does not publish static MD5 checksums for rolling archive URLs.
.log_trace("Downloading HMDB (might be long)")
get_file(
  url = paths$urls$hmdb$structures,
  export = paths$data$source$libraries$sop$hmdb
)

end <- Sys.time()

.log_success("Script finished in %s", format(end - start))
