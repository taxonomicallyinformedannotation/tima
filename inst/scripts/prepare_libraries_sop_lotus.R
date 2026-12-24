start <- Sys.time()

library(tima)

getFromNamespace(".refuse_cli_flags", "tima")()

.log_trace <- getFromNamespace("log_trace", "tima")
.log_success <- getFromNamespace("log_success", "tima")

.log_trace(
  "This script prepares LOTUS referenced structure-organism pairs."
)
.log_trace("Authors: AR")
.log_trace("Contributors: ...")

targets::tar_make(names = tidyselect::matches("lib_sop_lot_pre"))

end <- Sys.time()

.log_success("Script finished in %s", format(end - start))
