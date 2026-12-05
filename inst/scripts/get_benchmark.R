start <- Sys.time()

library(tima)

.log_trace <- getFromNamespace("log_trace", "tima")
.log_success <- getFromNamespace("log_success", "tima")

paths <- getFromNamespace("get_default_paths", "tima")()

.log_trace(
  "This script downloads the standalone Zenodo GNPS benchmarking MGF set."
)
.log_trace(
  paste0(
    "Note: the targets pipeline (`benchmark_file`) consumes the cleaned ",
    "GNPS .rds targets directly."
  )
)
.log_trace("Authors: AR")
.log_trace("Contributors: ...")

# Standalone download target; the targets pipeline uses lib_spe_exp_gnp_pre_*.
get_file(
  url = paths$urls$benchmarking_set,
  export = paths$data$source$benchmark$cleaned
)

end <- Sys.time()

.log_success("Script finished in %s", format(end - start))
