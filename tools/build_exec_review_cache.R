# ==============================================================================
# tools/build_exec_review_cache.R -- precompute the Executive Review of the dashboard
#
# The Executive Review page computes the SIA review from the dashboard inputs (about 20 seconds and a memory peak). Run this script after the dashboard
# inputs were refreshed: it computes the default period once and writes input/AFRO_exec_review_cache.rds (about 0.7 MB), which the app loads instantly.
# The file is used only while the input files are the ones it was built from and it is not older than 7 days; otherwise the page computes live.
#
# Usage (from the AFRO-Dash folder):   Rscript tools/build_exec_review_cache.R
# Then commit input/AFRO_exec_review_cache.rds together with the refreshed inputs.
# ==============================================================================
suppressMessages({ library(shiny); library(dplyr); library(sf); library(lubridate); library(purrr); library(tidyr) })
if (!file.exists("exec_review_module.R")) stop("Run this script from the AFRO-Dash folder (exec_review_module.R not found).")
source("exec_review_module.R")
t0 <- Sys.time()
e <- er_engine()
res <- suppressWarnings(e$run_sia_review(only = "data"))
out <- list(res = res, sig = er_file_sig(), at = Sys.time(), r = R.version.string)
saveRDS(out, ER_CACHE_FILE, compress = "xz")
cat(sprintf("Executive review cache written: %s (%.2f MB), period %s to %s, computed in %.0f s\n",
            ER_CACHE_FILE, file.size(ER_CACHE_FILE) / 1e6, format(res$from), format(res$to), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
