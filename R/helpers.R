# Read a Statistics Canada table from a saved snapshot in data/raw/.
# The snapshot is only refreshed when REFRESH_DATA=true is set.
get_cansim_snapshot <- function(table_id) {
  path <- file.path("data", "raw", paste0("cansim_", gsub("-", "_", table_id), ".rds"))
  refresh <- identical(Sys.getenv("REFRESH_DATA"), "true")
  if (file.exists(path) && !refresh) return(readRDS(path))
  dat <- cansim::get_cansim(table_id)
  saveRDS(dat, path, compress = "xz")
  dat
}
