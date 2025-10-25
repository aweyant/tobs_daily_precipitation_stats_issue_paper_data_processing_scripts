ghcnd_url_base <- "https://www.ncei.noaa.gov/data/global-historical-climatology-network-daily/access/"
options(timeout=300)

download_ghcnd <- function(ghcnd_id, dest_dir) {
  urls <- paste0(ghcnd_url_base, ghcnd_id, ".csv")
  dests <- file.path(dest_dir, paste0(ghcnd_id, ".csv"))
  utils::download.file(method = "libcurl", url = urls, destfile = dests, quiet = TRUE)
}
