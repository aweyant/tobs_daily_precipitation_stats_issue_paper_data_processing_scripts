pacman::p_load(tidyverse, weatherAndClimateUtils, weatherAndClimatePlots)

options(timeout=300)


meta_already_dlded_tbl <- read_csv(
  file.path("", "home", "alexander", "data",
            "observations",
            "ghcn-daily", "subset-descriptions",
            "open-wus-precip-over-60y.csv"))

meta_tbl <- read_csv(
  file.path("", "home", "alexander", "data",
            "observations",
            "ghcn-daily", "subset-descriptions",
            "ghcnd-open-us-60y.csv")) %>%
  filter(!(ghcnd_id %in% unique(meta_already_dlded_tbl$ghcnd_id))) %>%
  mutate(
    dl_chunk = cut(x = row_number(), breaks = ceiling(n()/16), labels = FALSE)
  ) 


dir <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-daily",
  "subsets", "open-us-precip-over-60y")
dl_dir <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-daily",
  "subsets", "open-us-precip-over-60y", "raw_files")
if(!dir.exists(dir)) {dir.create(dir)}
if(!dir.exists(dl_dir)){dir.create(dl_dir)} 

ghcnd_url_base <- "https://www.ncei.noaa.gov/data/global-historical-climatology-network-daily/access/"

t0<-Sys.time()
lapply(X = unique(meta_tbl$dl_chunk),
       FUN = \(chnk) {
         urls <- paste0(ghcnd_url_base,
                        (meta_tbl %>%
                           filter(dl_chunk == chnk))$ghcnd_id, ".csv")
         dests <- file.path(
           dl_dir,
           paste0((meta_tbl %>% filter(dl_chunk == chnk))$ghcnd_id, ".csv"))
         
         utils::download.file(method = "libcurl", url = urls, destfile = dests,
                              quiet = TRUE)
       })
Sys.time() - t0