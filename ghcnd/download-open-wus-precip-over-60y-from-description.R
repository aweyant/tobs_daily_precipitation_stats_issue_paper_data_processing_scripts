pacman::p_load(tidyverse, weatherAndClimateUtils, weatherAndClimatePlots)

options(timeout=300)

temp_tbl <- read_csv(file = file.path(
            "", "home", "alexander",
            "data", "observations", "ghcn-daily",
            "subset-descriptions", "open-wus-precip-over-60y.csv")) %>%
  mutate(
    dl_chunk = cut(x = row_number(), breaks = ceiling(n()/16), labels = FALSE)
  )



dir.create(file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-daily",
  "subsets", "open-wus-precip-over-60y"))

ghcnd_url_base <- "https://www.ncei.noaa.gov/data/global-historical-climatology-network-daily/access/"

t0<-Sys.time()
lapply(X = unique(temp_tbl$dl_chunk),
       FUN = \(chnk) {
         urls <- paste0(ghcnd_url_base, (temp_tbl %>% filter(dl_chunk == chnk))$ghcnd_id, ".csv")
         dests <- file.path(
           "", "home", "alexander",
           "data", "observations", "ghcn-daily",
           "subsets", "open-wus-precip-over-60y",
           paste0((temp_tbl %>% filter(dl_chunk == chnk))$ghcnd_id, ".csv"))
         utils::download.file(method = "libcurl", url = urls, destfile = dests, quiet = TRUE)
       })
Sys.time() - t0