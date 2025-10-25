pacman::p_load(tidyverse, weatherAndClimateUtils, weatherAndClimatePlots)

options(timeout=300)

# Constants ---------------------------------------------------------------
ghcnm_url_base <- "https://www.ncei.noaa.gov/data/ghcnm/v4/precipitation/access"

subset_desc_df <- read_csv(
  file.path(
    "","home","alexander","data","observations",
    "ghcn-daily","subset-descriptions",
    "ghcnd-open-us-60y.csv"
    )
  ) %>%
  mutate(
    dl_chunk = cut(x = row_number(), breaks = ceiling(n()/32), labels = FALSE)
  )

dest_dir <- file.path(
  "","home","alexander","data","observations","ghcn-monthly-v4","raw-files"
)

t0<-Sys.time()
lapply(X = unique(subset_desc_df$dl_chunk),
       FUN = \(chnk) {
         urls <- file.path(ghcnm_url_base,
                           paste0(
                             (subset_desc_df %>%
                                filter(dl_chunk == chnk))$ghcnd_id, ".csv"
                             )
                           )
         dests <- file.path(
           dest_dir,
           paste0((subset_desc_df %>% filter(dl_chunk == chnk))$ghcnd_id, ".csv"))
         
         utils::download.file(method = "libcurl", url = urls, destfile = dests,
                              quiet = TRUE)
       })
Sys.time() - t0
