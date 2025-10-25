pacman::p_load(tidyverse)

precip_tbl <- read_csv(
  file.path(
    "","home", "alexander", "data", "observations", "ghcn-daily",
    "subset-descriptions", "open-wus-precip-over-60y-with-all-month-integrity.csv"
  )
)

iwalk(.x = precip_tbl$ghcnd_id,
    .f = safely(
      .f = \(id, index) {
      	print(index)
        fl = file.path(
          "","home", "alexander", "data", "observations", "ghcn-hourly",
          "subsets",
          "ghcnd-open-wus-precip-over-60y-with-all-month-integrity",
          paste0("GHCNh_", id, "_por.psv"))
        if(!file.exists(fl) & !file.exists(gsub(x = fl, pattern = ".psv", replacement = ".fst"))) {
          download.file(
            url = paste0(
              "https://www.ncei.noaa.gov/oa/global-historical-climatology-network/hourly/access/by-station/GHCNh_",
              id,"_por.psv"),
            destfile = fl
            )
        }
        if(file.exists(fl)) {
          read_delim(file = fl, delim = "|", col_types = cols()) %>%
            fst::write_fst(path = gsub(x = fl, pattern = ".psv", replacement = ".fst"))
          file.remove(fl)
          }
        }
      )
    )
