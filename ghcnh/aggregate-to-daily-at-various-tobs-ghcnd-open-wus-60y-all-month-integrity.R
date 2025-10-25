pacman::p_load(tidyverse, lutz, here, future, furrr)

source(here("point", "ghcnh","standardize_ghcnh_to_hourly.R"))
source(here("point", "ghcnh", "aggregate_ghcnh_to_daily.R"))

t_obs <- seq(1,24,1)

files_v <- list.files(
  file.path(
    "","home", "alexander", "data", "observations", "ghcn-hourly",
    "subsets",
    "ghcnd-open-wus-precip-over-60y-with-all-month-integrity"),
  pattern = "*fst",
  full.names = TRUE
)

temp_obs_varnames <- c(
  "temperature", "temperature_Measurement_Code",
  "temperature_Quality_Code", "temperature_Report_Type",
  "temperature_Source_Code", "temperature_Source_Station_ID"
)
precip_obs_varnames <- c(
  "precipitation", "precipitation_Measurement_Code",
  "precipitation_Quality_Code", "precipitation_Report_Type",
  "precipitation_Source_Code", "precipitation_Source_Station_ID")

future::plan(strategy = multisession, workers = 12)
N = ceiling(length(files_v)/20)
for(i in 0:(N-1)) {
  vec <- files_v[seq_along(files_v) %% N == i]
  weather_tbl <- map(.x = vec,
                     .f  = \(fl) {
                       fl %>%
                         fst::read_fst() %>% 
                         standardize_ghcnh_to_hourly()
                     }) %>%
    bind_rows() %>%
    {
      left_join(
        (.),
        bind_cols((.),
                  map(.x = t_obs,
                      .f = \(tobs) {
                        mutate((.),
                               "ghcnh_daily_with_tobs_{tobs}" := map(
                                 .x = hourly_obs,
                                 .f = \(dat) {
                                   aggregate_ghcnh_to_daily(dat, tobs)
                                 }
                               ),
                               .keep = "none"
                        ) %>%
                        dplyr::select(tidyselect::contains("ghcnh_daily"))
                        }
                      )
                  ) %>%
                  dplyr::select(-hourly_obs),
        by = c("Station_ID", "Station_name", "Latitude", "Longitude", "Elevation")
      )
    }
  weather_tbl
  write_rds(
    x = weather_tbl,
    file = file.path(
      "", "home", "alexander",
      "data", "observations",
      "ghcn-hourly", "processed_subsets",
      "ghcnd-open-wus-precip-over-60y-with-all-month-integrity-corrected",
      paste0("daily_tables_batch_",i,".rds")
    ),
    compress = "xz", compression = 9L
  )
}

