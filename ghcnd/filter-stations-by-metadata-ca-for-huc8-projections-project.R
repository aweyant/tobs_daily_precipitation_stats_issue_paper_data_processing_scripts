pacman::p_load(tidyverse)

# Station filtering parameters --------------------------------------------
filter_by_current_open_closed_status = TRUE
precip_req_n_year = 60
lon_lat_bbox <- list(lon_lims = c(-124.763068,-109.045223),
                     # WA (western ext), # AZ (eastern ext)
                     lat_lims = c(31.332177, 49.002494)
                     # AZ (southern ext), # WA (northern ext)
                     )

# Load file ---------------------------------------------------------------
ghcnd_metadata_tbl <- read_rds(
  file = file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-daily", "metadata", "combined_metadata.rds")) %>%
  mutate(across(.cols = c(lat,lon,elev_ground), .fns = as.numeric)) %>%
  mutate(
    precip_record_length_n_year = 1 + end_date_PRCP - begin_date_PRCP
  )


# Perform filtering -------------------------------------------------------
temp_tbl <- ghcnd_metadata_tbl %>%
  {
    if(filter_by_current_open_closed_status) filter((.), station_status == "OPEN")
    else (.)
  } %>%
  {
    if(!is.null(lon_lat_bbox))
    {filter((.),
            lat >= lon_lat_bbox$lat_lims[1], lat <= lon_lat_bbox$lat_lims[2],
            lon >= lon_lat_bbox$lon_lims[1], lon <= lon_lat_bbox$lon_lims[2])}
    else (.)
  } %>%
  {
    if(!is.null(precip_req_n_year)) filter((.), precip_record_length_n_year >= precip_req_n_year)
    else (.)
  } %>%
  select(ghcnd_id, name_principle, elev_ground, lon, lat, st_begin_date, st_end_date, begin_date_PRCP, end_date_PRCP, precip_record_length_n_year)


# View geogrpahical distribution of stations ------------------------------
# patchwork::wrap_plots(
#   temp_tbl %>% ggplot(aes(x = lon, y = lat)) + geom_point(),
#   temp_tbl %>% ggplot(aes(x = elev_ground)) + geom_histogram() +
#     labs(x = "Elevation [ft]"),
#   ncol = 2
# )

# Save the favored stations for download ----------------------------------
write_csv(x = temp_tbl,
          file = file.path(
            "", "home", "alexander",
            "data", "observations", "ghcn-daily",
            "subset-descriptions", "open-wus-precip-over-60y.csv"))


