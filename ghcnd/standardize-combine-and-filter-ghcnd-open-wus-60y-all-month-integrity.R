pacman::p_load(tidyverse, weatherAndClimateUtils, weatherAndClimatePlots, fst,
               furrr)


# Epoch-definition table --------------------------------------------------
epoch_length = 30
minimum_proportion_to_keep_month = 0.9
months_to_qc_check = 1:12#c(10,11,12,1,2,3)
minimum_valid_years_to_keep_epoch = 25
  
epoch_df <- tibble(
  wy = seq(from = year(today()), to = 1750, by = -1)) %>%
  mutate(
    epoch = factor(rep(seq(from = year(today()), to = 1750, by = -epoch_length),
                       each = epoch_length)[1:n()])
  )


# Loading the data in as a flat table -------------------------------------
fls <- list.files(file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-daily",
  "subsets", "open-wus-precip-over-60y"),
  pattern = "*csv", full.names = TRUE)

#fls <- grep(x = fls, pattern = "USW00023188", value = TRUE)

future::plan(strategy = "multisession", workers = 12)
dly_weather_df <- furrr::future_map(.x = fls, .f = \(f) {
  f %>%
    read_csv(col_types = cols()) %>%
    weatherAndClimatePlots::clean_raw_ghcnd_to_standard() %>%
    select(any_of(
      c("station", "name", "latitude", "longitude", "elevation", "date",
        "precip", "prcp_attributes_4")
      )
      )
  }
  ) %>%
  bind_rows() %>%
  rename("ghcnd_id" = "station", "precip_tobs" = "prcp_attributes_4")


# Nesting the table -------------------------------------------------------
dly_weather_tbl <- dly_weather_df %>%
  group_by(ghcnd_id, name, latitude, longitude, elevation) %>%
  nest(.key = "dly_precip_obs") %>%
  ungroup() %>%
  mutate(
    dly_precip_obs = map(
      .x = dly_precip_obs,
      .f = \(df) {
        tibble(
          date = seq.Date(from = min(df$date),
                          to = max(df$date),
                          by = '1 day')) %>%
          left_join(df, by = "date")
      })
  )


# Adding epoch information ------------------------------------------------
dly_weather_tbl <- dly_weather_tbl %>%
  mutate(
    dly_precip_obs = map(
      .x = dly_precip_obs,
      .f = \(df) {
        df %>%
          mutate(
            year = year(date),
            month = month(date),
            wy = if_else(month >= 10, year + 1, year)
          ) %>%
          left_join(
            epoch_df, by = "wy"
          )
      })
  )


# Summarizing the tables --------------------------------------------------
dly_weather_tbl <- dly_weather_tbl %>%
  mutate(
    monthly_precip_obs_inv = map(
      .x = dly_precip_obs,
      .f = \(df) {
        df %>%
          group_by(wy, month) %>%
          summarize(
            epoch = last(epoch),
            prop_monthly_nonmissing_obs = sum(!is.na(precip))/n(),
            .groups = "drop"
          )
      }
    )
  ) %>%
  mutate(
    epochal_precip_obs_inv = map(
      .x = monthly_precip_obs_inv,
      .f = \(df) {
        df %>%
          group_by(epoch, month) %>%
          summarize(
            n_good_months = sum(prop_monthly_nonmissing_obs > minimum_proportion_to_keep_month),
            prop_good_months = sum(prop_monthly_nonmissing_obs > minimum_proportion_to_keep_month)/n(),
            .groups = "drop"
            )
          }
      )
    ) %>%
  mutate(
    epochs_valid = map(
      .x = epochal_precip_obs_inv,
      .f = \(df) {
        df %>%
          filter(month %in% months_to_qc_check) %>%
          group_by(epoch) %>%
          summarize(
            n_distinct_months = length(unique(month)),
            # n_distinct_wys = length(unique(wy)),
            epoch_good = all(n_good_months > 25) & (n_distinct_months == length(months_to_qc_check))
            # all(prop_good_months > 25/30) &
            #   (n_distinct_months == length(months_to_qc_check)) &
            #   (n_distinct_wys >= 25)
          )
      }
    )
  )

# Check which stations are valid in the latest two epochs -----------------
dly_weather_tbl %>%
  select(ghcnd_id,name,latitude,longitude,elevation,epochs_valid) %>%
  unnest(epochs_valid) %>%
  arrange(epoch) %>%
  pivot_wider(
    values_from = epoch_good,
    names_from = epoch,
    names_prefix = "epoch"
  ) %>%
  mutate(
    across(.cols = c(-ghcnd_id,-name,-latitude,-longitude,-elevation),
           .fn = \(x) {if_else(is.na(x), FALSE, x)})
  ) %>%
  filter(epoch2025, epoch1995) %>%
  {
    selected_ids <- (.)$ghcnd_id
    dly_weather_tbl %>%
      select(ghcnd_id, name, latitude, longitude, elevation, dly_precip_obs) %>%
      filter(ghcnd_id %in% selected_ids) %>%
      unnest(dly_precip_obs) %>%
      # write_csv(
      #   file = file.path("", "home", "alexander", "data", "observations",
      #                    "ghcn-daily", "subsets",
      #                    "open-wus-precip-over-60-yr-with-all-month-integrity",
      #                    "daily_precip_flat.fst")
      # )
      write_fst(
        path = file.path("", "home", "alexander", "data", "observations",
                         "ghcn-daily", "subsets",
                         "open-wus-precip-over-60-yr-with-all-month-integrity",
                         "daily_precip_flat_with_tobs.fst")
      )
    # dly_weather_tbl %>%
    #   select(ghcnd_id, name, latitude, longitude, elevation#, dly_precip_obs
    #          ) %>%
    #   filter(ghcnd_id %in% selected_ids) %>%
    #   ggplot(
    #     aes(x = elevation)) +
    #   geom_histogram()
    write_csv(
      x = (.),
      file = file.path(
        "","home", "alexander", "data", "observations", "ghcn-daily",
        "subset-descriptions", "open-wus-precip-over-60y-with-all-month-integrity_with_tobs.csv"
      )
    )
  }
