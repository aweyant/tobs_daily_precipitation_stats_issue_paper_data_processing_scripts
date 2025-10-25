pacman::p_load(tidyverse, lutz, here, future, furrr, RcppRoll)

source(here("point", "ghcnh","standardize_ghcnh_to_hourly.R"))
#source(here("point", "ghcnh", "aggregate_ghcnh_to_daily_fast.R"))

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

#future::plan(strategy = multisession, workers = 12)
for(index in seq_along(files_v)) {
  fl <- files_v[index]
  cur_id <- str_split_i(fl, "_", i = 2)
  print(paste0("index ", index, "; ", cur_id))
  
  tbl <- fl %>%
    fst::read_fst() %>% 
    standardize_ghcnh_to_hourly()
  
  df <- tbl$hourly_obs[[1]]
  
  #df_24hr <-
  df %>%
    arrange(datetime_local) %>%
    mutate(
      window_dur_24hr = difftime(datetime_local, lag(datetime_local,24),
                                 units = c("hours")),
      precip_24hr = RcppRoll::roll_sum(
        precipitation,
        n = 24,
        align = "right",
        na.rm = TRUE,
        fill = c(NA,NA,NA)),
      tmax_24hr = RcppRoll::roll_max(
        temperature,
        n = 24,
        align = "right",
        na.rm = TRUE,
        fill = c(NA,NA,NA)),
      tmin_24hr = RcppRoll::roll_min(
        temperature,
        n = 24,
        align = "right",
        na.rm = TRUE,
        fill = c(NA,NA,NA)),
      .before = 2
    ) %>%
    filter(window_dur_24hr > hours(23) & window_dur_24hr < hours(25)) %>%
    #df_24hr_dly <-
    left_join(
      #df_24hr,
      weatherAndClimatePlots::clean_raw_ghcnd_to_standard(
        read_csv(
          file.path(
            "", "home", "alexander",
            "data", "observations", "ghcn-daily", "subsets",
            "open-wus-precip-over-60y",
            paste0(cur_id, ".csv")
          ),
          col_types = cols()
        )
      ) %>%
        rename("Date_local" = "date", "precip_daily" = "precip") %>%
        mutate(
          precip_daily_lag = lag(precip_daily),
          precip_daily_lead = lead(precip_daily)
        ) %>%
        select(Date_local, starts_with("precip_daily")),
      by = "Date_local"
    ) %>%
    #df_24hr_dly %>%
    mutate(
      precip_daily_best_match = pmap_dbl(
        .l = list(precip_24hr, precip_daily_lag, precip_daily, precip_daily_lead),
        .f = \(tot, yesterday, today, tomorrow) {
          if(is.na(tot) || all(is.na(c(yesterday,today,tomorrow)))) {
            return(NA_real_)
          }
          c(yesterday,today,tomorrow)[
            which.min(abs(tot - c(yesterday,today,tomorrow)))
          ]
        }
      )
    ) %>%
    mutate(wy_local = if_else(Month_local >= 9, Year_local + 1, Year_local)) %>%
    filter(precip_daily > 0 | precip_daily_lag > 0 | precip_daily_lead > 0) %>%
    group_by(wy_local, Hour_local) %>%
    summarize(
      cor_dly = if_else(
        !all(is.na(precip_24hr * precip_daily_best_match)),
        cor(precip_24hr, precip_daily_best_match,
            use = "pairwise.complete"),
        NA_real_
      ),
      .groups = "drop"
    ) %>%
    group_by(wy_local) %>%
    filter(cor_dly == max(cor_dly)) %>%
    filter(row_number() == 1) %>%
    ungroup() %>%
    mutate(Hour_local = if_else(cor_dly < 0.95, lead(Hour_local), Hour_local)) %>%
    rename("tobs_ghcnh_pr"="Hour_local") %>%
    mutate(ghcnd_id = cur_id, .before = 1) %>%
    {
      if(index == 1) {
        write_csv(
          x = (.),
          file = file.path("", "home", "alexander", "Documents", "research-projects",
                           "tobs_precip_stats",
                           "data", "processed_output",
                           "tobs_ghcnh_pr_shift_allowed.csv"),
          append = FALSE
        )
      }
      write_csv(
        x = (.),
        file = file.path("", "home", "alexander", "Documents", "research-projects",
                         "tobs_precip_stats",
                         "data", "processed_output",
                         "tobs_ghcnh_pr_shift_allowed.csv"),
        append = TRUE
      )
    }
}