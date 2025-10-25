Mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

temp_obs_varnames <- c(
  "temperature", "temperature_Measurement_Code",
  "temperature_Quality_Code", "temperature_Report_Type",
  "temperature_Source_Code", "temperature_Source_Station_ID"
)
precip_obs_varnames <- c(
  "precipitation", "precipitation_Measurement_Code",
  "precipitation_Quality_Code", "precipitation_Report_Type",
  "precipitation_Source_Code", "precipitation_Source_Station_ID")

standardize_ghcnh_to_hourly <- function(df) {
  df %>%
    as_tibble() %>%
    select(Station_ID, Station_name, Year, Month, Day, Hour, Minute,
           Latitude, Longitude, Elevation,
           any_of(precip_obs_varnames), any_of(temp_obs_varnames)) %>%
    mutate(
      datetime_utc = lubridate::ymd_hm(
        paste0(Year, "-", Month, "-", Day, " ", Hour, ":", Minute)
      )
    ) %>%
    mutate(across(
      .cols = ends_with("Code"),
      .fns = as.character
    )) %>%
    group_by(
      Station_ID, Station_name, Latitude, Longitude, Elevation
    ) %>%
    nest(.key = "hourly_obs") %>%
    ungroup() %>%
    mutate(
      local_tz = lutz::tz_lookup_coords(lat = Latitude, lon = Longitude)
    ) %>%
    mutate(
      hourly_obs = pmap(
        .l = list(hourly_obs, local_tz),
        .f = \(df, tzone) {
          df %>%
            mutate(
              datetime_local = lubridate::with_tz(
                time = datetime_utc, tz = tzone
              ),
              Year_local = lubridate::year(datetime_local),
              Month_local = lubridate::month(datetime_local),
              Day_local = lubridate::day(datetime_local),
              Hour_local = lubridate::hour(datetime_local),
              Minute_local = lubridate::minute(datetime_local),
              Date_local = lubridate::as_date(datetime_local),
              .before = 1
            ) %>%
            group_by(Year_local, Month_local) %>%
            mutate(
              routine_obs_minute = Mode(Minute_local)
            ) %>%
            ungroup() %>%
            filter(Minute_local == routine_obs_minute) %>%
            mutate(
              datetime_standardized = if_else(
                Minute_local <= 30,
                round(datetime_local, units = "hours"),
                round(datetime_local + minutes(30), units = "hours")
              ),
              Date_standardized = as_date(datetime_standardized),
              Year_standardized = lubridate::year(datetime_standardized),
              Month_standardized = lubridate::month(datetime_standardized),
              Day_standardized = lubridate::day(datetime_standardized),
              Hour_standardized = lubridate::hour(datetime_standardized),
              Minute_standardized = lubridate::minute(datetime_standardized),
              .before = 1, .keep = "unused"
            )
        }
      )
    )
}
