# This script makes it so that hourly precipitation measuredi n the first thirty
#' minutes of an hour is attributed to the previous hour. This is not particulary
#' important, but is included to improve doubts about the T-Obs identification
#' system based on hourly data. The potential issue with attributed observations
#' to the hour they are taken is that the estimated T-Obs, even if estimated 
#' well (with little certainty) may be ~55 minutes off of the actual clock time,
#' in the case that hourly obs are taken in miute 55 of the hour.
#' 
#' This change was folded into the standardize_ghcnh_to_hourly.R script after 
#' over a thousand files were already processed.

library(tidyverse);library(fst)

files = list.files(
  file.path(
    '', 'home', 'alexander',
    'data', 'observations',
    'ghcn-hourly', 'processed_subsets',
    'ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y',
    'standardized_hourly'
  ),
  full.names = TRUE
)

for(fl in files) {
  read_fst(fl) %>%
    mutate(
      datetime_standardized = if_else(
        Minute_local <= 30,
        round(datetime_local, units = "hours"),
        round(datetime_local + hours(30), units = "hours")
      ),
      Date_standardized = as_date(datetime_standardized),
      Year_standardized = lubridate::year(datetime_standardized),
      Month_standardized = lubridate::month(datetime_standardized),
      Day_standardized = lubridate::day(datetime_standardized),
      Hour_standardized = lubridate::hour(datetime_standardized),
      Minute_standardized = lubridate::minute(datetime_standardized),
      .before = 1, .keep = "unused"
    ) %>%
    write_fst(path = fl)
}