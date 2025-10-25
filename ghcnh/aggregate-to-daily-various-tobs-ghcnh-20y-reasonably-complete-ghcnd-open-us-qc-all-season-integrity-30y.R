library(tidyverse); library(fst)
subset_desc_df <- read_csv(
  file.path(
    "","home","alexander","data","observations","ghcn-hourly",
    "subset-descriptions",
    "ghcnh-20y-ghcnd-open-us-60y-qc-all-season-integrity-30y.csv")) %>%
  unique()

ghcnh_standardized_input_path <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-hourly",
  "processed_subsets", "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y",
  "standardized_hourly"
)

ghcnd_aggregated_output_path <- 
  file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-hourly",
    "processed_subsets", "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y",
    "standardized_hourly_with_24hr_totals"
  )

fls <- list.files(
  ghcnh_standardized_input_path, full.names = TRUE
)

for(fl in fls) {
  outfile_name <- str_split_i(fl,"/",-1)
  print(paste0("Processing file no. ", which(fls == fl),": ", outfile_name))
  read_fst(fl) %>% 
    as_tibble() %>%
    arrange(datetime_standardized) %>%
    mutate(
      window_dur_24hr = difftime(datetime_standardized,
                                 lag(datetime_standardized,24),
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
    write_fst(
      path = file.path(ghcnd_aggregated_output_path, outfile_name)
    )
  # Once aggregation is completed, remove the original file. No information is 
  #' lost. The new file is the same as the old one, except for the additional 
  #' columns.
  if(file.exists(file.path(ghcnd_aggregated_output_path, outfile_name))) {
    file.remove(fl)
    }
}
