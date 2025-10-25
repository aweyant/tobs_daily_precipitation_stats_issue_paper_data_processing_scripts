pacman::p_load(tidyverse, lutz, here, future, furrr, fst)

files_v <- list.files(
  file.path(
    "","home", "alexander", "data", "observations", "ghcn-hourly",
    "processed_subsets",
    "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y",
    "standardized_hourly_with_24hr_totals"),
  pattern = "*fst",
  full.names = TRUE
)

dly_path_1 <- file.path("", "home", "alexander",
                       "data", "observations", "ghcn-daily", "subsets",
                       "open-us-precip-over-60y", "raw_files")
dly_path_2 <- file.path("", "home", "alexander",
                       "data", "observations", "ghcn-daily", "subsets",
                       "open-wus-precip-over-60y")

for(index in seq_along(files_v)) {
  fl <- files_v[index]
  cur_id <- gsub(x = basename(fl), pattern = ".fst", replacement = "")
  print(paste0("index ", index, "; ", cur_id))
  
  
  #df_24hr <-
  as_tibble(read_fst(fl)) %>%
    left_join(
        #df_24hr,
        weatherAndClimatePlots::clean_raw_ghcnd_to_standard(
          read_fst(
            ifelse(
              file.exists(
                file.path(
                  dly_path_1, paste0(cur_id, ".fst")
                )
              ),
              file.path(dly_path_1, paste0(cur_id, ".fst")),
              file.path(dly_path_2, paste0(cur_id, ".fst"))
            )
          )
        ) %>%
          rename("Date_standardized" = "date", "precip_daily" = "precip") %>%
          mutate(
            precip_daily_lag = lag(precip_daily),
            precip_daily_lead = lead(precip_daily)
          ) %>%
          select(Date_standardized, starts_with("precip_daily")),
        by = "Date_standardized"
      ) %>%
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
    mutate(wy_standardized = if_else(Month_standardized >= 9, Year_standardized + 1, Year_standardized)) %>%
    filter(precip_daily > 0 | precip_daily_lag > 0 | precip_daily_lead > 0) %>%
    group_by(wy_standardized, Hour_standardized) %>%
    summarize(
      cor_dly = if_else(
        !all(is.na(precip_24hr * precip_daily_best_match)),
        cor(precip_24hr, precip_daily_best_match,
            use = "pairwise.complete"),
        NA_real_
      ),
      .groups = "drop"
    ) %>%
    group_by(wy_standardized) %>%
    filter(cor_dly == max(cor_dly)) %>%
    filter(row_number() == 1) %>%
    ungroup() %>%
    mutate(Hour_standardized = if_else(cor_dly < 0.95, lead(Hour_standardized), Hour_standardized)) %>%
    rename("tobs_ghcnh_pr"="Hour_standardized") %>%
    mutate(ghcnd_id = cur_id, .before = 1) %>%
    {
      if(index == 1) {
        write_csv(
          x = (.),
          file = file.path("", "home", "alexander", "Documents", "research-projects",
                           "tobs_precip_stats",
                           "data", "processed_output",
                           "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y",
                           "tobs_ghcnh_pr_shift_allowed.csv"),
          append = FALSE
        )
      }
      write_csv(
        x = (.),
        file = file.path("", "home", "alexander", "Documents", "research-projects",
                         "tobs_precip_stats",
                         "data", "processed_output",
                         "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y",
                         "tobs_ghcnh_pr_shift_allowed.csv"),
        append = TRUE
      )
    }
}