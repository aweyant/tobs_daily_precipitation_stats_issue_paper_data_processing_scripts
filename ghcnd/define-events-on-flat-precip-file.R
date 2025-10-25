pacman::p_load(tidyverse, fst, events, furrr)


# Define helper function --------------------------------------------------
fun_event_helper <- function(df, thresh) {
  df %>%
    {
      mutate(
        create_events_from_vector(v = (.)$precip,
                                  threshold = thresh)$event_summaries_df %>%
          filter(!length_uncertain) %>%
          as_tibble(),
        start_date = (.)$date[start_index],
        .keep = "unused", .before = 1) %>%
        mutate(total = magnitude + length * thresh) %>%
        select(-length_uncertain)
    }
}

fun_event_helper_safe <- safely(#mean
  .f = fun_event_helper
  )


# Load data ---------------------------------------------------------------
precip_valid_epochs_df <- read_csv(file = file.path(
    "","home", "alexander", "data", "observations", "ghcn-daily",
    "subset-descriptions", "open-wus-precip-over-60y-with-all-month-integrity.csv"
    )) %>% pivot_longer(cols = starts_with("epoch"),
               names_prefix = "epoch",
               names_to = "epoch",
               values_to = "valid") %>%
  mutate(epoch = as.numeric(epoch)) %>%
  arrange(epoch) %>%
  mutate(epoch = factor(epoch)) %>%
  filter(valid) %>%
  select(ghcnd_id, epoch)


dly_precip_tbl <- read_fst(
  path = file.path("", "home", "alexander", "data", "observations",
                   "ghcn-daily", "subsets",
                   "open-wus-precip-over-60-yr-with-all-month-integrity",
                   "daily_precip_flat.fst")) %>%
  group_by(ghcnd_id, name, latitude, longitude, elevation) %>%
  mutate(
    univ_threshold = quantile(precip[which(!is.na(precip) & precip > 0.3)], probs = 0.75)
  ) %>%
  ungroup() %>%
  group_by(ghcnd_id, name, latitude, longitude, elevation, univ_threshold, epoch) %>%
  nest(.key = "dly_precip_obs") %>%
  ungroup() %>%
  right_join(
    precip_valid_epochs_df, by = c("ghcnd_id", "epoch")
  )


# Define thresholds on each epoch -----------------------------------------
dly_precip_tbl <- dly_precip_tbl %>%
  mutate(
    n_valid_days = map_int(
      .x = dly_precip_obs,
      .f = \(df) {
        sum(!is.na(df$precip))
      }),
    threshold = map_dbl(
      .x = dly_precip_obs,
      .f = \(df) {
        df %>% filter(!is.na(precip) & precip > 0.3)%>% pull(precip) %>%
          quantile(prob = 0.75)
      })
  )

# Define events on an epoch-unaware threshold ----------------------------
future::plan(strategy = multicore, workers = 16)
dly_precip_tbl <- dly_precip_tbl %>%
  mutate(
    events = furrr::future_pmap(
      .l = list(dly_precip_obs, univ_threshold),
      .f = fun_event_helper
    )
  )


# non-parametric descriptions of events -----------------------------------
dly_precip_tbl <- dly_precip_tbl %>%
  mutate(
    n_events = map_int(.x = events,
                       #.f = \(df) {safely(nrow, otherwise = NA_integer_)(df)},
                       .f = nrow),
    mean_annual_n_events = n_events/(n_valid_days/365.25)
  )


# Save --------------------------------------------------------------------
dly_precip_tbl %>%
  select(ghcnd_id, name, latitude, longitude, elevation, epoch, univ_threshold,
         n_valid_days, n_events, mean_annual_n_events, events) %>%
  write_rds(
    file = file.path("", "home", "alexander", "data", "observations",
                     "ghcn-daily", "subsets",
                     "open-wus-precip-over-60-yr-with-all-month-integrity",
                     "precip_events_nested.rds")
  )

dly_precip_tbl %>%
  select(ghcnd_id, name, latitude, longitude, elevation, epoch, univ_threshold,
         n_valid_days, n_events, mean_annual_n_events, events) %>%
  unnest(events) %>%
  write_fst(
    path = file.path("", "home", "alexander", "data", "observations",
                     "ghcn-daily", "subsets",
                     "open-wus-precip-over-60-yr-with-all-month-integrity",
                     "precip_events_flat.fst")
  )

dly_precip_tbl %>%
  select(ghcnd_id, name, latitude, longitude, elevation, epoch, univ_threshold,
         n_valid_days, n_events, mean_annual_n_events) %>%
  write_fst(
    path = file.path("", "home", "alexander", "data", "observations",
                     "ghcn-daily", "subsets",
                     "open-wus-precip-over-60-yr-with-all-month-integrity",
                     "precip_events_overview.fst")
  )



