aggregate_ghcnh_to_daily = function(
    df, tobs,
    vars_to_aggregate = c("precipitation", "temperature"),
    agg_funs = list(
      total = \(x) {
        ifelse(all(is.na(x)), NA_real_, sum(x, na.rm=TRUE))
        },
      max = \(x) {
        ifelse(all(is.na(x)), NA_real_, max(x, na.rm=TRUE))
      },
      min = \(x) {
        ifelse(all(is.na(x)), NA_real_, min(x, na.rm=TRUE))
        }
      )
    ) {
  df %>%
    mutate(
      Date_local_agg = if_else(
        Hour_local > tobs, Date_local + days(1), Date_local)
      ) %>%
    group_by(Date_local_agg) %>%
    summarize(
      n_hourly_obs = n(),
      dplyr::across(.cols = tidyselect::any_of(vars_to_aggregate),
                    .fns = agg_funs)
    ) %>%
    ungroup() %>%
    mutate(date = Date_local_agg)
}
