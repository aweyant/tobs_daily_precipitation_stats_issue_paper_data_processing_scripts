library(tidyverse)

conus_states <- c('AL','AZ','AR','CA','CO','CT','DE','DC','FL','GA','ID','IL','IN',
            'IA','KS','KY','LA','ME','MD','MA','MI','MN','MS','MO','MT','NE',
            'NV','NH','NJ','NM','NY','NC','ND','OH','OK','OR','PA','RI',
            'SC','SD','TN','TX','UT','VT','VA','WA','WV','WI','WY')
phr_df <- read_delim(
  file.path("", "home", "alexander",
            "data", "metadata", "publication-history-report",
            "phr.psv", "phr202304.psv")) %>%
  rename_with(.fn = tolower, .cols = everything()) %>%
  filter(!is.na(ghcnd_id) & element == "PRECIP" & frequency == "DAILY") %>%
  #filter(ghcnd_id %in% unique(ghcnd_df$ghcnd_id)) %>%
  select(ghcnd_id, begin_date, end_date, time_of_obs, nws_clim_div) %>%
  mutate(across(.cols = ends_with("_date"), .fns = lubridate::mdy)) %>%
  unique() %>%
  mutate(end_date = if_else(end_date >= lubridate::today(), lubridate::today(), end_date),
         record_length = difftime(end_date, begin_date, units = "days")) %>%
  arrange(begin_date) %>%
  group_by(ghcnd_id) %>%
  summarize(across(.cols = c(nws_clim_div, end_date), .fns = last),
            begin_date = first(begin_date),
            record_length = sum(record_length), .groups = "drop") %>%
  filter(record_length >= 60*365.25,
         !is.na(nws_clim_div))

mshr_df <- read_delim(
  delim = "|",
  file = file.path("", "home","alexander",
                   "data","observations",
                   "ghcn-daily","metadata", "mshr_enhanced.psv")) %>%
  mutate(
    across(.cols = c(lat,lon), .fns = as.numeric)
    ) %>%
  mutate(
    across(.cols = c(begin_date, end_date),
           .fns = \(d){lubridate::ymd(d)},
           .names = {"{.col}_mshr"}),
    .keep = "unused", .before = 1
  ) %>%
  mutate(
    across(.cols = where(is.character), .fns = str_trim)
  ) %>%
  group_by(ghcnd_id) %>%
  summarize(
    begin_date_mshr = min(begin_date_mshr),
    end_date_mshr = max(end_date_mshr),
    across(c(state,elev_ground,platform,lat,lon,station_status),last),
    .groups = "drop"
  )

meta_df <- left_join(
  phr_df %>% rename_with(.cols = ends_with("date"), .fn = \(nm){paste0(nm,"_phr")}),
  mshr_df,
  by = "ghcnd_id") %>%
  filter(
    state %in% conus_states
  ) %>%
  mutate(begin_date = pmax(begin_date_phr, begin_date_mshr),
         end_date = pmin(end_date_phr, end_date_mshr),
         record_length = difftime(end_date, begin_date, units = "days"),
         record_length_yr = as.numeric(record_length)/365.25,
         .before = 2) %>%
  filter(record_length_yr >= 60) %>%
  filter(!(station_status) %in% c("CLOSED", "ABANDONNED"))
  

write_csv(x = meta_df,
          file = file.path("", "home", "alexander", "data",
                           "observations",
                           "ghcn-daily", "subset-descriptions",
                           "ghcnd-open-us-60y.csv"))
