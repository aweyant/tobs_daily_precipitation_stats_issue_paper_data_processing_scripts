library(tidyverse)
conus_states <- c('AL','AZ','AR','CA','CO','CT','DE','DC','FL','GA','ID','IL','IN',
                  'IA','KS','KY','LA','ME','MD','MA','MI','MN','MS','MO','MT','NE',
                  'NV','NH','NJ','NM','NY','NC','ND','OH','OK','OR','PA','RI',
                  'SC','SD','TN','TX','UT','VT','VA','WA','WV','WI','WY')

# Superset description ----------------------------------------------------
set_desc_df <- read_csv(
  file.path(
    "","home","alexander",
    "data","observations","ghcn-daily","subset-descriptions",
    "ghcnd-open-us-60y-qc-all-season-integrity-30y.csv"
  )
)


# Publication history info ------------------------------------------------
phr_tbl <- read_delim(
  file.path("", "home", "alexander",
            "data", "metadata", "publication-history-report",
            "phr.psv", "phr202304.psv")) %>%
  rename_with(.fn = tolower, .cols = everything()) %>%
  filter(!is.na(ghcnd_id) & element == "PRECIP" & frequency == "HOURLY") %>%
  filter(ghcnd_id %in% unique(set_desc_df$ghcnd_id)) %>%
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
  mutate(record_length_years = as.integer(record_length) / 365.25) %>%
  filter(record_length_years >= 20,
         !is.na(nws_clim_div))

# MSHR Info ---------------------------------------------------------------
mshr_tbl <- read_delim(
  file.path("", "home", "alexander", "data", "observations", "ghcn-daily",
            "metadata", "mshr_enhanced.psv"),
  delim = "|"
  ) %>%
  mutate(across(everything(), stringr::str_trim),
         across(c(lat,lon,elev_ground), as.numeric),
         across(c(begin_date, end_date), lubridate::ymd)) %>%
  group_by(ghcnd_id) %>%
  filter(row_number() == n()) %>%
  ungroup()


# All info combined -------------------------------------------------------
meta_tbl <- left_join(
  phr_tbl,
  mshr_tbl %>% select(ghcnd_id,name_principle,state,lat,lon,elev_ground),
  by = "ghcnd_id") %>%
  filter(state %in% conus_states)

write_csv(x = meta_tbl,
          file = file.path("", "home", "alexander", "data",
                           "observations",
                           "ghcn-hourly", "subset-descriptions",
                           "ghcnh-20y-ghcnd-open-us-60y-qc-all-season-integrity-30y.csv"))
