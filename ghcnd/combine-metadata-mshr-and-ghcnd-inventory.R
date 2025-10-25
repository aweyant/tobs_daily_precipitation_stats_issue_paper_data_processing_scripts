pacman::p_load(tidyverse)

mshr_tbl <- readr::read_delim(
  file = file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-daily", "metadata", "mshr_enhanced.psv"),
  delim = "|") %>%
  mutate(across(.cols = everything(), .fns = stringr::str_trim)) %>%
  mutate(
    across(.cols = c(begin_date, end_date), .fns = lubridate::ymd),
    # end_date = if_else(station_status == "CLOSED",
    #                    end_date,
    #                    lubridate::ymd(lubridate::today())),
    station_status = if_else(station_status == "CLOSED", "ClOSED", "OPEN")
  ) %>% 
  group_by(ghcnd_id) %>%
  mutate(
    across(.cols = c(station_status, name_principle, name_principle_short, state, county,
                     elev_ground, lat, lon, platform),
           .fns = last,
           .names = "present_{.col}"),
    st_begin_date = min(begin_date, na.rm = TRUE),
    st_end_date = max(end_date, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  {
    grouping_cols <- c("ghcnd_id", "st_begin_date", "st_end_date",
                       grep(x = names((.)), pattern = "present", value = TRUE))
    group_by((.), across(all_of(grouping_cols)))
  } %>%
  nest(.key = "history") %>%
  ungroup() %>%
  rename_with(.cols = starts_with("present"),
              .fn = \(str) {
                gsub(x = str, pattern = "present_", replacement = "")
                })


# Look at output ----------------------------------------------------------
# mshr_tbl %>% filter(
#   present_name_principle == "CASA GRANDE"
# )
# 
# mshr_tbl %>% filter(
#   present_name_principle == "CASA GRANDE") %>%
#   select(-history) %>%
#   View()
# 
# (mshr_tbl %>% filter(present_name_principle == "CASA GRANDE"))$history[[3]] %>% View()

# Load station inventory --------------------------------------------------
ghcnd_inventory_df <- readr::read_delim(
  file = file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-daily", "metadata", "ghcnd_inventory.psv"),
  delim = "|") %>%
  mutate(
    across(.cols = everything(), .fns = stringr::str_trim),
    across(.cols = c(lat,lon,begin_date,end_date), .fns = as.numeric)
  ) %>%
  pivot_wider(
    names_from = variable,
    values_from = c(begin_date, end_date),
    id_cols = c(ghcnd_id, lat, lon)
  )

ghcnd_metadata_tbl <- left_join(
  mshr_tbl, ghcnd_inventory_df %>% select(-lat,-lon), by = "ghcnd_id"
)

write_rds(
  x = ghcnd_metadata_tbl,
  file = file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-daily", "metadata", "combined_metadata.rds"))

write_csv(
  x = ghcnd_metadata_tbl %>% select(-history),
  file = file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-daily", "metadata", "combined_metadata_overview.csv"))
