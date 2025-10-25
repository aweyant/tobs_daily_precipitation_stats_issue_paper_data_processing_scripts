Mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

ghcnh_tbl <- read_fst(
  file.path("", "home", "alexander",
            "data", "observations",
            "ghcn-hourly", "subsets",
            "ghcnd-open-wus-precip-over-60y-with-all-month-integrity",
            "GHCNh_USW00023188_por.fst")) %>%
  as_tibble() %>%
  mutate(
    across(.cols = c(Year, Month, Day, Hour, Minute, precipitation),
           .fns = as.numeric)
  ) %>%
  mutate(
    datetime = ymd_hm(paste0(Year,"-", Month,"-", Day," ", Hour,":", Minute))
  )

ghcnh_subset_tbl <- ghcnh_tbl %>%
  filter(Year %in% c(1930:1931, 1948, 2024))

ghcnh_subset_tbl$remarks_Report_Type %>% unique()

# Are report types specified? ---------------------------------------------
ghcnh_subset_tbl %>%
  select(Year, Month, Day, Hour, Minute,
         datetime,
         precipitation,
         precipitation_Measurement_Code, precipitation_Quality_Code,
         precipitation_Report_Type, precipitation_Source_Code |
           contains("remarks")) %>%
  select(-remarks) %>%
  filter(as_date(datetime) == ymd("1948-10-18")) %>%
  unique() %>%
  kableExtra::kbl() %>%
  kableExtra::kable_classic_2()

# In 1948, only precipitation_Report_Type	and precipitation_Source_Code were
#' given.
ghcnh_subset_tbl %>%
  select(Year, Month, Day, Hour, Minute,
         datetime,
         precipitation,
         precipitation_Measurement_Code, precipitation_Quality_Code,
         precipitation_Report_Type, precipitation_Source_Code |
           contains("remarks")) %>%
  select(-remarks) %>%
  filter(as_date(datetime) == ymd("2024-01-22")) %>%
  unique() %>%
  kableExtra::kbl() %>%
  kableExtra::kable_classic_2()
#' As of 2024, most other fields are given, including:
#' precipitation_Measurement_Code	precipitation_Quality_Code
#' precipitation_Report_Type	precipitation_Source_Code	remarks_Measurement_Code
#' remarks_Quality_Code	remarks_Report_Type	remarks_Source_Code

# Are 24 totals given by default?
ghcnh_subset_tbl %>%
  select(Year, Month, Day, Hour, precipitation_24_hour) %>%
  filter(!is.na(precipitation_24_hour)) %>%
  unique()
#' In general, NO
# As of 2024, 24 precip totals are explicitly reported at hours 11 and 12 when
# it is nonzero, but at no other times.

#' Can hourly precip totals be obtained by taking max in the hour?
ghcnh_subset_tbl %>%
  group_by(Year, Month) %>%
  mutate(routine_minute = Mode(Minute)) %>%
  ungroup() %>%
  filter(Minute == routine_minute) %>%
  filter(as_date(datetime) == ymd("2024-01-22")) %>%
  select(Year, Month, Day, Hour, Minute,
         datetime,
         precipitation,
         precipitation_Measurement_Code, precipitation_Quality_Code,
         precipitation_Report_Type, precipitation_Source_Code |
           contains("remarks")) %>%
  select(-remarks) %>%
  kableExtra::kbl() %>%
  kableExtra::kable_classic_2()

ghcnh_subset_tbl %>%
  group_by(Year, Month) %>%
  mutate(routine_minute = Mode(Minute)) %>%
  ungroup() %>%
  filter(Minute == routine_minute) %>%
  filter(as_date(datetime) == ymd("1948-10-18")) %>%
  select(Year, Month, Day, Hour, Minute,
         datetime,
         precipitation,
         precipitation_Measurement_Code, precipitation_Quality_Code,
         precipitation_Report_Type, precipitation_Source_Code |
           contains("remarks")) %>%
  select(-remarks) %>%
  kableExtra::kbl() %>%
  kableExtra::kable_classic_2()
# YES, but taking the most common minute of observation in a month is much
#' quicker. This just has the downside of introducing "stitches" when practices
#' change.
  
  
