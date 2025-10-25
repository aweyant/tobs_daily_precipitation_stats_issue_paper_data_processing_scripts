pacman::p_load(tidyverse, here,
               fst,
               foreach,
               doParallel
)

source(here("","point","ghcnm","fun-standardize-ghcnm.R"))
# Constants ---------------------------------------------------------------
epoch_length = 30
minimum_n_days_to_keep_season = 27
seasons_to_qc_check = c("SON", "DJF", "MAM", "JJA")

qc_desc_file <- file.path(
  "","home","alexander",
  "data","observations","ghcn-daily",
  "subsets", "open-us-precip-over-60y",
  "qc_inventory_desc.csv"
)

subset_desc_file_1 <- file.path(
  "","home","alexander",
  "data","observations","ghcn-daily",
  "subset-descriptions", "ghcnd-open-us-60y-qc-all-season-integrity-30y.csv")

subset_desc_file_2 <- file.path(
  "","home","alexander",
  "data","observations","ghcn-daily",
  "subset-descriptions", "ghcnd-open-us-60y-qc-all-season-integrity-E1965-and-E1995-and-E2025.csv")


# Epoch-definition table --------------------------------------------------
epoch_df <- tibble(
  wy = seq(from = year(today()), to = 1750, by = -1)) %>%
  mutate(
    epoch = factor(rep(seq(from = 2025, to = 1750, by = -epoch_length),
                       each = epoch_length)[1:n()])
  )


# List GHCNm from CONUS ---------------------------------------------------
ghcnm_fls <- list.files(
  file.path(
    "", "home", "alexander", "data", "observations",
    "ghcn-monthly-v4", "raw-files"
  ),
  pattern = "*csv", full.names = TRUE
)


# List GHCNd from WUS and the rest of CONUS -------------------------------
ghcnd_fls <- c(
  # CONUS, Non-WUS
  list.files(file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-daily",
    "subsets", "open-us-precip-over-60y", "raw_files"),
    pattern = "*fst", full.names = TRUE),
  # WUS
  list.files(file.path(
    "", "home", "alexander",
    "data", "observations", "ghcn-daily",
    "subsets", "open-wus-precip-over-60y"),
    pattern = "*fst", full.names = TRUE)
)

# Eliminate any duplicates
ids = gsub(x = str_split_i(ghcnm_fls, pattern = "/", i = -1), pattern = ".csv", replacement = "")
fls_df <- tibble(
  id = ids,
  ghcnm_fl = ghcnm_fls) %>% 
  left_join(
    tibble(
      id = gsub(x = str_split_i(ghcnd_fls, pattern = "/", i = -1), pattern = ".fst", replacement = ""),
      ghcnd_fl = ghcnd_fls
    ),
    by = "id"
  ) %>%
  group_by(id) %>%
  filter(row_number() == 1) %>%
  ungroup() %>%
  na.omit()


# Register parallel backend -----------------------------------------------
doParallel::registerDoParallel(cores=16)
# Loop through files ------------------------------------------------------
t_o <- Sys.time()
foreach(row = seq_len(nrow(fls_df)), .errorhandling = "pass") %do% {
  id = fls_df[row,]$id
  ghcnm_fl = fls_df[row,]$ghcnm_fl
  ghcnd_fl = fls_df[row,]$ghcnd_fl
  # Load and standardize flat precip file
  dly_pr_df <- ghcnd_fl %>%
    # Load
    read_fst() %>%
    as_tibble() %>%
    # "standardize"
    weatherAndClimatePlots::clean_raw_ghcnd_to_standard() %>%
    select(any_of(
      c("station", "name", "latitude", "longitude", "elevation", "date",
        "precip", "prcp_attributes_4")
    )
    ) %>%
    # Add column for TOBs, if this is completely missing
    {
      if(!("prcp_attributes_4" %in% names((.)))) mutate((.), prcp_attributes_4 = NA_character_)
      else .
    } %>%
    rename("ghcnd_id" = "station", "precip_tobs" = "prcp_attributes_4") %>%
    # Fill in missing dates w/ NAs; if obs are completely missing, they should
    # be counted as such
    {
      left_join(
        tibble(
          date = seq.Date(from = min((.)$date),
                          to = max((.)$date),
                          by = '1 day')),
        (.),
        by = "date"
      )
    } %>%
    mutate(
      year = year(date), month = month(date),
      wy = if_else(month >= 9, year + 1, year),
      season = case_when(
        month %in% 9:11 ~ "SON",
        month %in% c(12,1:2) ~ "DJF",
        month %in% 3:5 ~ "MAM",
        month %in% 6:8 ~ "JJA"
      )
    ) %>%
    left_join(
      epoch_df, by = "wy"
    )
  
  monthly_pr_df <- read_ghcnm(ghcnm_fl) %>%
    clean_raw_ghcnm_to_standard() %>%
    mutate(
      wy = if_else(month >= 9, year + 1, year),
      season = case_when(
        month %in% 9:11 ~ "SON",
        month %in% c(12,1:2) ~ "DJF",
        month %in% 3:5 ~ "MAM",
        month %in% 6:8 ~ "JJA"
      )
    ) %>%
    mutate(
      fails_monthly_spatial_qc = grepl(
        pattern = "S|T", x = flag_quality, perl = TRUE)
      )
  

  # Inventory of non-missing precip obs in every single month of the record
  seasonal_pr_obs_inventory <- dly_pr_df %>%
    left_join(
      monthly_pr_df %>%
        rename("precip_monthly" = "precip") %>%
        select(wy,month,precip_monthly,fails_monthly_spatial_qc),
      by = c("wy", "month")
    ) %>%
    group_by(wy, season) %>%
    summarize(
      total_pr_monthly = sum(unique(precip_monthly),na.rm = TRUE),
      total_pr_daily = sum(precip, na.rm=TRUE),
      max_pr_daily = max(precip, na.rm=TRUE),
      epoch = last(epoch),
      n_seasonally_missing_obs = sum(is.na(precip) |
                                       fails_monthly_spatial_qc |
                                       is.na(fails_monthly_spatial_qc)),
      .groups = "drop"
    ) %>%
    mutate(
      fails_max_value_present_qc = if_else(
        total_pr_monthly == 0 & total_pr_daily == 0,
        FALSE,
        (total_pr_monthly - total_pr_daily) > max_pr_daily
        ),
      fails_completeness_qc = n_seasonally_missing_obs > 27
      )
  
  write_csv(
    x = mutate(seasonal_pr_obs_inventory, ghcnd_id = id, .before = 1),
    file = qc_desc_file, append = TRUE
  )
}
print(Sys.time() - t_o)

seasonal_pr_obs_inventory <- read_csv(
  file = qc_desc_file,
  col_names = c(
    'ghcnd_id', 'wy', 'season', 'total_pr_monthly', 'total_pr_daily', 'max_pr_daily',
    'epoch', 'n_seasonally_missing_obs', 'fails_max_value_present_qc',
    'fails_completeness_qc'
    )
  ) %>%
  select(-epoch) %>%
  left_join(epoch_df, by = "wy")

# Summaries of quality of each month, calculated by epoch
epochal_precip_obs_inv <- seasonal_pr_obs_inventory %>%
  group_by(ghcnd_id, epoch, season) %>%
  summarize(
    n_good_seasons = sum(!fails_completeness_qc & !fails_max_value_present_qc),
    .groups = "drop"
  )

# Summary of quality of epochs. Which epochs meet the quality criteria?
epochs_valid <- epochal_precip_obs_inv %>%
  filter(season %in% seasons_to_qc_check) %>%
  mutate(
    minimum_valid_years_to_keep_epoch = if_else(
      epoch == 1965, 14, 24
    )
  ) %>%
  na.omit() %>%
  group_by(ghcnd_id, epoch) %>%
  summarize(
    n_distinct_seasons = length(unique(season)),
    # n_distinct_wys = length(unique(wy)),
    epoch_good = all(
      n_good_seasons > min(minimum_valid_years_to_keep_epoch)) &
      (n_distinct_seasons == length(seasons_to_qc_check)),
    .groups = "drop"
  )

seasonal_pr_obs_inventory %>%
  filter(ghcnd_id == "USC00022754") %>%
  ggplot(aes(wy, n_seasonally_missing_obs)) +
  geom_vline(xintercept = c(1948,1965,1995,2025), color = "blue") +
  geom_hline(yintercept = 27, color = "red") +
  geom_path() +
  facet_wrap(~season)




# # Determine inclusion into the EVA set
# exclude_station_eva
# 
# # Determine inclusion into the trend set
# exclude_station = nrow(epochs_valid %>% filter(epoch %in% c(1995, 2025), epoch_good)) < 2
# if(!(exclude_station || is.na(exclude_station))){
#   # include ID info in the subset description
#   if(!file.exists(subset_desc_file)) {
#     # write_csv(
#     #   x = dly_pr_df[1,c("ghcnd_id","name", "latitude", "longitude", "elevation")],
#     #   file = subset_desc_file, append = FALSE
#     # )
#   }
#   else {
#     # write_csv(
#     #   x = dly_pr_df[1,c("ghcnd_id","name", "latitude", "longitude", "elevation")],
#     #   file = subset_desc_file, append = TRUE
#     # )
#   }
# }

seasonal_pr_obs_inventory %>% arrange(wy) %>% head()

epochs_valid %>%
  group_by(ghcnd_id) %>%
  filter(epoch %in% c(1965, 1995, 2025), epoch_good) %>%
  summarize(n_good_epochs = n()) %>%
  filter(n_good_epochs > 2) %>%
  left_join(seasonal_pr_obs_inventory) %>%
  write_csv(
    file = subset_desc_file_2
  )

seasonal_pr_obs_inventory %>%
  group_by(ghcnd_id, season) %>%
  mutate(n_good_seasons = n(), .before = 2) %>%
  ungroup() %>%
  group_by(ghcnd_id) %>%
  filter(all(n_good_seasons >= 30)) %>%
  ungroup() %>%
  write_csv(
    file = subset_desc_file_1
  )
