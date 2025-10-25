pacman::p_load(tidyverse,
               #weatherAndClimateUtils, weatherAndClimatePlots,
               fst,
               foreach,
               doParallel
               #furrr
               )

# Constants ---------------------------------------------------------------
epoch_length = 30
minimum_proportion_to_keep_month = 0.9
months_to_qc_check = 1:12#c(10,11,12,1,2,3)
minimum_valid_years_to_keep_epoch = 25

subset_desc_file <- file.path(
  "","home","alexander",
  "data","observations","ghcn-daily",
  "subset-descriptions", "open-us-precip-over-60y-with-all-month-integrity.csv")

# Epoch-definition table --------------------------------------------------
epoch_df <- tibble(
  wy = seq(from = year(today()), to = 1750, by = -1)) %>%
  mutate(
    epoch = factor(rep(seq(from = year(today()), to = 1750, by = -epoch_length),
                       each = epoch_length)[1:n()])
  )



# List files from WUS and the rest of CONUS -------------------------------
fls <- c(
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
ids = gsub(x = str_split_i(fls, pattern = "/", i = -1), pattern = ".fst", replacement = "")
fls_df <- data.frame(
  fl = fls, id = ids
  ) %>% 
  group_by(id) %>%
  filter(row_number() == 1) %>%
  ungroup()


# Register parallel backend -----------------------------------------------
doParallel::registerDoParallel(cores=16)
# Loop through files ------------------------------------------------------
foreach(fl = fls_df$fl, .errorhandling = "pass") %do% {
  #print(fl)
  # Load and standardize flat precip file
  dly_pr_df <- fl %>%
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
      wy = if_else(month >= 9, year + 1, year)
    ) %>%
    left_join(
      epoch_df, by = "wy"
    )
  
  # Inventory of non-missing precip obs in every single month of the record
  monthly_pr_obs_inventory <- dly_pr_df %>%
    group_by(wy, month) %>%
    summarize(
      epoch = last(epoch),
      prop_monthly_nonmissing_obs = sum(!is.na(precip))/n(),
      .groups = "drop"
    )
  
  monthly_pr_obs_inventory %>%
    ggplot(aes(wy, prop_monthly_nonmissing_obs)) +
    geom_path() +
    facet_wrap(~month)
  
  # Summaries of quality of each month, calculated by epoch
  epochal_precip_obs_inv <- monthly_pr_obs_inventory %>%
    group_by(epoch, month) %>%
    summarize(
      n_good_months = sum(prop_monthly_nonmissing_obs > minimum_proportion_to_keep_month),
      prop_good_months = sum(prop_monthly_nonmissing_obs > minimum_proportion_to_keep_month)/n(),
      .groups = "drop"
    )
  
  # Summary of quality of epochs. Which epochs meet the quality criteria?
  epochs_valid <- epochal_precip_obs_inv %>%
    filter(month %in% months_to_qc_check) %>%
    group_by(epoch) %>%
    summarize(
      n_distinct_months = length(unique(month)),
      # n_distinct_wys = length(unique(wy)),
      epoch_good = all(n_good_months > minimum_valid_years_to_keep_epoch) &
        (n_distinct_months == length(months_to_qc_check))
    )
  
  
  # We require that E2025 and E1995 be of good quality for inclusion --------
  exclude_station = nrow(epochs_valid %>% filter(epoch %in% c(1995, 2025), epoch_good)) < 2

  if(!(exclude_station || is.na(exclude_station))){
    # include ID info in the subset description
    if(!file.exists(subset_desc_file)) {
      write_csv(
        x = dly_pr_df[1,c("ghcnd_id","name", "latitude", "longitude", "elevation")],
        file = subset_desc_file, append = FALSE
      )
    }
    else {
      write_csv(
        x = dly_pr_df[1,c("ghcnd_id","name", "latitude", "longitude", "elevation")],
        file = subset_desc_file, append = TRUE
      )
    }
  }
}