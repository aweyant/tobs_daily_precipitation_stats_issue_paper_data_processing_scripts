library(tidyverse);library(fst);library(here);
options(timeout=300)
# Helper function ---------------------------------------------------------
fun_create_ghcnh_url <- function(id) {
  paste0(
    "https://www.ncei.noaa.gov/oa/global-historical-climatology-network/hourly/access/by-station/GHCNh_",
    id,"_por.psv")
}


# Constants ---------------------------------------------------------------
# Description of superset; this will be whittled down, following QC
superset_df <- read_csv(
  file.path(
    "","home", "alexander", "data", "observations", "ghcn-hourly",
    "subset-descriptions", "ghcnh-20y-ghcnd-open-us-60y-qc-all-season-integrity-30y.csv"
  )
)

subset_desc_path <- file.path(
  "","home","alexander","data","observations","ghcn-hourly",
  "subset-descriptions",
  "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y.csv"
)
# Where to put raw GHCN-hourly files
ghcnh_raw_dl_path <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-hourly",
  "subsets", "ghcnh-20y-ghcnd-open-us-60y-qc-all-season-integrity-30y"
)

# # Location of daily precip files for crosschecking
# ghcnd_raw_path <- file.path(
#   "", "home", "alexander",
#   "data", "observations", "ghcn-daily",
#   "subsets", "open-us-precip-over-60y", "raw_files"
# )
# # Including the Western US-only set
# ghcnd_raw_path_alt <- file.path(
#   "", "home", "alexander",
#   "data", "observations", "ghcn-daily",
#   "subsets", "open-wus-precip-over-60y"
# )

# Load ghncd seasonal totals table ----------------------------------------
ghcnd_seasonal_totals_df <- read_csv(
  file.path(
    "","home","alexander",
    "data","observations","ghcn-daily", "subset-descriptions",
    "ghcnd-open-us-60y-qc-all-season-integrity-30y.csv"
  )
)



# Where to put standardized and QC checked GHCN-hourly files --------------
ghcnh_processed_path <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-hourly",
  "processed_subsets", "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y",
  "standardized_hourly_with_24hr_totals"
)


# Where to save table of seasonal QC checks -------------------------------
seasonal_comparison_path <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-hourly",
  "subset-descriptions",
  "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-seasonal-qc-desc.csv"
)



# Loop through all ids in the superset ------------------------------------
#doParallel::registerDoParallel(cores=4)
files <- list.files(ghcnh_processed_path, pattern = "*fst", full.names = TRUE)

n_file <- length(files)

for(fl in files[-1]) {
  id <- gsub(pattern = ".fst", replacement = "", basename(fl))
  skip_to_next <- FALSE
  
  if(skip_to_next) {next}
  

  # Standardize the file to hourly resolution -------------------------------
  ghcnh_tbl <- read_fst(fl) %>%
    mutate(season = case_when(
      Month_standardized %in% 9:11 ~ "SON",
      Month_standardized %in% c(12,1:2) ~ "DJF",
      Month_standardized %in% 3:5 ~ "MAM",
      Month_standardized %in% 6:8 ~ "JJA"
    )) 
  # Annual totals derived from hourly data
  ghcnh_seasonal_df <- ghcnh_tbl %>% #$hourly_obs[[1]] %>%
    group_by(wy, season) %>%
    summarize(seasonal_tot_pr_ghcnh = sum(precipitation, na.rm = TRUE),
              .groups = "drop")
  
  # Load corresponding seasonal tots from daily data ------------------------
  ghcnd_seasonal_df <- ghcnd_seasonal_totals_df %>%
    filter(ghcnd_id == id) %>%
    filter(!fails_completeness_qc & !fails_max_value_present_qc)
  # Compare annual totals ---------------------------------------------------
  seasonal_comparison_df <- left_join(
    ghcnh_seasonal_df,
    ghcnd_seasonal_df,
    by = c("wy", "season")) %>%
    na.omit() %>%
    mutate(rel_diff = (seasonal_tot_pr_ghcnh - total_pr_daily)/total_pr_daily,
           haram = case_when(
             # give some grace in dry regions
             total_pr_daily < 2.54 & seasonal_tot_pr_ghcnh < 5 ~ FALSE,
             # otherwise a 10% relative difference magnitude standard is enforced
             abs(rel_diff) > 0.1 ~ TRUE,
             TRUE ~ FALSE
           ),
           .before = 3)
  
  # seasonal_comparison_df %>%
  #   ggplot(aes(x = total_pr_daily, y = seasonal_tot_pr_ghcnh, color = haram)) +
  #   geom_point() +
  #   coord_equal() +
  #   geom_abline(slope = 1, intercept = 0) +
  #   facet_wrap(~season)
  # 
  # seasonal_comparison_df %>%
  #   ggplot(aes(x = wy, y = rel_diff, color = haram)) +
  #   geom_point() +
  #   coord_cartesian(ylim = c(-1,1)) +
  #   facet_wrap(~season)
  
  write_csv(
    x = seasonal_comparison_df, file = seasonal_comparison_path, append = TRUE
  )

  write_fst(
    path = file.path(ghcnh_processed_path, paste0(id,".fst")),
    x = ghcnh_tbl %>%
      right_join(seasonal_comparison_df %>% select(wy, season, haram), by = c("wy","season")) %>%
      filter(wy %in% unique((seasonal_comparison_df %>% filter(!haram))$wy))
  )
}

read_csv(file = seasonal_comparison_path,
         col_names = c('wy', 'season', 'rel_diff', 'haram',
                       'seasonal_tot_pr_ghcnh', 'ghcnd_id', 'n_good_seasons',
                       'total_pr_monthly', 'total_pr_daily', 'max_pr_daily',
                       'n_seasonally_missing_obs', 'fails_max_value_present_qc',
                       'fails_completeness_qc', 'epoch')) %>%
  write_csv(file = seasonal_comparison_path)
