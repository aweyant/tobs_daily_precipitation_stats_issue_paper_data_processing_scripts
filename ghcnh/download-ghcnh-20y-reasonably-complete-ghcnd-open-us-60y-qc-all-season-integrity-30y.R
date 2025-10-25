library(tidyverse);library(fst);library(here);library(foreach);library(doParallel)
options(timeout=300)
# Helper function ---------------------------------------------------------
fun_create_ghcnh_url <- function(id) {
  paste0(
    "https://www.ncei.noaa.gov/oa/global-historical-climatology-network/hourly/access/by-station/GHCNh_",
    id,"_por.psv")
}

source(here("","point","ghcnh","standardize_ghcnh_to_hourly.R"))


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
  "standardized_hourly"
)


# Pre-emptively filter out files which have already been downloade --------
if(file.exists(
  file.path("","home","alexander","data","observations",
            "ghcn-hourly","subset-descriptions",
            "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y-dl-manifest.csv")
)) {
  dl_manifest_df <- read_csv(
    file = file.path("","home","alexander","data","observations",
                     "ghcn-hourly","subset-descriptions",
                     "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y-dl-manifest.csv"),
    col_names = c("ghcnd_id", "meets_inclusion_criteria"))
  
  superset_df <- superset_df %>% 
    filter(!(ghcnd_id %in% dl_manifest_df$ghcnd_id))
}


# Loop through all ids in the superset ------------------------------------
#doParallel::registerDoParallel(cores=4)
n_file <- length(rev(superset_df$ghcnd_id))
for(id in rev(superset_df$ghcnd_id)) {
  fl <- file.path(ghcnh_raw_dl_path, paste0("GHCNh_", id, "_por.psv"))
  skip_to_next <- FALSE
  
  # If the cleaned file is already present, skip to the next ID -------------
  if(file.exists(file.path(ghcnh_processed_path, paste0(id,".fst")))) {
    print(paste0("Skipping file entirely: ",id))
    next
  }
  
  # DL file the raw file, if it is not yet present as a CSV or FST
  if(!file.exists(fl) &
     !file.exists(gsub(x = fl, pattern = ".psv", replacement = ".fst"))) {
    print(paste0("Downloading: ", fl))
    tryCatch(
      expr = {
        download.file(
          url = fun_create_ghcnh_url(id),
          destfile = fl, quiet = TRUE
        )
      },
      error = \(e){
        write_csv(
          x = tibble(ghcnd_id = id, meets_criteria = FALSE),
          file = file.path("","home","alexander","data","observations",
                           "ghcn-hourly","subset-descriptions",
                           "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y-dl-manifest.csv"),
          append = TRUE
        )
        skip_to_next <<- TRUE
      }
    )
  }
  
  if(skip_to_next) {next}
  
  # Convert native PSV to FST, and delete original
  if(file.exists(fl)) {
    print(paste0("Compressing raw file, replacing with ",
                 gsub(x = fl, pattern = ".psv", replacement = ".fst")))
    read_delim(file = fl, delim = "|", col_types = cols()) %>%
      fst::write_fst(path = gsub(x = fl, pattern = ".psv", replacement = ".fst"))
    print(paste0("Removing original raw file ", fl))
    file.remove(fl)
  }
  # Standardize the file to hourly resolution -------------------------------
  ghcnh_tbl <- read_fst(gsub(x = fl, pattern = ".psv", replacement = ".fst")) %>%
    standardize_ghcnh_to_hourly()
  # Annual totals derived from hourly data
  ghcnh_seasonal_df <- ghcnh_tbl$hourly_obs[[1]] %>%
    mutate(wy = if_else(Month_standardized >= 9, Year_standardized + 1, Year_standardized)) %>%
    mutate(season = case_when(
      Month_standardized %in% 9:11 ~ "SON",
      Month_standardized %in% c(12,1:2) ~ "DJF",
      Month_standardized %in% 3:5 ~ "MAM",
      Month_standardized %in% 6:8 ~ "JJA"
    )) %>%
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
  #   facet_wrap(~season)
  
  # Determine if there are enough good WYs ----------------------------------
  enough_good_wys <- seasonal_comparison_df %>%
    group_by(season) %>%
    summarize(n_good_seasons = sum(!haram),.groups = "drop") %>%
    pull(n_good_seasons) %>%
    {all((.)>=20)}
  
  write_csv(
    x = tibble(ghcnd_id = id, meets_criteria = enough_good_wys),
    file = file.path("","home","alexander","data","observations",
                  "ghcn-hourly","subset-descriptions",
                  "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y-dl-manifest.csv"),
    append = TRUE
  )
  # If there are enough good wys, write the filtered and standardized outfile
  if(enough_good_wys) {
    print(paste0(id, " found to be a good station."))
    # Write an entry in the subset description file
    if(!file.exists(subset_desc_path)) {
      write_csv(
        x = superset_df %>%
          filter(ghcnd_id == id) %>%
          mutate(n_reasonably_complete_years_ghcnh = sum(!seasonal_comparison_df$haram)/4),
        file = subset_desc_path,
        append = FALSE
      )
    }
    else{
      write_csv(
        x = superset_df %>%
          filter(ghcnd_id == id) %>%
          mutate(n_reasonably_complete_years_ghcnh = sum(!seasonal_comparison_df$haram)/4),
        file = subset_desc_path,
        append = TRUE
      )
    }
    # Save the standardized hourly data with marked WYs
    if(!dir.exists(ghcnh_processed_path)){dir.create(ghcnh_processed_path)}
    write_fst(
      path = file.path(ghcnh_processed_path, paste0(id,".fst")),
      x = ghcnh_tbl$hourly_obs[[1]] %>%
        mutate(wy = if_else(Month_standardized >= 9, Year_standardized + 1, Year_standardized)) %>%
        filter(wy %in% unique((seasonal_comparison_df %>% filter(!haram))$wy))
    )
  }
  # Delete the raw file to save space
  if(file.exists(gsub(x = fl, pattern = ".psv", replacement = ".fst"))) {
    print(paste0("Removing original file: ", gsub(x = fl, pattern = ".psv", replacement = ".fst")))
    file.remove(gsub(x = fl, pattern = ".psv", replacement = ".fst"))
  }
}

dl_manifest_df <- read_csv(
  file = file.path("","home","alexander","data","observations",
                   "ghcn-hourly","subset-descriptions",
                   "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y-dl-manifest.csv"),
  col_names = c("ghcnd_id", "meets_inclusion_criteria")) %>%
  write_csv(
    file = file.path("","home","alexander","data","observations",
                     "ghcn-hourly","subset-descriptions",
                     "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-qc-all-season-integrity-30y-dl-manifest.csv")
  )