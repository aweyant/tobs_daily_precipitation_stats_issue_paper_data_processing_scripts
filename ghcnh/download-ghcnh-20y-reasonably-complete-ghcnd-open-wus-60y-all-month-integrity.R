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
    "subset-descriptions", "ghcnh-20y-ghcnd-open-us-60y-all-month-integrity.csv"
  )
)

subset_desc_path <- file.path(
  "","home","alexander","data","observations","ghcn-hourly",
  "subset-descriptions",
  "ghcnh-20y-reasonably-complete-ghcnd-open-us-60y-all-month-integrity.csv"
)
# Where to put raw GHCN-hourly files
ghcnh_raw_dl_path <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-hourly",
  "subsets", "ghcnh-20-yr-ghcnd-open-us-60y-with-all-month-integrity"
)

# Location of daily precip files for crosschecking
ghcnd_raw_path <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-daily",
  "subsets", "open-us-precip-over-60y", "raw_files"
)
# Including the Western US-only set
ghcnd_raw_path_alt <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-daily",
  "subsets", "open-wus-precip-over-60y"
)


# Where to put standardized and QC checked GHCN-hourly files --------------
ghcnh_processed_path <- file.path(
  "", "home", "alexander",
  "data", "observations", "ghcn-hourly",
  "processed_subsets", "ghcnh-20-yr-ghcnd-open-us-60y-with-all-month-integrity",
  "standardized_hourly"
)


# Loop through all ids in the superset ------------------------------------
#doParallel::registerDoParallel(cores=4)

for(id in rev(superset_df$ghcnd_id)) {
  fl <- file.path(ghcnh_raw_dl_path, paste0("GHCNh_", id, "_por.psv"))
  
  
  # If the cleaned file is already present, skip to the next ID -------------
  if(file.exists(file.path(ghcnh_processed_path, paste0(id,".fst")))) {
    print(paste0("Skipping file entirely: ",id))
    next
    }
  
  # DL file the raw file, if it is not yet present as a CSV or FST
  if(!file.exists(fl) &
     !file.exists(gsub(x = fl, pattern = ".psv", replacement = ".fst"))) {
     print(paste0("Downloading: ", fl))
    download.file(
      url = fun_create_ghcnh_url(id),
      destfile = fl, quiet = TRUE
      )
    }
  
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
  ghcnh_annual_df <- ghcnh_tbl$hourly_obs[[1]] %>%
    mutate(wy = if_else(Month_local >= 9, Year_local + 1, Year_local)) %>%
    group_by(wy) %>%
    summarize(ann_tot_pr_ghcnh = sum(precipitation, na.rm = TRUE),
              .groups = "drop")
  # Load companion daily data -----------------------------------------------
  if(file.exists(file.path(ghcnd_raw_path, paste0(id,".fst")))) {
    ghcnd_annual_df <- read_fst(
      path = file.path(ghcnd_raw_path, paste0(id,".fst"))
      ) %>%
      as_tibble() %>%
      weatherAndClimatePlots::clean_raw_ghcnd_to_standard() %>%
      mutate(wy = if_else(month(date) >= 9, year(date) + 1, year(date))) %>%
      group_by(wy) %>%
      summarize(ann_tot_pr_ghcnd = sum(precip, na.rm = TRUE), .groups = "drop")
  }
  
  if(file.exists(file.path(ghcnd_raw_path_alt, paste0(id,".fst")))) {
    ghcnd_annual_df <- read_fst(
      path = file.path(ghcnd_raw_path_alt, paste0(id,".fst"))
    ) %>%
      as_tibble() %>%
      weatherAndClimatePlots::clean_raw_ghcnd_to_standard() %>%
      mutate(wy = if_else(month(date) >= 9, year(date) + 1, year(date))) %>%
      group_by(wy) %>%
      summarize(ann_tot_pr_ghcnd = sum(precip, na.rm = TRUE), .groups = "drop")
  }
  
  if(
  	!file.exists(file.path(ghcnd_raw_path_alt, paste0(id,".fst"))) &
  	file.exists(file.path(ghcnd_raw_path, paste0(id,".fst")))
  ) {
  	# Delete the raw file to save space
  if(file.exists(gsub(x = fl, pattern = ".psv", replacement = ".fst"))) {
    print(paste0("Removing original file: ", gsub(x = fl, pattern = ".psv", replacement = ".fst")))
    file.remove(gsub(x = fl, pattern = ".psv", replacement = ".fst"))
  }
  
  next
  
  }
  
  # Compare annual totals ---------------------------------------------------
  annual_comparison_df <- left_join(
    ghcnh_annual_df,
    ghcnd_annual_df,
    by = "wy") %>%
    mutate(rel_diff = (ann_tot_pr_ghcnh - ann_tot_pr_ghcnd)/ann_tot_pr_ghcnd,
           haram = abs(rel_diff) > 0.1)
  
  # annual_comparison_df %>%
  #   ggplot(aes(x = ann_tot_pr_ghcnd, y = ann_tot_pr_ghcnh, color = haram)) +
  #   geom_point() +
  #   coord_equal() +
  #   geom_abline(slope = 1, intercept = 0)
  # 
  # annual_comparison_df %>%
  #   ggplot(aes(x = wy, y = rel_diff, color = haram)) +
  #   geom_point()
  
  # Determine if there are enough good WYs ----------------------------------
  enough_good_wys <- sum(!annual_comparison_df$haram) >= 20
  # If there are enough good wys, write the filtered and standardized outfile
  if(enough_good_wys) {
    print(paste0(id, " found to be a good station."))
    # Write an entry in the subset description file
    if(!file.exists(subset_desc_path)) {
      write_csv(
        x = superset_df %>%
          filter(ghcnd_id == id) %>%
          mutate(n_reasonably_complete_years_ghcnh = sum(!annual_comparison_df$haram)),
        file = subset_desc_path,
        append = FALSE
      )
      }
    else{
      write_csv(
        x = superset_df %>%
          filter(ghcnd_id == id) %>%
          mutate(n_reasonably_complete_years_ghcnh = sum(!annual_comparison_df$haram)),
        file = subset_desc_path,
        append = TRUE
        )
      }
    # Save the standardized hourly data with marked WYs
    if(!dir.exists(ghcnh_processed_path)){dir.create(ghcnh_processed_path)}
    write_fst(
      path = file.path(ghcnh_processed_path, paste0(id,".fst")),
      x = ghcnh_tbl$hourly_obs[[1]] %>%
        mutate(wy = if_else(Month_local >= 9, Year_local + 1, Year_local)) %>%
        filter(wy %in% unique((annual_comparison_df %>% filter(!haram))$wy))
      )
    }
  # Delete the raw file to save space
  if(file.exists(gsub(x = fl, pattern = ".psv", replacement = ".fst"))) {
    print(paste0("Removing original file: ", gsub(x = fl, pattern = ".psv", replacement = ".fst")))
    file.remove(gsub(x = fl, pattern = ".psv", replacement = ".fst"))
  }
}
