library(weatherAndClimatePlots); library(fst); library(tidyverse)

fun_ghcnd_standardize <- function (raw_ghcnd_df) 
{
  raw_ghcnd_df %>% {
    if (
      any(
        c("TMAX_ATTRIBUTES", "TMIN_ATTRIBUTES", "PRCP_ATTRIBUTES") %in%
        names(.))) {
      ((.) %>%
         dplyr::mutate(
           dplyr::across(
             .cols = tidyselect::any_of(
               c("TMAX_ATTRIBUTES", 
                 "TMIN_ATTRIBUTES",
                 "PRCP_ATTRIBUTES")),
             .fns = function(x) {
               dplyr::if_else(is.na(x), ",,", x)
               }
             )
           ) %>%
         tidyr::separate_wider_delim(
           cols = tidyselect::any_of(c(#"TMAX_ATTRIBUTES",
                                       #"TMIN_ATTRIBUTES",
                                       "PRCP_ATTRIBUTES")),
           delim = ",",
           names_sep = "_", too_few = "align_start", too_many = "drop") %>% 
         dplyr::mutate(
           # TMAX = dplyr::case_when(
           #   TMAX_ATTRIBUTES_1 %in% c("L") ~ NA,
           #   TMAX_ATTRIBUTES_2 != "" ~ NA,
           #   TRUE ~ TMAX),
           # TMIN = dplyr::case_when(
           #   TMIN_ATTRIBUTES_1 %in% c("L") ~ NA,
           #   TMIN_ATTRIBUTES_2 != "" ~ NA,
           #   TRUE ~ TMIN),
           PRCP = dplyr::case_when(
             PRCP_ATTRIBUTES_1 %in% c("A") ~ NA,
             PRCP_ATTRIBUTES_2 != "" ~ NA,
             TRUE ~ PRCP)))
      #(.)
    }
    else .
    } %>%
    {
      if(!("PRCP_ATTRIBUTES_4" %in% names(.))) mutate((.),PRCP_ATTRIBUTES_4 = NA_real_)
      else (.)
      } %>%
    dplyr::rename_with(.cols = tidyselect::everything(), 
                       .fn = tolower) %>%
    dplyr::rename_with(.cols = tidyselect::any_of("prcp"),
                       .fn = function(str) {
                         return("precip")
                         }
                       ) %>%
    dplyr::mutate(
      dplyr::across(
        .cols = tidyselect::any_of(
          c(#"tmin","tmax",
            "precip"#,
            #"tave"
            )),
        .fns = function(x) x/10)
      ) %>%
    rename(
      "ghcnd_tobs" = "prcp_attributes_4",
      "ghcnd_id" = "station"
    ) %>%
    select(ghcnd_id, date, ghcnd_tobs)
}

out_fl <- file.path(
  '', 'home', 'alexander',
  'data', 'observations', 'ghcn-daily',
  'subsets', 'open-us-precip-over-60y', 'ghcnd_given_tobs.csv'
)
files_v <- c(
  list.files(
    file.path(
      '', 'home', 'alexander',
      'data', 'observations', 'ghcn-daily',
      'subsets', 'open-us-precip-over-60y', 'raw_files'
    ),
    pattern = "*fst",
    full.names = TRUE
  ),
  list.files(
    file.path(
      '', 'home', 'alexander',
      'data', 'observations', 'ghcn-daily',
      'subsets', 'open-wus-precip-over-60y'
    ),
    pattern = "*fst",
    full.names = TRUE
  )
  
)

#fl <- files_v[1]
for(fl in files_v) {
  fl %>%
    read_fst() %>%
    fun_ghcnd_standardize() %>%
    write_csv(
      file = out_fl,
      append = TRUE
    )
}

# write_csv(x = read_csv(out_fl, col_names = c("ghcnd_id","date","tobs_ghcnd")),
#           file = out_fl)

write_fst(x = read_csv(out_fl, col_names = c("ghcnd_id","date","tobs_ghcnd")),
          path = gsub(x = out_fl, pattern = ".csv", replacement = ".fst"))

