# The comma separated value data file for each location is also fixed width.
# Fields, column ranges, and their contents are as follows:
#   
#   Field	Column	Contents
# 1	1-11	GHCN identifier (see below for decoding)
# 2	13-52	Station name
# 3	54-62	Latitude
# 4	64-73	Longitude
# 5	75-82	Elevation (meters)
# 6	84-89	4 digit year and 2 digit month
# 7	91-96	Precipitation value (tenths of a millimeter). Trace value is -1.
# 8	98	Measurement flag
# 9	100	Quality control flag
# 10	102	Source flag
# 11	104-109	Source index
read_ghcnm <- function(file) {
  readr::read_csv(
    file = file,
    col_names = FALSE, col_types = "ccdddddcccc"
  )
}
clean_raw_ghcnm_to_standard <- function(df) {
  df %>%
    dplyr::rename(
      "ghcnd_id" = 1,"station_name" = 2,
      "latitude" = 3, "longitude" = 4, "elev_m" = 5,
      "ym" = 6,
      "precip" = 7,
      "flag_measurement" = 8, "flag_quality" = 9, "flag_source" = 10,
      "source_index" = 11
    ) %>%
    dplyr::mutate(
      dplyr::across(
        .cols = where(is.character),
        .fns = stringr::str_trim
      ),
      precip = precip/10
    ) %>%
    mutate(year = floor(ym/100), month = ym %% 100,
           .before = 6, .keep = "unused")
}
# 
# read_ghcnm(
#   file.path(
#     "","home","alexander","data","observations","ghcn-monthly-v4","raw-files",
#     "USC00010008.csv")
#   ) %>%
#   clean_raw_ghcnm_to_standard()

