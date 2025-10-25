#!/usr/bin/env Rscript

#' This script converts fst files to csv files, and optionally compresses the 
#' result.
#' 
#' POSITIONAL ARGUMENTS
#' 1) absolute path to the .fst file
#' 2) 'T' or 'F' of whether or not to compress the result; default is F

#' ----- LOAD PACKAGES -----
library(readr)
library(fst)
#' ----- PROCESS ARGS -----
# Store provided commandline args
args = commandArgs(trailingOnly = TRUE)

# Result is not to be compressed, by default
compress = FALSE

if (length(args)==0) {
  stop("At least the path to an input file must be requested", call.=FALSE)
  }
if (length(args) > 1 && args[2] == "T") compress <- TRUE

#' ------ READ FST, SAVE AS CSV, AND COMPRESS RESULT ------
inpath = path = args[1]
outpath_csv = gsub(x = args[1], pattern = ".fst|.FST", replacement = ".csv", perl = TRUE)
print(paste0("Inpath: ", inpath))
print(paste0("Outpath: ", outpath_csv))

write_csv(
  x = read_fst(inpath),
  file = outpath_csv)

utils::zip(
  files = outpath_csv,
  zipfile = gsub(x = outpath_csv, pattern = ".csv", replacement = ".zip"))