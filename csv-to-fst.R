#!/usr/bin/env Rscript

#' This script converts csv files to fst files, and optionally compresses the 
#' result.
#' 
#' POSITIONAL ARGUMENTS
#' 1) absolute path to the .csv file
#' 2) a number from 0 to 100 denoting the level of fst compression; default 50

#' ----- LOAD PACKAGES -----
library(readr)
library(fst)
#' ----- PROCESS ARGS -----
# Store provided commandline args
args = commandArgs(trailingOnly = TRUE)

# Result is compressed to level 50/100 by default
compression = 50

if (length(args)==0) {
  stop("At least the path to an input file must be requested", call.=FALSE)
  }
if (length(args) > 1) compresssion <- args[2]

#' ------ READ CSV, SAVE AS FST, AND COMPRESS RESULT ------
inpath = path = args[1]
outpath_fst = gsub(x = args[1], pattern = ".csv|.CSV", replacement = ".fst", perl = TRUE)
print(paste0("Inpath: ", inpath))
print(paste0("Outpath: ", outpath_fst))

write_fst(
  x = read_csv(inpath, col_types = cols()),
  path = outpath_fst,
  compress = compression)
