#!/usr/bin/env Rscript

#' This script converts directories full of csv files to directories full of fst
#' files, and optionally compresses the result.
#' 
#' POSITIONAL ARGUMENTS
#' 1) absolute path to the .csv file
#' 2) a number from 0 to 100 denoting the level of fst compression; default 50
#' 3) 'T' or 'F'; should the original file be deleted or not? Default is F.

#' ----- LOAD PACKAGES -----
library(readr)
library(fst)
#' ----- PROCESS ARGS -----
# Store provided commandline args
args = commandArgs(trailingOnly = TRUE)

# Result is compressed to level 50/100 by default
compression = 50

# Original CSV file is not deleted by default
delete_original = FALSE

if (length(args)==0) {
  stop("At least the path to an input file must be requested", call.=FALSE)
}
if (length(args) > 1) compresssion <- args[2]
if (length(args) > 2) delete_original <- ifelse(args[3] == 'T', TRUE, FALSE)

#' ------ READ CSV, SAVE AS FST, AND COMPRESS RESULT ------
indir = args[1]
infiles = list.files(path = indir, pattern = ".csv", full.names = TRUE)

for(infile in infiles) {
  outpath_fst = gsub(
    x = infile, pattern = ".csv|.CSV", replacement = ".fst", perl = TRUE)
  
  withr::with_options(new = list(warn = -1),
                      {
                        write_fst(
                          x = read_csv(infile, col_types = cols()),
                          path = outpath_fst,
                          compress = compression)
                      })
  
  if(delete_original){file.remove(infile)}
}