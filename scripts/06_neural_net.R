# Based off of the results from the Random Forest code, this script concatenates, 
# cleans and preprocesses all datasets that are likely to enrich the data and 
# make our model more precise and accurate.

source("scripts/00_load_data.R")

suppressPackageStartupMessages(library(data.table))

city_type <- read.csv("")
