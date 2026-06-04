## R version 4.5.2
## Last run 13-05-26
## Run buffer-based assignment of census blocks to polling stations for each year

##==: 0. Initial setup :==##
rm(list = ls())
source("config/functions_spatial.R")

##==: 1. Run assignment by election year :==##
run_assignment_buffer(year = 2006, census_year = 2005, pilot_mpios = NULL)
run_assignment_buffer(year = 2010, census_year = 2005, pilot_mpios = NULL)
run_assignment_buffer(year = 2014, census_year = 2018, pilot_mpios = NULL)
run_assignment_buffer(year = 2018, census_year = 2018, pilot_mpios = NULL)
run_assignment_buffer(year = 2022, census_year = 2018, pilot_mpios = NULL)
