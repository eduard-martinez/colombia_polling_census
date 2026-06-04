## R version 4.5.2
## Last run 11-05-26

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##

## Polling-place assignments
assignments_2006 <- import("data/processed/04_assignment/assignment_2006.parquet")
assignments_2010 <- import("data/processed/04_assignment/assignment_2010.parquet")
assignments_2014 <- import("data/processed/04_assignment/assignment_2014.parquet")
assignments_2018 <- import("data/processed/04_assignment/assignment_2018.parquet")
assignments_2022 <- import("data/processed/04_assignment/assignment_2022.parquet")

station_summary_2006 <- import("data/processed/04_assignment/polling_place_summary_2006_adaptive.parquet")
station_summary_2010 <- import("data/processed/04_assignment/polling_place_summary_2010_adaptive.parquet")
station_summary_2014 <- import("data/processed/04_assignment/polling_place_summary_2014_adaptive.parquet")
station_summary_2018 <- import("data/processed/04_assignment/polling_place_summary_2018_adaptive.parquet")
station_summary_2022 <- import("data/processed/04_assignment/polling_place_summary_2022_adaptive.parquet")

## Census variables
census_vars <- import("data/processed/03_census_blocks/census_covars.parquet")

## Stations (for zone)
stations <- import("output/databases/stations.parquet")

##==: 2. Stack adaptive assignments :==##
setDT(assignments_2006); setDT(assignments_2010); setDT(assignments_2014)
setDT(assignments_2018); setDT(assignments_2022)
setDT(census_vars)

setDT(station_summary_2006); setDT(station_summary_2010)
setDT(station_summary_2014)
setDT(station_summary_2018); setDT(station_summary_2022)

summary_all <- rbindlist(list(
               station_summary_2006[, election_year := "2006"],
               station_summary_2010[, election_year := "2010"],
               station_summary_2014[, election_year := "2014"],
               station_summary_2018[, election_year := "2018"],
               station_summary_2022[, election_year := "2022"]),
               fill = TRUE)[, .(station_id, election_year,
                                blocks_assigned, blocks_shared, capacity,
                                mean_distance, pct_overshoot)]
summary_all[, station_id := as.character(station_id)]

## Zone
setDT(stations)
stations_zone <- stations[, .(station_id    = as.character(station_id),
                              election_year = as.character(year),
                              zone)]
summary_all <- stations_zone[summary_all, on = c("station_id", "election_year")]

assignments_long <- rbindlist(list(
                    assignments_2006[, election_year := "2006"],
                    assignments_2010[, election_year := "2010"],
                    assignments_2014[, election_year := "2014"],
                    assignments_2018[, election_year := "2018"],
                    assignments_2022[, election_year := "2022"]),
                    fill = TRUE)

assignments_long[, block_code := as.character(block_code)]
assignments_long[, station_id := as.character(station_id)]
assignments_long[, census_year := fcase(election_year %in% c("2006", "2010"),        "2005",
                                       election_year %in% c("2014", "2018", "2022"), "2018",
                                       default = NA_character_)]

##==: 3. Filter blocks without polling station :==##
assignments_long <- assignments_long[!is.na(station_id)]

##==: 4. Prepare census_vars :==##
setnames(census_vars, "id",   "manz_ccnct")
setnames(census_vars, "year", "census_year")
census_vars[, manz_ccnct := as.character(manz_ccnct)]
census_vars[, census_year := as.character(census_year)]

##==: 5. Join assignments with census vars :==##
block_census <- merge(assignments_long, census_vars,
                      by.x = c("block_code", "census_year"),
                      by.y = c("manz_ccnct", "census_year"),
                      all.x = TRUE)

##==: 6. Identify census variables to aggregate :==##
vars_exclude <- c("station_id", "election_year", "block_code", "census_year",
                  "year", "method", "mpio", "mpio_code",
                  "distance_m", "population", "capacity", "station_population",
                  "capacity_difference", "pct_overshoot")

vars_census <- setdiff(names(block_census), vars_exclude)

##==: 7. Collapse to polling place :==##

## mpio_code from nearest block
divipola_per_station <- block_census[, .(mpio_code = substr(block_code[which.min(distance_m)], 1, 5)),
                                      by = .(station_id, election_year)]

## Sum census variables by polling place
station_census <- block_census[, lapply(.SD, sum, na.rm = TRUE),
                                by      = .(station_id, election_year, census_year),
                                .SDcols = vars_census]

## Join mpio_code and summary attributes
station_census <- divipola_per_station[station_census, on = c("station_id", "election_year")]
station_census <- summary_all[station_census,          on = c("station_id", "election_year")]

##==: 8. Organize final database :==##

station_census <- station_census %>%
                  select(station_id, year = election_year, mpio_code,
                         zone, everything(), -census_year) %>%
                  mutate(year = as.integer(year))

setcolorder(station_census, c("station_id", "year", "mpio_code", "zone"))
setorder(station_census, station_id, year)

##==: 9. Export :==##
write_release <- function(x, base_path) {
                 export(x, paste0(base_path, ".parquet"))
                 export(x, paste0(base_path, ".csv"))
               }

write_release(station_census, "output/databases/census")
