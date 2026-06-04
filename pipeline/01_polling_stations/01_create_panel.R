## R version 4.5.2
## Last run 13-05-26

##==: 0. Initial setup :==##
rm(list = ls())

source("config/packages.R")

##==: 1. Import data :==##

## Stations coordinates by year
stations_coords_2006 <- import("data/raw/electoral/stations_coords_2006.parquet")
stations_coords_2010 <- import("data/raw/electoral/stations_coords_2010.parquet")
stations_coords_2014 <- import("data/raw/electoral/stations_coords_2014.parquet")
stations_coords_2018 <- import("data/raw/electoral/stations_coords_2018.parquet")
stations_coords_2022 <- import("data/raw/electoral/stations_coords_2022.parquet")

## Dictionaries
dic_2006 <- import("data/raw/electoral/stations_dict_2006.parquet")
dic_2010 <- import("data/raw/electoral/stations_dict_2010.parquet")
dic_2014 <- import("data/raw/electoral/stations_dict_2014.parquet")
dic_2018 <- import("data/raw/electoral/stations_dict_2018.parquet")
dic_2022 <- import("data/raw/electoral/stations_dict_2022.parquet")

##==: 2. Map tags to status :==##
map_tag_to_status <- function(tag) {
                     case_when(
                     tag == 1 ~ "confirmed",
                     tag == 2 ~ "corrected",
                     tag == 3 ~ "not_located",
                     TRUE ~ NA_character_)}

## Add geocoding status and year
stations_coords_2006 <- stations_coords_2006 %>%
                        mutate(year = 2006)

stations_coords_2010 <- stations_coords_2010 %>%
                        mutate(year = 2010)

stations_coords_2014 <- stations_coords_2014 %>%
                        mutate(year = 2014)

stations_coords_2018 <- stations_coords_2018 %>%
                        mutate(year = 2018)

stations_coords_2022 <- stations_coords_2022 %>%
                        mutate(year = 2022)

##==: 3. Join polling stations with coordinates :==##
add_station_coords <- function(dic, stations_coords) {
                      dic %>%
                        filter(!is.na(station_id)) %>%
                        left_join(
                          stations_coords,
                          by = c("station_id"),
                          suffix = c("", "_coords")
                        )}

dic_2006 <- add_station_coords(dic_2006, stations_coords_2006)
dic_2010 <- add_station_coords(dic_2010, stations_coords_2010)
dic_2014 <- add_station_coords(dic_2014, stations_coords_2014)
dic_2018 <- add_station_coords(dic_2018, stations_coords_2018)
dic_2022 <- add_station_coords(dic_2022, stations_coords_2022)

##==: 4. Function to process dictionaries :==##
process_dictionary <- function(dic) {
                      expected <- c(
                        "regist_id", "station_id", "year",
                        "dpto_name", "mpio_name", "mpio_code",
                        "polling_station_name",
                        "registered_men", "registered_women", "registered_voters",
                        "geo_validation", "harm_validation",
                        "election_count", "excluded",
                        "coord_x", "coord_y"
                      )
                      missing_cols <- setdiff(expected, names(dic))
                      if (length(missing_cols) > 0) {
                        warning("process_dictionary: filling missing columns with NA: ",
                                paste(missing_cols, collapse = ", "))
                        for (m in missing_cols) dic[[m]] <- NA
                      }
                      dic %>%
                        mutate(station_id = as.character(station_id)) %>%
                        select(all_of(expected))
                    }

##==: 5. Process dictionaries :==##

## Dictionaries by year
dic_2006 <- process_dictionary(dic_2006)
dic_2010 <- process_dictionary(dic_2010)
dic_2014 <- process_dictionary(dic_2014)
dic_2018 <- process_dictionary(dic_2018)
dic_2022 <- process_dictionary(dic_2022)

## Combined stations panel
stations <- bind_rows(
            dic_2006,
            dic_2010,
            dic_2014,
            dic_2018,
            dic_2022
            ) %>%
            arrange(station_id, year)

##==: 6. Export :==##
export(stations, "data/processed/01_stations_sf/stations.parquet")
