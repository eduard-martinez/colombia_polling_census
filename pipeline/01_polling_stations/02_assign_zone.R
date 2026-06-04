## R version 4.5.2
## Last run 19-05-26
## Assign zone (1=rural, 0=urban) to each polling station by point-in-polygon
## against the census-block cartography, restricted to the station's municipality.
## Stations not contained by any polygon fall back to the nearest polygon
## (by polygon-edge distance).

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##

## Polling stations panel
stations <- as.data.table(import("data/processed/01_stations_sf/stations.parquet"))

## Census-block cartography (one per vintage)
load_blocks <- function(path) {
                st_read(path, quiet = TRUE)["manz_ccnct"] |>
                  st_transform(3116) |>
                  mutate(mpio = substr(manz_ccnct, 1, 5))
              }

blk_2005 <- load_blocks("data/processed/03_census_blocks/mnz_sector_2005.gpkg")
blk_2018 <- load_blocks("data/processed/03_census_blocks/mnz_section_2018.gpkg")

##==: 2. Helpers :==##
zone_from_code <- function(code) {
                  d6 <- substr(code, 6, 6)
                  fcase(d6 == "1",            0L,
                        d6 %in% c("2", "3"),  1L,
                        default = NA_integer_)
                }

to_station_sf <- function(dt, target_crs) {
                 st_as_sf(dt[!is.na(coord_x) & !is.na(coord_y)],
                          coords = c("coord_x", "coord_y"),
                          crs = 4326, remove = FALSE) |>
                   st_transform(target_crs)
               }

## Spatial assignment restricted to the station's municipality
assign_zone <- function(stations_sf, blocks_sf) {
               if (nrow(stations_sf) == 0) return(integer(0))
               out <- rep(NA_integer_, nrow(stations_sf))
               stations_sf$.row <- seq_len(nrow(stations_sf))
               for (m in unique(stations_sf$mpio_code)) {
                 if (is.na(m)) next
                 st_sub  <- stations_sf[stations_sf$mpio_code == m, ]
                 blk_sub <- blocks_sf[blocks_sf$mpio == m, ]
                 if (nrow(blk_sub) == 0) next

                 ## Point-in-polygon (within) — first match per station
                 hits <- st_within(st_sub, blk_sub, sparse = TRUE)
                 pick <- vapply(hits,
                                \(ix) if (length(ix) == 0) NA_integer_ else ix[1],
                                integer(1))

                 ## Fallback: nearest polygon (edge distance) for non-contained
                 miss <- which(is.na(pick))
                 if (length(miss) > 0) {
                   pick[miss] <- st_nearest_feature(st_sub[miss, ], blk_sub)
                 }

                 out[st_sub$.row] <- zone_from_code(blk_sub$manz_ccnct[pick])
               }
               out
             }

##==: 3. Prepare stations :==##
## Drop any pre-existing zone column so re-runs don't accumulate `i.zone` duplicates
if ("zone" %in% names(stations)) stations[, zone := NULL]

stations[, census_year := fcase(year %in% c(2006, 2010),       2005L,
                               year %in% c(2014, 2018, 2022), 2018L)]

## Warn if any mpio_code is non-numeric (would silently become NA after as.integer)
bad_mpio <- unique(as.character(stations$mpio_code[
  !is.na(stations$mpio_code) &
  !grepl("^[0-9]{1,5}$", as.character(stations$mpio_code))
]))
if (length(bad_mpio) > 0) {
  warning("Non-numeric mpio_code values will be coerced to NA: ",
          paste(bad_mpio, collapse = ", "))
}

## Normalize municipality code to 5-digit zero-padded string (matches substr(manz_ccnct, 1, 5))
stations[, mpio_code := formatC(as.integer(mpio_code), width = 5, flag = "0")]

##==: 4. Build station sf and assign zone :==##
st_2005 <- to_station_sf(stations[census_year == 2005L], st_crs(blk_2005))
st_2018 <- to_station_sf(stations[census_year == 2018L], st_crs(blk_2018))

z_2005 <- data.table(station_id = st_2005$station_id,
                     year       = st_2005$year,
                     zone       = assign_zone(st_2005, blk_2005))

z_2018 <- data.table(station_id = st_2018$station_id,
                     year       = st_2018$year,
                     zone       = assign_zone(st_2018, blk_2018))

zones <- rbind(z_2005, z_2018)

##==: 5. Merge zone into stations panel :==##
stations <- zones[stations, on = c("station_id", "year")]
stations[, census_year := NULL]

##==: 6. Export :==##
write_release <- function(x, base_path) {
                 export(x, paste0(base_path, ".parquet"))
                 export(x, paste0(base_path, ".csv"))
               }

write_release(stations, "output/databases/stations")
