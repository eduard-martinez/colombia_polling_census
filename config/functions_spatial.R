## =============================================================================
## Shared functions: census block to polling place assignment
## Method: Progressive buffer + rounds (station -> block) + tolerance rule
## A block can be assigned to multiple stations (long table output).
## =============================================================================

##==: 0. Initial setup :==##

source("config/packages.R")

##==: 1. Initial setup :==##

base <- "."

path_stations <- file.path(base, "output/databases/", "stations.parquet")
path_mnz_05  <- file.path(base, "data/processed/03_census_blocks/filtered_blocks_2005.gpkg")
path_mnz_18  <- file.path(base, "data/processed/03_census_blocks/filtered_blocks_2018.gpkg")
path_censo   <- file.path(base, "data/processed/03_census_blocks/census_covars.parquet")
dir_out      <- file.path(base, "data/processed/04_assignment")

##==: 2. Algorithm parameters :==##

buffer_levels      <- c(500, 1000, 2000, 3000, 4000, 5000)
n_rounds_per_level <- 3

##==: 3. Data loading :==##

load_stations <- function(year) {

                stations_raw <- as.data.table(arrow::read_parquet(path_stations))

                cat(sprintf("  Loaded filtered stations: %d\n", nrow(stations_raw)))

                # Convert to sf to extract coordinates properly
                stations_sf <- stations_raw[!is.na(coord_x) & !is.na(coord_y)] %>%
                              st_as_sf(coords = c("coord_x", "coord_y"), crs = 4326, remove = FALSE)

                coords <- st_coordinates(stations_sf)
                dt <- as.data.table(st_drop_geometry(stations_sf))
                dt[, lon := coords[, 1]]
                dt[, lat := coords[, 2]]

                dt[, station_id := as.character(station_id)]

                # Drop stations flagged excluded == 1
                n_before <- nrow(dt)
                dt <- dt[is.na(excluded) | excluded != 1]
                cat(sprintf("  Stations after dropping excluded == 1: %d / %d\n", nrow(dt), n_before))

                # Filter by year
                n_before <- nrow(dt)
                target_yr <- year
                dt <- dt[year == target_yr]
                cat(sprintf("  Stations after filtering by year: %d / %d\n", nrow(dt), n_before))

                dt[, mpio := trimws(as.character(mpio_code))]

                dt[, capacity := as.numeric(registered_voters)]

                # Filter by capacity
                n_before <- nrow(dt)
                dt <- dt[!is.na(capacity) & capacity > 0]
                cat(sprintf("  Stations with capacity: %d / %d\n", nrow(dt), n_before))

                dt
              }


              load_blocks <- function(census_year) {

                path     <- if (census_year == 2005) path_mnz_05 else path_mnz_18
                yr_label <- as.character(census_year)

                cat("  Loading census blocks", census_year, "...\n")
                sf_use_s2(FALSE)
                mnz_sf    <- st_read(path, quiet = TRUE)
                mnz_sf    <- st_transform(mnz_sf, 4326)
                mnz_sf    <- st_make_valid(mnz_sf)
                mnz_sf    <- mnz_sf[!st_is_empty(st_geometry(mnz_sf)), ]

                centroids <- st_point_on_surface(mnz_sf)
                sf_use_s2(TRUE)

                coords <- st_coordinates(centroids)
                dt <- as.data.table(st_drop_geometry(mnz_sf))
                dt[, lon        := coords[, 1]]
                dt[, lat        := coords[, 2]]
                dt[, block_code := {
                  codes <- as.character(manz_ccnct)
                  paste0(codes, strrep("0", 22L - nchar(codes)))
                }]
                dt[, mpio  := trimws(as.character(cod_mpio))]

                dt[, geom := st_geometry(mnz_sf)]

                cat("  Joining census population...\n")
                pop <- as.data.table(read_parquet(path_censo))
                pop <- pop[year == yr_label,
                           .(block_code = as.character(id), population = total_voting_age)]
                dt <- merge(dt, pop, by = "block_code", all.x = TRUE)

                med_pop <- median(dt$population, na.rm = TRUE)
                dt[is.na(population), population := pmax(1L, as.integer(med_pop))]
                dt[, population := pmax(1L, as.integer(population))]

                cat(sprintf("  Blocks: %d (median pop = %d)\n", nrow(dt), as.integer(med_pop)))
                dt
              }

##==: 4. Assignment algorithm :==##

## Each station independently evaluates its candidate blocks.
## A block can be accepted by more than one station (long table).
## Each station has its own population accumulator (cum_pop[j]).
## Closure (station_open[j] <- FALSE) occurs when capacity is crossed.

assign_buffer_rondas <- function(mnz_sub, stations_sub,
                                 buffer_levels      = get("buffer_levels",      envir = .GlobalEnv),
                                 n_rounds_per_level = get("n_rounds_per_level", envir = .GlobalEnv)) {

                        n_mnz  <- nrow(mnz_sub)
                        n_pues <- nrow(stations_sub)

                        # Distance matrix [blocks x stations] in metres - distance to polygon edge
                        # Use st_distance for accurate edge distances on rural sectors (large polygons)
                        if ("geom" %in% names(mnz_sub)) {
                          sf_use_s2(FALSE)
                          mnz_geom    <- st_sfc(mnz_sub$geom, crs = 4326)
                          stations_pts <- st_as_sf(stations_sub[, .(lon, lat)],
                                                  coords = c("lon", "lat"), crs = 4326)
                          d_units <- suppressWarnings(
                            st_distance(mnz_geom, stations_pts)
                          )
                          # Convert units object to plain numeric matrix
                          d_full <- matrix(as.numeric(d_units), nrow = n_mnz, ncol = n_pues)
                          sf_use_s2(TRUE)
                        } else {
                          # Fallback to centroid-based distance
                          coords_m <- as.matrix(mnz_sub[,     c("lon", "lat")])
                          coords_p <- as.matrix(stations_sub[, c("lon", "lat")])
                          d_full   <- geodist(coords_m, coords_p, measure = "geodesic")
                        }

                        # Rural vs urban classification by 6th character of the DANE block code:
                        #   "1" = urban manzana, "2" = rural settlement, "3" = rural sector / section
                        block_class  <- substr(as.character(mnz_sub$block_code), 6, 6)
                        is_rural_blk <- block_class %in% c("2", "3")
                      
                        # Per-station state
                        accepted      <- vector("list", n_pues)  # accepted[[j]] = indices of accepted blocks
                        cum_pop       <- rep(0.0, n_pues)
                        cap           <- stations_sub$capacity
                        station_open  <- rep(TRUE, n_pues)
                      
                        # Diagnostic counters
                        n_first_assign  <- 0L  # first-block-per-station (capacity rule overrides)
                        n_urban_accept  <- 0L  # blocks accepted that are urban
                        n_rural_accept  <- 0L  # blocks accepted that are rural
                        n_overcap       <- 0L  # accepts that exceeded capacity
                      
                        total_rounds <- length(buffer_levels) * n_rounds_per_level
                      
                        for (round in seq_len(total_rounds)) {
                      
                          level_idx <- ceiling(round / n_rounds_per_level)
                          buffer_m  <- buffer_levels[level_idx]
                      
                          for (j in seq_len(n_pues)) {
                      
                            if (!station_open[j]) next
                      
                            d      <- d_full[, j]
                            in_buf <- which(d <= buffer_m)
                            if (length(accepted[[j]]) > 0)
                              in_buf <- setdiff(in_buf, accepted[[j]])
                            if (!length(in_buf)) next
                      
                            pending <- in_buf[order(d[in_buf])]
                      
                            for (i in pending) {
                              pop_i      <- mnz_sub$population[i]
                              pct_before <- (cum_pop[j]         - cap[j]) / cap[j]
                              pct_after  <- (cum_pop[j] + pop_i - cap[j]) / cap[j]
                              rural_i    <- is_rural_blk[i]
                              is_first   <- length(accepted[[j]]) == 0
                      
                              # Decision rules in priority order:
                              #   1. First block to station: always accept (minimum capacity rule).
                              #      The first assignment is never reverted by capacity even if it
                              #      overshoots target by 200% or more.
                              #   2. Block fits within capacity: accept normally.
                              #   3. Otherwise: adaptive criterion pct_after <= abs(pct_before);
                              #      rejection closes the station for the rest of the run.
                              if (is_first) {
                                accepted[[j]]  <- c(accepted[[j]], i)
                                cum_pop[j]     <- cum_pop[j] + pop_i
                                n_first_assign <- n_first_assign + 1L
                                if (pct_after > 0) n_overcap <- n_overcap + 1L
                                if (rural_i) n_rural_accept <- n_rural_accept + 1L
                                else         n_urban_accept <- n_urban_accept + 1L
                      
                              } else if (pct_after <= 0) {
                                accepted[[j]] <- c(accepted[[j]], i)
                                cum_pop[j]    <- cum_pop[j] + pop_i
                                if (rural_i) n_rural_accept <- n_rural_accept + 1L
                                else         n_urban_accept <- n_urban_accept + 1L
                      
                              } else {
                                # Standard capacity check (urban fallback / rural in second buffer level).
                                # Uses adaptive criterion: pct_after <= abs(pct_before).
                                # Allows overage proportional to previous slack.
                                accept <- pct_after <= abs(pct_before)
                      
                                if (accept) {
                                  accepted[[j]] <- c(accepted[[j]], i)
                                  cum_pop[j]    <- cum_pop[j] + pop_i
                                  n_overcap     <- n_overcap + 1L
                                  if (rural_i) n_rural_accept <- n_rural_accept + 1L
                                  else         n_urban_accept <- n_urban_accept + 1L
                                } else {
                                  station_open[j] <- FALSE
                                  break
                                }
                              }
                            }
                          }
                        }

  # Post-processing: stations with center poblado (code 2) claim nearby unassigned blocks
  assigned_mnz_global <- unique(unlist(accepted))
                          for (j in seq_len(n_pues)) {
                            if (!station_open[j]) next  # Skip closed stations
                        
                            # Check if this station accepted a center poblado (code 2)
                            accepted_codes <- substr(as.character(mnz_sub$block_code[accepted[[j]]]), 6, 6)
                            has_code2 <- "2" %in% accepted_codes
                        
                            if (has_code2) {
                              d_j <- d_full[, j]
                              unassigned_5km <- which(d_j <= 5000 & !( seq_len(n_mnz) %in% assigned_mnz_global ))
                              pct_before <- (cum_pop[j] - cap[j]) / cap[j]
                        
                              for (i_near in unassigned_5km[order(d_j[unassigned_5km])]) {
                                if (!station_open[j]) break
                                pop_near <- mnz_sub$population[i_near]
                                pct_after <- (cum_pop[j] + pop_near - cap[j]) / cap[j]
                        
                                if (pct_after <= abs(pct_before)) {
                                  accepted[[j]] <- c(accepted[[j]], i_near)
                                  cum_pop[j] <- cum_pop[j] + pop_near
                                  assigned_mnz_global <- c(assigned_mnz_global, i_near)
                                  if (cum_pop[j] >= cap[j]) station_open[j] <- FALSE
                                }
                              }
                            }
                          }

  # Fallback: assign closest block in municipality to stations without any assignment
  orphan_stations <- which(sapply(accepted, length) == 0)
                      if (length(orphan_stations) > 0) {
                        for (j in orphan_stations) {
                          d_j <- d_full[, j]
                          closest_mnz_idx <- which.min(d_j)
                          accepted[[j]] <- closest_mnz_idx
                          cum_pop[j] <- mnz_sub$population[closest_mnz_idx]
                        }
                      }
                    list(accepted        = accepted,
                         d_full          = d_full,
                         cum_pop         = cum_pop,
                         station_open    = station_open,
                         n_first_assign  = n_first_assign,
                         n_urban_accept  = n_urban_accept,
                         n_rural_accept  = n_rural_accept,
                         n_overcap       = n_overcap)
                  }

##==: 5. Output tables :==##
##
## build_result: LONG table, one row per (block, station) pair.
## A block can appear in multiple rows if accepted by multiple stations.
##
## build_stations_summary: one row per station with:
##   station_id, blocks_assigned, blocks_shared, station_population,
##   capacity, capacity_difference, pct_overshoot

build_result <- function(mnz_sub, stations_sub, accepted, d_full, mpio, year) {

                n_pues <- nrow(stations_sub)

                rows <- lapply(seq_len(n_pues), function(j) {
                  idx <- accepted[[j]]
                  if (!length(idx)) return(NULL)
                  data.table(
                    block_code = mnz_sub$block_code[idx],
                    station_id = stations_sub$station_id[j],
                    distance_m = d_full[cbind(idx, j)],
                    population = mnz_sub$population[idx]
                  )
                })

                long <- rbindlist(rows, use.names = TRUE)

                # Unassigned blocks: one row with NA
                assigned_mnz <- unique(long$block_code)
                unassigned   <- mnz_sub[!block_code %in% assigned_mnz]
                if (nrow(unassigned) > 0) {
                  long <- rbindlist(list(long, data.table(
                    block_code = unassigned$block_code,
                    station_id = NA_character_,
                    distance_m = NA_real_,
                    population = unassigned$population
                  )), fill = TRUE)
                }

                long[, mpio := mpio]
                long[, year      := year]
                long[, method    := "buffer_rondas"]

                # Add per-station capacity and accumulated population
                pop_by_station <- long[!is.na(station_id),
                                       .(station_population = sum(population)),
                                       by = station_id]
                cap_stations <- as.data.table(stations_sub)[, .(station_id, capacity)]

                long <- merge(long, pop_by_station, by = "station_id", all.x = TRUE)
                long <- merge(long, cap_stations,   by = "station_id", all.x = TRUE)

                long[, capacity_difference := capacity - station_population]
                long[, pct_overshoot       := round(
                  100 * (station_population - capacity) / capacity, 2)]

                setcolorder(long, c("year", "method", "mpio",
                                    "block_code", "station_id", "distance_m", "population",
                                    "capacity", "station_population",
                                    "capacity_difference", "pct_overshoot"))
                long[]
              }


build_stations_summary <- function(res_dt, stations_sub, mpio, year) {
                      
                        assigned <- res_dt[!is.na(station_id)]
                      
                        # Blocks assigned to more than one station
                        shared_mnz <- assigned[, .N, by = block_code][N > 1, block_code]
                      
                        # Per-station load + distance metrics (population-weighted average).
                        # Zone is no longer computed here: it lives in stations.parquet.
                        load <- assigned[, .(
                            blocks_assigned    = .N,
                            blocks_shared      = sum(block_code %in% shared_mnz),
                            station_population = sum(population),
                            mean_distance      = weighted.mean(distance_m, population, na.rm = TRUE)
                          ), by = station_id]
                      
                        out <- merge(as.data.table(stations_sub)[, .(station_id, capacity)],
                                     load, by = "station_id", all.x = TRUE)
                      
                        out[is.na(blocks_assigned),    blocks_assigned    := 0L]
                        out[is.na(blocks_shared),      blocks_shared      := 0L]
                        out[is.na(station_population), station_population := 0]
                      
                        out[, capacity_difference := capacity - station_population]
                        out[, pct_overshoot       := round(
                          100 * (station_population - capacity) / capacity, 2)]
                      
                        out[, mpio := mpio]
                        out[, year      := year]
                        out[, method    := "buffer_rondas"]
                      
                        setcolorder(out, c("year", "method", "mpio", "station_id",
                                           "blocks_assigned", "blocks_shared", "station_population",
                                           "mean_distance", "capacity", "capacity_difference", "pct_overshoot"))
                        out[]
                      }


compute_validation <- function(res_dt, stations_sub, mpio, year) {

                      assigned <- res_dt[!is.na(station_id)]

                      n_blocks       <- uniqueN(res_dt$block_code)
                      n_assigned     <- uniqueN(assigned$block_code)
                      n_shared       <- sum(assigned[, .N, by = block_code]$N > 1)
                      pct_unassigned <- 100 * (n_blocks - n_assigned) / n_blocks

                      wtd_q <- function(x, w, p) {
                        ord <- order(x); x <- x[ord]; w <- w[ord]
                        cs  <- cumsum(w) / sum(w)
                        x[which(cs >= p)[1]]
                      }

                      load <- assigned[, .(total_pop = sum(population)), by = station_id]
                      load <- merge(load, as.data.table(stations_sub)[, .(station_id, capacity)],
                                    by = "station_id", all.y = TRUE)
                      load[is.na(total_pop), total_pop := 0]
                      load[, overage_pct := 100 * (total_pop - capacity) / capacity]

                      w <- assigned$population; d <- assigned$distance_m
                      data.table(
                        mpio        = mpio,
                        year             = year,
                        method           = "buffer_rondas",
                        n_blocks         = n_blocks,
                        n_assigned       = n_assigned,
                        n_shared         = n_shared,
                        n_stations_used  = uniqueN(assigned$station_id),
                        dist_median      = if (n_assigned > 0) wtd_q(d, w, 0.50) else NA_real_,
                        dist_mean        = if (n_assigned > 0) weighted.mean(d, w) else NA_real_,
                        dist_p75         = if (n_assigned > 0) wtd_q(d, w, 0.75) else NA_real_,
                        dist_p95         = if (n_assigned > 0) wtd_q(d, w, 0.95) else NA_real_,
                        dist_max         = if (n_assigned > 0) max(d) else NA_real_,
                        capacity_ok      = all(load$total_pop <= load$capacity),
                        n_stations_over10 = sum(load$overage_pct > 10, na.rm = TRUE),
                        pct_unassigned   = round(pct_unassigned, 2)
                      )
                    }

##==: 6. Main loop by year :==##

run_assignment_buffer <- function(year, census_year, pilot_mpios = NULL,
                                  buf_levels         = buffer_levels,
                                  rounds_per_level   = n_rounds_per_level) {

                        dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

                        tol_msg <- sprintf("adaptive: pct_after <= abs(pct_before)")

                        cat("\n=========================================================\n")
                        cat(sprintf(" PROGRESSIVE BUFFERS: %s m | Year: %d\n",
                                    paste(buf_levels, collapse = " -> "), year))
                        cat(sprintf(" Rounds/level: %d | Criterion: %s\n", rounds_per_level, tol_msg))
                        cat(" Shared blocks: allowed (long table output)\n")
                        cat("=========================================================\n")

                        cat("Loading polling stations...\n")
                        stations <- load_stations(year)

                        mnz <- load_blocks(census_year)

                        all_mpios <- intersect(unique(stations$mpio), unique(mnz$mpio))
                        run_mpios <- if (!is.null(pilot_mpios)) {
                                       pilot_chr <- formatC(as.integer(pilot_mpios), width = 5, flag = "0")
                                       intersect(pilot_chr, all_mpios)
                                     } else all_mpios
                        cat(sprintf("\nMunicipalities to run: %d\n", length(run_mpios)))

                        if (length(run_mpios) == 0) {
                          cat("  WARNING: No municipalities to process. Check mpio values in stations and mnz.\n")
                          cat("  Stations municipalities:", paste(unique(stations$mpio), collapse = ", "), "\n")
                          cat("  Blocks municipalities:", paste(unique(mnz$mpio), collapse = ", "), "\n")
                          return(NULL)
                        }

                        results_list    <- vector("list", length(run_mpios))
                        validation_list <- vector("list", length(run_mpios))
                        stations_list    <- vector("list", length(run_mpios))

                        for (idx in seq_along(run_mpios)) {
                          mpio_code <- run_mpios[idx]
                          mpio <- mpio_code

                          mpio_filter <- mpio_code
                          stations_sub <- stations[mpio == mpio_filter]
                          mnz_sub     <- mnz[mpio == mpio_filter & !is.na(lon) & !is.na(lat)]
                          n_mnz  <- nrow(mnz_sub)
                          n_pues <- nrow(stations_sub)

                          cat(sprintf("\n[%d/%d] %s | blocks=%d stations=%d",
                                      idx, length(run_mpios), mpio, n_mnz, n_pues))
                          if (n_mnz == 0 || n_pues == 0) { cat(" SKIP\n"); next }

                          res_list <- assign_buffer_rondas(mnz_sub, stations_sub,
                                                           buf_levels, rounds_per_level)
                          res_dt   <- build_result(mnz_sub, stations_sub,
                                                   res_list$accepted, res_list$d_full, mpio, year)
                          res_dt[,     method := "buffer_rondas_adaptive"]

                          val_dt   <- compute_validation(res_dt, stations_sub, mpio, year)
                          val_dt[,     method := "buffer_rondas_adaptive"]

                          stations_dt <- build_stations_summary(res_dt, stations_sub, mpio, year)
                          stations_dt[, method := "buffer_rondas_adaptive"]

                          cat(sprintf(" | assigned=%d/%d shared=%d capacity_ok=%s median=%.0fm over10=%d",
                                      val_dt$n_assigned, n_mnz, val_dt$n_shared,
                                      val_dt$capacity_ok, val_dt$dist_median, val_dt$n_stations_over10))
                          cat(sprintf(" | urban=%d rural=%d firstovr=%d overcap=%d\n",
                                      res_list$n_urban_accept, res_list$n_rural_accept,
                                      res_list$n_first_assign, res_list$n_overcap))

                          results_list[[idx]]    <- res_dt
                          validation_list[[idx]] <- val_dt
                          stations_list[[idx]]    <- stations_dt
                        }

                        results_all    <- rbindlist(results_list,    use.names = TRUE, fill = TRUE)
                        validation_all <- rbindlist(validation_list, use.names = TRUE, fill = TRUE)
                        stations_all    <- rbindlist(stations_list,    use.names = TRUE, fill = TRUE)

                        out_assign  <- file.path(dir_out, sprintf("assignment_%d.parquet", year))
                        out_stations <- file.path(dir_out, sprintf("polling_place_summary_%d_adaptive.parquet",       year))

                        write_parquet(results_all, out_assign)
                        write_parquet(stations_all, out_stations)

                        cat(sprintf("\n--- YEAR %d DONE ---\n", year))
                        cat(sprintf("  Assignments  : %d rows -> %s\n", nrow(results_all), out_assign))
                        cat(sprintf("  Station summary: %d rows -> %s\n", nrow(stations_all), out_stations))

                        invisible(list(assignments = results_all,
                                       stations     = stations_all))
                      }
