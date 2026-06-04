## R version 4.5.2
## Last run 11-05-26
## Create electoral panel

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##
panel_2006 <- import("data/processed/02_electoral_panel/electoral_stations_2006.parquet")
panel_2010 <- import("data/processed/02_electoral_panel/electoral_stations_2010.parquet")
panel_2014 <- import("data/processed/02_electoral_panel/electoral_stations_2014.parquet")
panel_2018 <- import("data/processed/02_electoral_panel/electoral_stations_2018.parquet")
panel_2022 <- import("data/processed/02_electoral_panel/electoral_stations_2022.parquet")

dic_polling_stations_06 <- import("data/raw/electoral/stations_dict_2006.parquet")
dic_polling_stations_10 <- import("data/raw/electoral/stations_dict_2010.parquet")
dic_polling_stations_14 <- import("data/raw/electoral/stations_dict_2014.parquet")
dic_polling_stations_18 <- import("data/raw/electoral/stations_dict_2018.parquet")
dic_polling_stations_22 <- import("data/raw/electoral/stations_dict_2022.parquet")

dic_master <- import("output/databases/stations.parquet")

##==: 2. Clean department and municipality :==##
clean_enie <- function(df) {
              df %>%
              mutate(
              dpto_name = str_replace_all(dpto_name, "(\\w)/(\\w)", "\\1N\\2"),
              mpio_name = str_replace_all(mpio_name, "(\\w)/(\\w)", "\\1N\\2"),
              dpto_name = str_replace_all(dpto_name, "NORTE DE SAN$", "NORTE DE SANTANDER")
              )}

panel_2006 <- clean_enie(panel_2006)
panel_2010 <- clean_enie(panel_2010)
panel_2014 <- clean_enie(panel_2014)
panel_2018 <- clean_enie(panel_2018)
panel_2022 <- clean_enie(panel_2022)

##==: 3. Remove NA polling stations :==##
remove_na_stations <- function(df) {
                      df %>%
                        filter(!is.na(station_id) & !is.na(polling_station_name))}

panel_2006 <- remove_na_stations(panel_2006)
panel_2010 <- remove_na_stations(panel_2010)
panel_2014 <- remove_na_stations(panel_2014)
panel_2018 <- remove_na_stations(panel_2018)
panel_2022 <- remove_na_stations(panel_2022)

##==: 4. Transform to long format :==##
process_election <- function(panel, yr) {

                    ## 2006 has station_id as character; coerce to numeric for consistency
                    if (yr == 2006) {
                      panel <- panel %>% mutate(station_id = as.numeric(station_id))
                    }

                    ## Aggregate by voting location
                    panel_agg <- panel %>%
                      mutate(year = yr) %>%
                      group_by(
                        station_id,
                        polling_station_name,
                        dpto_name,
                        mpio_name,
                        year
                      ) %>%
                      summarise(
                        across(matches("_r1$") & where(is.numeric), \(x) sum(x, na.rm = TRUE)),
                        .groups = "drop"
                      )

                    ## Extract all votes including blank and invalid
                    vote_cols_r1 <- panel_agg %>%
                      select(matches("_r1$")) %>%
                      names() %>%
                      str_remove("_r1$") %>%
                      setdiff(c("total"))

                    ## Transform first round
                    result_r1 <- panel_agg %>%
                      select(
                        station_id,
                        polling_station_name,
                        dpto_name,
                        mpio_name,
                        year,
                        all_of(paste0(vote_cols_r1, "_r1"))
                      ) %>%
                      pivot_longer(
                        cols = all_of(paste0(vote_cols_r1, "_r1")),
                        names_pattern = "(.*)_r1",
                        names_to = "candidate",
                        values_to = "votes_r1"
                      ) %>%
                      mutate(
                        candidate = case_when(
                          candidate == "blank"    ~ "blank_votes",
                          candidate == "null"     ~ "invalid_votes",
                          candidate == "unmarked" ~ "unmarked",
                          TRUE ~ candidate
                        )
                      ) %>%
                      group_by(
                        station_id,
                        polling_station_name,
                        dpto_name,
                        mpio_name,
                        year,
                        candidate
                      ) %>%
                      summarise(votes_r1 = sum(votes_r1, na.rm = TRUE), .groups = "drop")

                    ## Second round (if the year has _r2 columns)
                    if (any(grepl("_r2$", names(panel)))) {

                      panel_agg_r2 <- panel %>%
                        mutate(year = yr) %>%
                        group_by(
                          station_id,
                          polling_station_name,
                          dpto_name,
                          mpio_name,
                          year
                        ) %>%
                        summarise(
                          across(matches("_r2$") & where(is.numeric), \(x) sum(x, na.rm = TRUE)),
                          .groups = "drop"
                        )

                      vote_cols_r2 <- panel_agg_r2 %>%
                        select(matches("_r2$")) %>%
                        names() %>%
                        str_remove("_r2$") %>%
                        setdiff(c("total"))

                      result_r2 <- panel_agg_r2 %>%
                        select(station_id, all_of(paste0(vote_cols_r2, "_r2"))) %>%
                        pivot_longer(
                          cols = all_of(paste0(vote_cols_r2, "_r2")),
                          names_pattern = "(.*)_r2",
                          names_to = "candidate",
                          values_to = "votes_r2"
                        ) %>%
                        mutate(
                          candidate = case_when(
                            candidate == "blank"    ~ "blank_votes",
                            candidate == "null"     ~ "invalid_votes",
                            candidate == "unmarked" ~ "unmarked",
                            TRUE ~ candidate
                          )
                        ) %>%
                        group_by(station_id, candidate) %>%
                        summarise(votes_r2 = sum(votes_r2, na.rm = TRUE), .groups = "drop")

                      result <- result_r1 %>%
                        left_join(
                          result_r2 %>%
                            select(station_id, candidate, votes_r2),
                          by = c("station_id", "candidate")
                        )

                    } else {

                      result <- result_r1 %>%
                        mutate(votes_r2 = NA_real_)
                    }

                    result
                  }

electoral_panel <- bind_rows(
                    process_election(panel_2006, 2006),
                    process_election(panel_2010, 2010),
                    process_election(panel_2014, 2014),
                    process_election(panel_2018, 2018),
                    process_election(panel_2022, 2022)
                    ) %>%
                    arrange(year, station_id, candidate)

##==: 5. Clean polling station names :==##
electoral_panel <- electoral_panel %>%
                   mutate(
                   polling_station_name =
                        str_replace_all(
                          polling_station_name,
                          "(\\w)/(\\w)",
                          "\\1N\\2"))

##==: 6. Combine polling station dictionaries by year :==##
dic_polling_stations <- bind_rows(
                        dic_polling_stations_06 %>% mutate(year = 2006),
                        dic_polling_stations_10 %>% mutate(year = 2010),
                        dic_polling_stations_14 %>% mutate(year = 2014),
                        dic_polling_stations_18 %>% mutate(year = 2018),
                        dic_polling_stations_22 %>% mutate(year = 2022))

##==: 7. Join with electoral panel :==##
electoral_panel <- electoral_panel %>%
                   left_join(
                   dic_polling_stations,
                   by = c("station_id", "year")) %>%
                   mutate(station_id = as.character(station_id))

##==: 8. Prepare master dictionary :==##
dic_master <- dic_master %>% select(station_id, mpio_code) %>%
                             distinct(station_id, mpio_code) %>%
                             mutate(station_id = as.character(station_id))

##==: 9. Add municipality code :==##
electoral_panel <- electoral_panel %>%
                   left_join(dic_master, by = c("station_id"))

##==: 10. Calculate total votes by polling station :==##
electoral_panel <- electoral_panel %>%
                   group_by(station_id, year) %>%
                   mutate(
                   total_votes_r1 = sum(votes_r1, na.rm = TRUE),
                   total_votes_r2 =
                        ifelse(
                        all(is.na(votes_r2)),
                        NA_real_,
                        sum(votes_r2, na.rm = TRUE))
                  ) %>%
                  ungroup()

##==: 11. Select and order final columns :==##
electoral_panel <- electoral_panel %>%
                   select(
                   station_id,
                   year,
                   mpio_code,
                   candidate,
                   votes_r1,
                   votes_r2,
                   registered_voters,
                   registered_men,
                   registered_women,
                   total_votes_r1,
                   total_votes_r2)

##==: 12. Filter :==##
electoral_panel_na <- electoral_panel %>%
                      filter(is.na(registered_voters)) %>%
                      distinct(station_id, year, mpio_code)

electoral_panel <- filter(electoral_panel,
                          !is.na(electoral_panel$registered_voters))

##==: 13. Split panels :==##
panel_r1 <- electoral_panel %>%
            filter(!is.na(votes_r1)) %>%
            select(station_id, year, mpio_code, candidate,
                   votes_r1, registered_voters, registered_men, registered_women, total_votes_r1)

panel_r2 <- electoral_panel %>%
            filter(!is.na(votes_r2)) %>%
            select(station_id, year, mpio_code, candidate,
                   votes_r2, registered_voters, registered_men, registered_women, total_votes_r2)

##==: 14. Export electoral panel :==##
write_release <- function(x, base_path) {
                 export(x, paste0(base_path, ".parquet"))
                 export(x, paste0(base_path, ".csv"))
               }

write_release(panel_r1, "output/databases/votes_r1")
write_release(panel_r2, "output/databases/votes_r2")
