## R version 4.5.2
## Last run 13-05-26
## Cross electoral results with geocoded polling stations

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##

## Elections
panel_2006 <- import("data/raw/electoral/electoral_results_2006.parquet")
panel_2010 <- import("data/raw/electoral/electoral_results_2010.parquet")
panel_2014 <- import("data/raw/electoral/electoral_results_2014.parquet")
panel_2018 <- import("data/raw/electoral/electoral_results_2018.parquet")
panel_2022 <- import("data/raw/electoral/electoral_results_2022.parquet")


## Polling places
dic_2006 <- import("data/raw/electoral/stations_coords_2006.parquet")
dic_2010 <- import("data/raw/electoral/stations_coords_2010.parquet")
dic_2014 <- import("data/raw/electoral/stations_coords_2014.parquet")
dic_2018 <- import("data/raw/electoral/stations_coords_2018.parquet")
dic_2022 <- import("data/raw/electoral/stations_coords_2022.parquet") 

##==: 2. Clean and Standardize Variables :==##
normalize_text <- function(x) {
                  x %>%
                    str_to_upper() %>%
                    str_trim()}

clean_enie <- function(df) {
              df %>%
              mutate(
              dpto_name = str_replace_all(
              dpto_name,"(\\w)/(\\w)",
              "\\1N\\2"),
              
              mpio_name = str_replace_all(
              mpio_name,"(\\w)/(\\w)",
              "\\1N\\2"),
              
              dpto_name = str_replace_all(
              dpto_name,"NORTE DE SAN$",
              "NORTE DE SANTANDER"))}

clean_geo <- function(df) {
             df %>%
             clean_enie() %>%
             mutate(
             dpto_name = normalize_text(dpto_name),
             mpio_name = normalize_text(mpio_name))}

panel_2006 <- clean_geo(panel_2006)
panel_2010 <- clean_geo(panel_2010)
panel_2014 <- clean_geo(panel_2014)
panel_2018 <- clean_geo(panel_2018)
panel_2022 <- clean_geo(panel_2022)

dic_2006 <- clean_geo(dic_2006)
dic_2010 <- clean_geo(dic_2010)
dic_2014 <- clean_geo(dic_2014)
dic_2018 <- clean_geo(dic_2018)
dic_2022 <- clean_geo(dic_2022)

##==: 3. Create Registraduria Codes :==##
create_code <- function(df) {
               df %>%
               mutate(
               regist_id = paste0(dd, mm, zz, pp))}

panel_2006 <- create_code(panel_2006)
panel_2010 <- create_code(panel_2010)
panel_2014 <- create_code(panel_2014)
panel_2018 <- create_code(panel_2018)
panel_2022 <- create_code(panel_2022)


##==: 4. Standardize Registraduria Codes :==##
standardize_regist_id <- function(dic, nchar_code) {
                         dic %>%
                         mutate(
                         regist_id = str_pad(
                         as.character(regist_id),
                         nchar_code,
                         pad = "0"))}

dic_2006 <- standardize_regist_id(dic_2006, 9)
dic_2010 <- standardize_regist_id(dic_2010, 7)
dic_2014 <- standardize_regist_id(dic_2014, 7)
dic_2018 <- standardize_regist_id(dic_2018, 7)
dic_2022 <- standardize_regist_id(dic_2022, 7)

##==: 5. Merge Polling Place Information :==##
merge_polling_place_id <- function(panel, dic) {

                          dic_id <- dic %>%
                          select(
                          dpto_name,
                          mpio_name,
                          regist_id,
                          station_id
                          ) %>%
                          distinct()

                          panel %>%
                          mutate(
                          regist_id = as.character(regist_id)
                          ) %>%
                          left_join(
                          dic_id,
                          by = c(
                          "dpto_name",
                          "mpio_name",
                          "regist_id"))}

panel_2006 <- merge_polling_place_id(panel_2006, dic_2006)
panel_2010 <- merge_polling_place_id(panel_2010, dic_2010)
panel_2014 <- merge_polling_place_id(panel_2014, dic_2014)
panel_2018 <- merge_polling_place_id(panel_2018, dic_2018)
panel_2022 <- merge_polling_place_id(panel_2022, dic_2022)


##==: 6. Rename columns :==##
panel_2006 <- panel_2006 %>%
           rename_with(
           .fn = ~ paste0(., "_r1"),
           .cols = !matches(
           "dd|mm|zz|pp|_r1$|dpto_name|mpio_name|regist_id|station_id|polling_station_name"))

panels <- list(panel_2010, panel_2014, panel_2018, panel_2022)

panels <- lapply(panels, \(x) {
          x %>%
          rename_with(~ str_replace(., "_v1$", "_r1")) %>%
          rename_with(~ str_replace(., "_v2$", "_r2"))})

panel_2010 <- panels[[1]]
panel_2014 <- panels[[2]]
panel_2018 <- panels[[3]]
panel_2022 <- panels[[4]]

##==: 6. Reorder columns :==##
panel_2006 <- panel_2006 %>% select(dd,mm,zz,pp,station_id,regist_id,everything())
panel_2010 <- panel_2010 %>% select(dd,mm,zz,pp,station_id,regist_id,everything())
panel_2014 <- panel_2014 %>% select(dd,mm,zz,pp,station_id,regist_id,everything())
panel_2018 <- panel_2018 %>% select(dd,mm,zz,pp,station_id,regist_id,everything())
panel_2022 <- panel_2022 %>% select(dd,mm,zz,pp,station_id,regist_id,everything())

##==: 7. Export :==##
export(panel_2006, "data/processed/02_electoral_panel/electoral_stations_2006.parquet")
export(panel_2010, "data/processed/02_electoral_panel/electoral_stations_2010.parquet")
export(panel_2014, "data/processed/02_electoral_panel/electoral_stations_2014.parquet")
export(panel_2018, "data/processed/02_electoral_panel/electoral_stations_2018.parquet")
export(panel_2022, "data/processed/02_electoral_panel/electoral_stations_2022.parquet")

