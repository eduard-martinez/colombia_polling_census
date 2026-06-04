## R version 4.5.2
## Last run 11-05-26

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##
mnz_2005 <- st_read("data/processed/03_census_blocks/mnz_sector_2005.gpkg")
mnz_2018 <- st_read("data/processed/03_census_blocks/mnz_section_2018.gpkg")
census   <- import("data/processed/03_census_blocks/census_covars.parquet")

##==: 2. Complete mgn code for every block :==##
mnz_2005 <- mnz_2005 %>%
            mutate(
              manz_ccnct = str_pad(
                as.character(manz_ccnct),
                width = 22,
                side = "right",
                pad = "0"))

mnz_2018 <- mnz_2018 %>%
            mutate(manz_ccnct = str_pad(as.character(manz_ccnct),
                   width = 22,
                   side = "right",
                   pad = "0"))

##==: 3. Census for 2005 and 2018 :==##
census_2005 <- census %>% filter(year == "2005")
census_2018 <- census %>% filter(year == "2018")

##==: 4. Filter geometry :==##
mnz_2005_filtered <- mnz_2005 %>% filter(manz_ccnct %in% census_2005$id)
mnz_2018_filtered <- mnz_2018 %>% filter(manz_ccnct %in% census_2018$id)

##==: 5. Export :==##
st_write(mnz_2005_filtered, "data/processed/03_census_blocks/filtered_blocks_2005.gpkg", delete_dsn = TRUE)
st_write(mnz_2018_filtered, "data/processed/03_census_blocks/filtered_blocks_2018.gpkg", delete_dsn = TRUE)
