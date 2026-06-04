## R version 4.5.2
## Last run 11-05-26

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##

## Urban zones 2005
urb_2005 <- st_read("data/raw/cartography/mgn_2005/mnz_2005.gpkg", quiet = TRUE) %>%
            st_make_valid() %>% 
            subset(cpob_secr==1)

## Rural zones 2005
rur_2005 <- st_read("data/raw/cartography/mgn_2005/sector_rural_2005.gpkg", quiet = TRUE) %>%
            subset(clse_clas_==3)

##  Rural population centers 2005
centros_2005 <- st_read("data/raw/cartography/mgn_2005/centros_poblados_2005.gpkg", quiet = TRUE) %>%
                st_make_valid() %>% 
                subset(clas_ccdgo == 2)

## Urban zones 2018
urb_2018 <- st_read("data/raw/cartography/mgn_2018/mnz_2018.gpkg", quiet = TRUE) %>%
            st_make_valid()

## Rural zones 2018
rur_2018 <- st_read("data/raw/cartography/mgn_2018/section_rural_2018.gpkg", quiet = TRUE) %>%
            subset(clas_ccdgo==3) 
 
##==: 2. Reproject to the same CRS :==##
rur_2005     <- st_transform(rur_2005 , st_crs(urb_2005))
centros_2005 <- st_set_crs(centros_2005, 4326)
centros_2005 <- st_transform(centros_2005 , st_crs(urb_2005))
rur_2018     <- st_transform(rur_2018 , st_crs(urb_2018))

##==: 3. Spatial Anti-Join :==##

## Join urb_2005 into a single polygon and subtract it from rur_05
urb_2005_union <- st_union(urb_2005)

## Clean up populated centers (subtract from their head towns)
sf_use_s2(FALSE)

centros_2005_clean <- st_difference(centros_2005, urb_2005_union) %>%
                      st_make_valid() %>%
                      st_collection_extract("POLYGON")

## Clean rural areas (subtract already cleaned town centers + populated centers)
centros_2005_union <- st_union(centros_2005_clean)

rur_2005_clean <- st_difference(rur_2005, st_union(urb_2005_union, centros_2005_union)) %>%
                  st_make_valid() %>%
                  st_collection_extract("POLYGON")

sf_use_s2(TRUE)


## Merge urb_2018 into a single polygon
urb_2018_union <- st_union(urb_2018)

## Repair both inputs
rur_2018 <- st_make_valid(rur_2018)
urb_2018_union <- st_make_valid(urb_2018_union)

## Subtract rur_2018 from urb_2018
sf_use_s2(FALSE)

rur_2018_clean <- st_difference(rur_2018, urb_2018_union) %>%
                  st_make_valid() %>% 
                  st_collection_extract("POLYGON")

sf_use_s2(TRUE)

##==: 4. Prepare names blocks 2005 :==##

## Urban (type = mnz)
urb_2005 <- select(urb_2005 , cod_mpio , manz_ccnct) %>% mutate(type="mnz")

## Create cod_mpio for scattered rural settlements and 
rur_2005_clean <- rur_2005_clean %>% mutate(cod_mpio = paste0(clse_mpig_,clse_mpig1))
centros_2005_clean <- centros_2005_clean %>%  mutate(cod_mpio = paste0(dpto_ccdgo,mpio_ccdgo))

## Change column name in rural base to manz_ccnct
rur_2005_clean <- rur_2005_clean %>% select(manz_ccnct = setr_ccnct,everything())
centros_2005_clean <- centros_2005_clean %>%  select(manz_ccnct = cpob_dane,everything())

## scattered rural settlements (type = sector)
rur_2005_clean <- rur_2005_clean %>% 
                  mutate(type="sector") %>% 
                  select(cod_mpio , manz_ccnct, type)

## rural populated centers (type = cpoblado)
centros_2005_clean <- centros_2005_clean %>%  
                      mutate(type = "cpoblado") %>% 
                      select(cod_mpio, manz_ccnct, type)

##==: 5. Prepare names blocks 2018 :==##

## Urban (type = mnz)
urb_2018 <- select(urb_2018 , cod_mpio , manz_ccnct) %>% mutate(type="mnz")

## Change column name in rural base to manz_ccnct
rur_2018_clean <- rur_2018_clean %>% select(manz_ccnct = secr_ccnct ,cod_mpio = mpio_cdpmp ,everything())

## Change column name in rural base to manz_ccnct
rur_2018_clean <- select(rur_2018_clean , cod_mpio , manz_ccnct) %>%
                  mutate(type="section") %>% 
                  select(cod_mpio, manz_ccnct, type)

##==: 6. Combine :==##
mnz_2005 <- rbind(urb_2005,rur_2005_clean,centros_2005_clean)
mnz_2018 <- rbind(urb_2018,rur_2018_clean)

##==: 7. Export :==##
st_write(mnz_2005 , "data/processed/03_census_blocks/mnz_sector_2005.gpkg", delete_dsn = TRUE)
st_write(mnz_2018 , "data/processed/03_census_blocks/mnz_section_2018.gpkg", delete_dsn = TRUE)

