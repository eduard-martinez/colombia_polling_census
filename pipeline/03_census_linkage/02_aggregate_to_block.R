## R version 4.5.2
## Last run 13-05-26
## Aggregate raw census micro-data (people, dwellings, households)
## to the block level for census years 2005 and 2018.

##==: 0. Initial setup :==##
rm(list = ls())
source("config/function_census.R")
source("config/packages.R")

##==: 1. Import data :==##

## People
people_2005 <- import("data/raw/census/2005/people_2005.parquet")
people_2018 <- import("data/raw/census/2018/people_2018.parquet")

## Dwellings
dwellings_2005 <- import("data/raw/census/2005/dwellings_2005.parquet")
dwellings_2018 <- import("data/raw/census/2018/dwellings_2018.parquet")

## Households
households_2005 <- import("data/raw/census/2005/households_2005.parquet")
households_2018 <- import("data/raw/census/2018/households_2018.parquet")

##==: 2. Aggregate census people by block :==##

##==: 2.1. Aggregate people in block for census 2005 :==##
block_people_2005 <- aggregate_people_block(
                     people        = people_2005,
                     block_id      = "id_2005",
                     col_sex       = "p25b_sexo",
                     col_educ      = "p44b1_tip_estud",
                     col_age       = "pc09b_edadq",
                     col_ethnicity = "p33b1_etnia",
                     educ_map = list(
                       na          = 99,
                       sin_educ    = 13,
                       basica      = 1:6,
                       tecnologica = c(7, 8),
                       superior    = 9:12
                     ),
                     age_map = list(
                       edad_1 = 1:4,
                       edad_2 = 5:6,
                       edad_3 = 7:9,
                       edad_4 = 10:12,
                       edad_5 = 13:15,
                       edad_6 = 16:23
                     ),
                     ethnicity_map = list(
                       na         = 9,
                       indigena   = 1,
                       rom        = 2,
                       raizal     = 3,
                       palenquero = 4,
                       afro       = 5,
                       ninguno    = 6
                     )
                   )

rm(people_2005)

##==: 2.2. Aggregate people in block for census 2018 :==##
block_people_2018 <- aggregate_people_block(
                     people        = people_2018,
                     block_id      = "id_2018",
                     col_sex       = "p_sexo",
                     col_educ      = "p_nivel_anosr",
                     col_age       = "p_edadr",
                     col_ethnicity = "pa1_grp_etnic",
                     educ_map = list(
                       na          = 99,
                       sin_educ    = 10,
                       basica      = 1:6,
                       tecnologica = 7,
                       superior    = c(8, 9)
                     ),
                     age_map = list(
                       edad_1 = 1:4,
                       edad_2 = 5:6,
                       edad_3 = 7:9,
                       edad_4 = 10:12,
                       edad_5 = 13:15,
                       edad_6 = 16:21
                     ),
                     ethnicity_map = list(
                       na         = 9,
                       indigena   = 1,
                       rom        = 2,
                       raizal     = 3,
                       palenquero = 4,
                       afro       = 5,
                       ninguno    = 6
                     )
                   )

rm(people_2018)

##==: 2.3. Add year and standardize block IDs :==##
setDT(block_people_2005)
setDT(block_people_2018)

block_people_2005[, year := "2005"]
block_people_2018[, year := "2018"]

setnames(block_people_2005, "id_2005", "id")
setnames(block_people_2018, "id_2018", "id")

##==: 2.4. Combine census years :==##
block_people <- bind_rows(block_people_2005, block_people_2018)

setcolorder(block_people, c(
            "id", "year", "total_people", "total_men", "total_women",
            "p_educ_none", "p_educ_basic", "p_educ_technical",
            "p_educ_higher", "p_age_0_19", "p_age_20_29",
            "p_age_30_44", "p_age_45_59", "p_age_60_74",
            "p_age_75plus", "p_eth_none", "p_eth_indigenous",
            "p_eth_rom", "p_eth_raizal", "p_eth_palenquero", "p_eth_afro"
          ))

##==: 3. Aggregate census dwellings and households by block :==##

##==: 3.1. Aggregate dwellings by block :==##

## Census 2005
block_dwellings_2005 <- aggregate_dwellings_block(
                        dwellings    = dwellings_2005,
                        block_id     = "id_2005",
                        col_services = c(
                          electricity = "v05b1_electrica",
                          sewerage    = "v05b2_alcantari",
                          water       = "v05b3_acueducto",
                          gas         = "v05b4_gas_nat",
                          phone       = "v05b5_telefono"
                        )
                      )

## Census 2018
block_dwellings_2018 <- aggregate_dwellings_block(
                        dwellings    = dwellings_2018,
                        block_id     = "id_2018",
                        col_services = c(
                          water       = "vb_acu",
                          sewerage    = "vc_alc",
                          gas         = "vd_gas",
                          electricity = "va_ee",
                          internet    = "vf_internet"
                        ),
                        col_stratum  = "va1_estrato",
                        col_internet = "vf_internet",
                        stratum_map  = list(na = 9)
                      )

##==: 3.2. Aggregate households by block :==##
setDT(households_2005)
setDT(households_2018)

## Census 2005
block_households_2005 <- households_2005[, .(
                         total_households    = .N,
                         total_persons_house = sum(hc06b_tot_per, na.rm = TRUE)),
                         by = id_2005]

## Census 2018
block_households_2018 <- households_2018[, .(
                         total_households    = .N,
                         total_persons_house = sum(ha_tot_per, na.rm = TRUE)),
                         by = id_2018]

##==: 3.3. Add year and standardize block IDs :==##
setDT(block_dwellings_2005)
setDT(block_dwellings_2018)
setDT(block_households_2005)
setDT(block_households_2018)

block_dwellings_2005[,  year := "2005"]
block_dwellings_2018[,  year := "2018"]
block_households_2005[, year := "2005"]
block_households_2018[, year := "2018"]

setcolorder(block_dwellings_2005, c("id_2005", "year"))
setcolorder(block_dwellings_2018, c("id_2018", "year"))

setnames(block_dwellings_2005,  "id_2005", "id")
setnames(block_dwellings_2018,  "id_2018", "id")
setnames(block_households_2005, "id_2005", "id")
setnames(block_households_2018, "id_2018", "id")

##==: 3.4. Combine census years :==##
dwelling_vars  <- bind_rows(block_dwellings_2005,  block_dwellings_2018)
household_vars <- bind_rows(block_households_2005, block_households_2018)

##==: 3.5. Merge dwellings and households :==##
dwelling_household_vars <- dwelling_vars %>%
                           full_join(household_vars, by = c("id", "year"))

setcolorder(dwelling_household_vars, c(
          "id", "year", "total_households", "total_persons_house", "total_dwellings",
          "d_serv_water", "d_serv_sewerage", "d_serv_electricity",
          "d_serv_gas", "d_serv_phone", "d_serv_internet",
          "d_stratum_0", "d_stratum_1", "d_stratum_2",
          "d_stratum_3", "d_stratum_4", "d_stratum_5",
          "d_stratum_6"))

##==: 4. Join people and dwellings/households :==##

##==: 4.1. Join all census variables :==##
census_vars <- block_people %>%
               full_join(dwelling_household_vars, by = c("id", "year"))

census_vars$total_persons_house <- NULL

##==: 4.2. Calculate voting-age population :==##
census_vars <- census_vars %>%
               group_by(id, year) %>%
               mutate(
                 total_voting_age = sum(
                                    p_age_20_29 +
                                    p_age_30_44 +
                                    p_age_45_59 +
                                    p_age_60_74 +
                                    p_age_75plus)
               ) %>%
               ungroup()

##==: 4.3. Order final columns :==##
setcolorder(census_vars, c("id", "year", "total_people", "total_voting_age",
            "total_men", "total_women", "total_dwellings", "total_households"))

##==: 5. Export final consolidated output :==##
export(census_vars, "data/processed/03_census_blocks/census_covars.parquet")
