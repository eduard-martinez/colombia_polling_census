## R version 4.5.2
## Last run 12-05-26
## Coverage of census-block linkage with electoral data

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##
mnz_2005 <- st_read("data/processed/03_census_blocks/mnz_sector_2005.gpkg", quiet = TRUE) %>%
            st_drop_geometry() %>%
            mutate(id_14 = substr(manz_ccnct, 1, 14),
            id_09 = substr(manz_ccnct, 1, 9))

## Apply type labels at import so all downstream steps see the split
mnz_2018 <- st_read(
            "data/processed/03_census_blocks/mnz_section_2018.gpkg",quiet = TRUE) %>%
            st_drop_geometry() %>%
            mutate(type = case_when(
                   type == "mnz" & substr(manz_ccnct, 6, 6) == "1" ~ "mnz_urbana",
                   type == "mnz" & substr(manz_ccnct, 6, 6) == "2" ~ "mnz_cpoblado",
                   TRUE ~ type),
            id_14 = substr(manz_ccnct, 1, 14),
            id_11 = substr(manz_ccnct, 1, 11))

census_vars <- import("data/processed/03_census_blocks/census_covars.parquet")

setDT(census_vars)

##==: 2. Auxiliary functions :==##

## Helper: TRUE when a clase=2 census code is at manzana level
## (22 chars, non-zero manzana digits in positions 21-22)

is_mnz2 <- function(id) {
           substr(id, 6, 6) == "2" &
           nchar(id) == 22 &
           substr(id, 21, 22) != "00"}

## Precompute ids and classifications
census_vars[, clase := substr(id, 6, 6)]
census_vars[, id_14 := substr(id, 1, 14)]
census_vars[, id_11 := substr(id, 1, 11)]
census_vars[, id_09 := substr(id, 1, 9)]
census_vars[, mnz2 := is_mnz2(id)]

##==: 3. Census 2005 keys by geometry type :==##
census_05 <- census_vars[year == "2005"]
census_mnz_keys_05 <- unique(census_05[clase == "1" | mnz2, id])
census_cpob_keys_05 <- unique(census_05[clase == "2" & !mnz2, id_14])
census_sector_keys_05 <- unique(census_05[clase == "3", id_09])

mnz_2005_filt <- mnz_2005 %>% 
                 filter((type == "mnz" & manz_ccnct %in% census_mnz_keys_05) |
                       (type == "cpoblado" & id_14 %in% census_cpob_keys_05) |
                       (type == "sector" & id_09 %in% census_sector_keys_05))

##==: 4. Census 2018 keys by geometry type :==##
census_18 <- census_vars[year == "2018"]

censo_mnz_urbana_keys_18 <- unique(census_18[clase == "1", id])
censo_mnz_cp_keys_18 <- unique(census_18[(mnz2), id])
census_cpob_keys_18 <- unique(census_18[clase == "2" & !mnz2, id_14])
census_section_keys_18 <- unique(census_18[clase == "3", id_11])

mnz_2018_filt <- mnz_2018 %>%
                 filter(
                 (type == "mnz_urbana" &
                  manz_ccnct %in% censo_mnz_urbana_keys_18) |
                 (type == "mnz_cpoblado" &
                 manz_ccnct %in% censo_mnz_cp_keys_18) |
                 (type == "cpoblado" &
                 id_14 %in% census_cpob_keys_18) |
                 (type == "section" &
                 id_11 %in% census_section_keys_18))

##==: 5. Coverage tables (geometries with / without census) :==##

table_type <- bind_rows(mnz_2005 %>%
              count(type) %>%
              mutate(base = "mnz_2005"),
            
              mnz_2018 %>%
              count(type) %>%
              mutate(base = "mnz_2018"),
            
              mnz_2005_filt %>%
              count(type) %>%
              mutate(base = "mnz_2005_filt"),
            
              mnz_2018_filt %>%
              count(type) %>%
              mutate(base = "mnz_2018_filt")
              ) %>%
              pivot_wider(
              names_from = base,
              values_from = n,
              values_fill = 0
              )

no_census_2005 <- mnz_2005 %>%
                  filter(!(type == "mnz" & manz_ccnct %in% census_mnz_keys_05) &
                         !(type == "cpoblado" & id_14 %in% census_cpob_keys_05) &
                         !(type == "sector" & id_09 %in% census_sector_keys_05)
                  ) %>%
                  count(type) %>% 
                  mutate(base = "mnz_2005")

no_census_2018 <- mnz_2018 %>%
                  filter(!(type == "mnz_urbana" &
                           manz_ccnct %in% censo_mnz_urbana_keys_18) &
                         !(type == "mnz_cpoblado" &
                          manz_ccnct %in% censo_mnz_cp_keys_18) &
                         !(type == "cpoblado" &
                          id_14 %in% census_cpob_keys_18) &
                         !(type == "section" &
                          id_11 %in% census_section_keys_18)
                  ) %>%
                  count(type) %>%
                  mutate(base = "mnz_2018")

no_census <- bind_rows(
             no_census_2005,
             no_census_2018) %>%
             pivot_wider(
             names_from = base,
             values_from = n,
             values_fill = 0)

##==: 6. Census records without geometry :==##
mnz_05_codes_mnz <- mnz_2005 %>%
                    filter(type == "mnz") %>%
                    pull(manz_ccnct)

mnz_05_codes_cpoblado <- mnz_2005 %>%
                         filter(type == "cpoblado") %>%
                         pull(id_14) %>%
                         unique()

mnz_05_codes_sector <- mnz_2005 %>%
                       filter(type == "sector") %>%
                       pull(id_09) %>%
                       unique()

mnz_18_codes_mnz_urbana <- mnz_2018 %>%
                           filter(type == "mnz_urbana") %>%
                           pull(manz_ccnct)

mnz_18_codes_mnz_cpoblado <- mnz_2018 %>%
                             filter(type == "mnz_cpoblado") %>%
                             pull(manz_ccnct)

mnz_18_codes_cpoblado <- mnz_2018 %>%
                         filter(type == "cpoblado") %>%
                         pull(id_14) %>%
                         unique()

mnz_18_codes_section <- mnz_2018 %>%
                        filter(type == "section") %>%
                        pull(id_11) %>%
                        unique()

census_05_no_geom <- census_05[!(clase == "1" &  id %in% mnz_05_codes_mnz) &
                     !(mnz2 & id %in% mnz_05_codes_mnz) &
                     !(clase == "2" & !mnz2 & id_14 %in% mnz_05_codes_cpoblado) &
                     !(clase == "3" &  id_09 %in% mnz_05_codes_sector)]

census_18_no_geom <- census_18[!(clase == "1" & id %in% mnz_18_codes_mnz_urbana) &
                              !(mnz2 & id %in% mnz_18_codes_mnz_cpoblado) &
                              !(clase == "2" & !mnz2 & id_14 %in% mnz_18_codes_cpoblado) &
                              !(clase == "3" & id_11 %in% mnz_18_codes_section)]

census_05_no_geom[, geo_type := fcase(
                  clase == "1",                 "Block (Manzana urbana)",
                  mnz2,                         "Block (Manzana centro poblado)",
                  clase == "2" & !mnz2,        "Centro poblado",
                  clase == "3",                "Rural sector",
                  default = "Other")]

census_18_no_geom[, geo_type := fcase(
                  clase == "1",                 "Block (Manzana urbana)",
                  mnz2,                         "Block (Manzana centro poblado)",
                  clase == "2" & !mnz2,        "Centro poblado",
                  clase == "3",                "Rural section",
                  default = "Other"
                )]

no_geom_count_05 <- census_05_no_geom[ , .N,by = geo_type]
no_geom_count_18 <- census_18_no_geom[ , .N,by = geo_type]

##==: 7. Build linkage coverage table (methods_census_MGN_B.tex) :==##


## ---- helpers ----
fmt_n   <- function(x) formatC(x, big.mark = "{,}", format = "d")
fmt_pct <- function(x) formatC(round(x, 1), format = "f", digits = 1)

setDF(table_type)
setDF(no_census)

get_v <- function(dt, type_val, col) {
        v <- dt[dt$type == type_val, ][[col]]
        if (length(v) == 0 || is.na(v)) 0L else v
        }

get_sg <- function(dt, label) {
         v <- dt[dt$geo_type == label, N]
         if (length(v) == 0) 0L else v
         }

## ---- 2005 stats per polygon type ----
mnz_pol_05      <- get_v(table_type, "mnz",      "mnz_2005")
mnz_pol_unm_05  <- get_v(no_census,  "mnz",      "mnz_2005")
mnz_rec_05      <- nrow(census_05[clase == "1"])
mnz_rec_unm_05  <- get_sg(no_geom_count_05, "Block (Manzana urbana)") +
                   get_sg(no_geom_count_05, "Block (Manzana centro poblado)")

cp_pol_05       <- get_v(table_type, "cpoblado", "mnz_2005")
cp_pol_unm_05   <- get_v(no_census,  "cpoblado", "mnz_2005")
cp_rec_05       <- nrow(census_05[clase == "2" & !mnz2])
cp_rec_unm_05   <- get_sg(no_geom_count_05, "Centro poblado")

sect_pol_05     <- get_v(table_type, "sector",   "mnz_2005")
sect_pol_unm_05 <- get_v(no_census,  "sector",   "mnz_2005")
sect_rec_05     <- nrow(census_05[clase == "3"])
sect_rec_unm_05 <- get_sg(no_geom_count_05, "Rural sector")

tot_pol_05      <- mnz_pol_05     + cp_pol_05     + sect_pol_05
tot_pol_unm_05  <- mnz_pol_unm_05 + cp_pol_unm_05 + sect_pol_unm_05
tot_rec_05      <- mnz_rec_05     + cp_rec_05     + sect_rec_05
tot_rec_unm_05  <- mnz_rec_unm_05 + cp_rec_unm_05 + sect_rec_unm_05

## ---- 2018 stats per polygon type ----
mnz_u_pol_18      <- get_v(table_type, "mnz_urbana",   "mnz_2018")
mnz_u_pol_unm_18  <- get_v(no_census,  "mnz_urbana",   "mnz_2018")
mnz_u_rec_18      <- nrow(census_18[clase == "1"])
mnz_u_rec_unm_18  <- get_sg(no_geom_count_18, "Block (Manzana urbana)")

## Rural locality 2018 = cpoblado polygons + mnz_cpoblado (block-level units inside a centro poblado)
cp_pol_18         <- get_v(table_type, "cpoblado",     "mnz_2018") +
                     get_v(table_type, "mnz_cpoblado", "mnz_2018")
cp_pol_unm_18     <- get_v(no_census,  "cpoblado",     "mnz_2018") +
                     get_v(no_census,  "mnz_cpoblado", "mnz_2018")
cp_rec_18         <- nrow(census_18[clase == "2"])
cp_rec_unm_18     <- get_sg(no_geom_count_18, "Centro poblado") +
                     get_sg(no_geom_count_18, "Block (Manzana centro poblado)")

secc_pol_18       <- get_v(table_type, "section",      "mnz_2018")
secc_pol_unm_18   <- get_v(no_census,  "section",      "mnz_2018")
secc_rec_18       <- nrow(census_18[clase == "3"])
secc_rec_unm_18   <- get_sg(no_geom_count_18, "Rural section")

tot_pol_18      <- mnz_u_pol_18     + cp_pol_18     + secc_pol_18
tot_pol_unm_18  <- mnz_u_pol_unm_18 + cp_pol_unm_18 + secc_pol_unm_18
tot_rec_18      <- mnz_u_rec_18     + cp_rec_18     + secc_rec_18
tot_rec_unm_18  <- mnz_u_rec_unm_18 + cp_rec_unm_18 + secc_rec_unm_18

##==: 8. Prepare latex :==##

## helper: build one body row with optional gray banding
make_row <- function(label, n_pol, n_unm_pol, n_rec, n_unm_rec, gray = FALSE) {
            cells <- c(paste0("\\textit{", label, "}"),
                       fmt_n(n_pol),
                       fmt_pct(100 * n_unm_pol / n_pol),
                       fmt_n(n_rec),
                       fmt_pct(100 * n_unm_rec / n_rec))
            if (gray) cells <- paste0("\\cellcolor{gray!10} ", cells)
            paste0(paste(cells, collapse = " & "), " \\\\")
          }

make_total <- function(label, n_pol, n_unm_pol, n_rec, n_unm_rec) {
              cells <- c(paste0("\\textbf{", label, "}"),
                         paste0("\\textbf{", fmt_n(n_pol), "}"),
                         paste0("\\textbf{", fmt_pct(100 * n_unm_pol / n_pol), "}"),
                         paste0("\\textbf{", fmt_n(n_rec), "}"),
                         paste0("\\textbf{", fmt_pct(100 * n_unm_rec / n_rec), "}"))
              paste0(paste(cells, collapse = " & "), " \\\\")
            }

## setup
tbl    <- "{%"
tbl[2] <- "\\setlength{\\extrarowheight}{3pt}"
tbl[3] <- "\\begin{tabular}{L{3.2cm}rC{2.0cm}rC{2.0cm}}"
tbl[4] <- "\\toprule"
tbl[5] <- " & \\multicolumn{2}{c}{Cartography $\\rightarrow$ microdata\\textsuperscript{a}} & \\multicolumn{2}{c}{Microdata $\\rightarrow$ cartography\\textsuperscript{b}} \\\\"
tbl[6] <- "\\cmidrule(l{3pt}r{3pt}){2-3} \\cmidrule(l{3pt}r{3pt}){4-5}"
tbl[7] <- "Polygon type & Total polygons & Unmatched (\\%) & Total records & Unmatched (\\%) \\\\"
tbl[8] <- "\\midrule"

## Census 2005 panel
tbl <- append(tbl, values = "\\multicolumn{5}{l}{\\textit{Census 2005}} \\\\")
tbl <- append(tbl, values = "\\midrule")
tbl <- append(tbl, values = make_row  ("Census block",
                                       mnz_pol_05,  mnz_pol_unm_05,
                                       mnz_rec_05,  mnz_rec_unm_05,  gray = TRUE))
tbl <- append(tbl, values = make_row  ("Rural locality",
                                       cp_pol_05,   cp_pol_unm_05,
                                       cp_rec_05,   cp_rec_unm_05))
tbl <- append(tbl, values = make_row  ("Rural sector",
                                       sect_pol_05, sect_pol_unm_05,
                                       sect_rec_05, sect_rec_unm_05, gray = TRUE))
tbl <- append(tbl, values = make_total("Total 2005",
                                       tot_pol_05,  tot_pol_unm_05,
                                       tot_rec_05,  tot_rec_unm_05))

## Census 2018 panel
tbl <- append(tbl, values = "\\midrule")
tbl <- append(tbl, values = "\\multicolumn{5}{l}{\\textit{Census 2018}} \\\\")
tbl <- append(tbl, values = "\\midrule")
tbl <- append(tbl, values = make_row  ("Census block",
                                       mnz_u_pol_18, mnz_u_pol_unm_18,
                                       mnz_u_rec_18, mnz_u_rec_unm_18, gray = TRUE))
tbl <- append(tbl, values = make_row  ("Rural locality",
                                       cp_pol_18,    cp_pol_unm_18,
                                       cp_rec_18,    cp_rec_unm_18))
tbl <- append(tbl, values = make_row  ("Rural section",
                                       secc_pol_18,  secc_pol_unm_18,
                                       secc_rec_18,  secc_rec_unm_18, gray = TRUE))
tbl <- append(tbl, values = make_total("Total 2018",
                                       tot_pol_18,   tot_pol_unm_18,
                                       tot_rec_18,   tot_rec_unm_18))

## close table
tbl <- append(tbl, values = "\\bottomrule")
tbl <- append(tbl, values = "\\end{tabular}")
tbl <- append(tbl, values = "}%")
tbl <- str_remove_all(tbl, "  ")

##==: 9. Export :==##
writeLines(tbl, "output/tables/Table_4.tex")

