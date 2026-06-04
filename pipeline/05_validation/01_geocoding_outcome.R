## R version 4.5.2
## Last run 11-05-26
## Geocoding outcome table for LaTeX composition

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##
stations_coords_2006 <- import("data/raw/electoral/stations_coords_2006.parquet") %>%
                        mutate(year = 2006)
stations_coords_2010 <- import("data/raw/electoral/stations_coords_2010.parquet") %>%
                        mutate(year = 2010)
stations_coords_2014 <- import("data/raw/electoral/stations_coords_2014.parquet") %>%
                        mutate(year = 2014)
stations_coords_2018 <- import("data/raw/electoral/stations_coords_2018.parquet") %>%
                        mutate(year = 2018)
stations_coords_2022 <- import("data/raw/electoral/stations_coords_2022.parquet") %>%
                        mutate(year = 2022)

station_coords_all <- bind_rows(
                      stations_coords_2006,
                      stations_coords_2010,
                      stations_coords_2014,
                      stations_coords_2018,
                      stations_coords_2022)

##==: 2. Compute geocoding outcome shares by year :==##
tab <- station_coords_all %>%
       group_by(year) %>%
       summarise(
         total       = n(),
         confirmed   = round(mean(geo_validation == 1, na.rm = TRUE) * 100, 2),
         corrected   = round(mean(geo_validation == 2, na.rm = TRUE) * 100, 2),
         not_located = round(mean(geo_validation == 3, na.rm = TRUE) * 100, 2),
         .groups = "drop"
       )

##==: 3. Format values :==##
fmt_n <- function(x) formatC(x, big.mark = ",", format = "d")
fmt_p <- function(x) formatC(x, format = "f", digits = 2)

rows <- apply(tab, 1, function(r) {
        sprintf(
        "%s & %s & %s & %s & %s \\\\",
        r["year"],
        fmt_n(as.integer(r["total"])),
        fmt_p(as.numeric(r["confirmed"])),
        fmt_p(as.numeric(r["corrected"])),
        fmt_p(as.numeric(r["not_located"]))
        )
        })

##==: 4. Assemble LaTeX table :==##
latex <- c(
        "\\begin{tabular}[t]{lrrrr}",
        "\\toprule",
        "\\multicolumn{1}{c}{ } & \\multicolumn{4}{c}{Geocoding outcome (\\%)} \\\\",
        "\\cmidrule(l{3pt}r{3pt}){2-5}",
        "Year & Total stations\\textsuperscript{a} & Confirmed\\textsuperscript{b} & Corrected\\textsuperscript{c} & Not located\\textsuperscript{d} \\\\",
        "\\midrule",
        rows,
        "\\bottomrule",
        "\\end{tabular}"
        )

##==: 5. Export :==##
writeLines(latex, "output/tables/Table_1.tex")
