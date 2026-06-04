## R version 4.5.2
## Last run 13-05-26
## Polling station persistence table for LaTeX composition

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

##==: 2. Compute persistence shares by year :==##
tab <- station_coords_all %>%
       group_by(year) %>%
       summarise(
         N    = n(),
         pct5 = round(mean(election_count == 5, na.rm = TRUE) * 100, 2),
         pct4 = round(mean(election_count == 4, na.rm = TRUE) * 100, 2),
         pct3 = round(mean(election_count == 3, na.rm = TRUE) * 100, 2),
         pct2 = round(mean(election_count == 2, na.rm = TRUE) * 100, 2),
         pct1 = round(mean(election_count == 1, na.rm = TRUE) * 100, 2),
         .groups = "drop"
       )

##==: 3. Format values :==##
fmt_n <- function(x) formatC(x, big.mark = ",", format = "d")
fmt_p <- function(x) formatC(x, format = "f", digits = 2)

rows <- apply(tab, 1, function(r) {
        sprintf(
          "%s & %s & %s & %s & %s & %s & %s \\\\",
          r["year"],
          fmt_n(as.integer(r["N"])),
          fmt_p(as.numeric(r["pct5"])),
          fmt_p(as.numeric(r["pct4"])),
          fmt_p(as.numeric(r["pct3"])),
          fmt_p(as.numeric(r["pct2"])),
          fmt_p(as.numeric(r["pct1"]))
        )
      })

##==: 3.1. Total row (unique stations and % by election_count) :==##
stations_unique <- station_coords_all %>%
                   distinct(station_id, election_count)

n_total <- nrow(stations_unique)

total_row <- sprintf(
             "Total & %s & %s & %s & %s & %s & %s \\\\",
             fmt_n(n_total),
             fmt_p(mean(stations_unique$election_count == 5, na.rm = TRUE) * 100),
             fmt_p(mean(stations_unique$election_count == 4, na.rm = TRUE) * 100),
             fmt_p(mean(stations_unique$election_count == 3, na.rm = TRUE) * 100),
             fmt_p(mean(stations_unique$election_count == 2, na.rm = TRUE) * 100),
             fmt_p(mean(stations_unique$election_count == 1, na.rm = TRUE) * 100)
           )

##==: 4. Assemble LaTeX table :==##
latex <- c(
          "\\begin{tabular}{lrrrrrr}",
          "\\toprule",
          " & & \\multicolumn{5}{c}{Panel elections observed (\\%)\\textsuperscript{a}} \\\\",
          "\\cmidrule(l{3pt}r{3pt}){3-7}",
          "Year & $N$\\textsuperscript{b} & 5 & 4 & 3 & 2 & 1 \\\\",
          "\\midrule",
          rows,
          "\\midrule",
          total_row,
          "\\bottomrule",
          "\\end{tabular}"
        )

##==: 5. Export :==##
writeLines(latex, "output/tables/Table_2.tex")
