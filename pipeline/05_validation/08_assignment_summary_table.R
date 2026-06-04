## R version 4.5.2
## Last run 19-05-26
## Build assignment summary table by year and zone

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##

## Assignment results
years <- c(2006, 2010, 2014, 2018, 2022)

summary_all <- rbindlist(lapply(years, function(y) {
                d <- as.data.table(import(sprintf(
                  "data/processed/04_assignment/polling_place_summary_%d_adaptive.parquet", y)))
                d[, year := y]
                d[, .(year, station_id = as.character(station_id), blocks_assigned, mean_distance)]
              }), use.names = TRUE)

## Stations
stations <- as.data.table(import("output/databases/stations.parquet"))
stations[, station_id := as.character(station_id)]

summary_all <- stations[, .(station_id, year, zone)][summary_all,
                                                     on = c("station_id", "year")]

## zone == 1: rural ; zone == 0: urban
summary_all[, zone_lbl := fifelse(zone == 1, "Rural", "Urban")]

##==: 2. Compute statistics by year and zone :==##
make_tab <- function(dt) {
            dt[, .(
            B25 = quantile(blocks_assigned, 0.25, na.rm = TRUE),
            B50 = quantile(blocks_assigned, 0.50, na.rm = TRUE),
            B75 = quantile(blocks_assigned, 0.75, na.rm = TRUE),
            B99 = quantile(blocks_assigned, 0.99, na.rm = TRUE),
            D25 = quantile(mean_distance, 0.25, na.rm = TRUE),
            D50 = quantile(mean_distance, 0.50, na.rm = TRUE),
            D75 = quantile(mean_distance, 0.75, na.rm = TRUE),
            D99 = quantile(mean_distance, 0.99, na.rm = TRUE)
            ),
            keyby = year]}

tab_rural <- make_tab(summary_all[zone_lbl == "Rural"])
tab_urban <- make_tab(summary_all[zone_lbl == "Urban"])

##==: 3. Format values :==##
fmt0 <- function(x) formatC(round(x, 0), format = "d", big.mark = ",")

        build_rows <- function(tab) {
        apply(tab, 1, function(r) {
        sprintf(
        "%s & %s & %s & %s & %s & %s & %s & %s & %s \\\\",
        r["year"],
        fmt0(as.numeric(r["B25"])),
        fmt0(as.numeric(r["B50"])),
        fmt0(as.numeric(r["B75"])),
        fmt0(as.numeric(r["B99"])),
        fmt0(as.numeric(r["D25"])),
        fmt0(as.numeric(r["D50"])),
        fmt0(as.numeric(r["D75"])),
        fmt0(as.numeric(r["D99"]))
        )
        })
        }

##==: 4. Assemble combined LaTeX table (two panels) :==##
latex <- c(
        "\\begin{tabular}{lrrrrrrrr}",
        "\\toprule",
        " & \\multicolumn{4}{c}{$N$ blocks assigned} ",
        " & \\multicolumn{4}{c}{Distance (m)\\textsuperscript{a}} \\\\",
        "\\cmidrule(l{3pt}r{3pt}){2-5} \\cmidrule(l{3pt}r{3pt}){6-9}",
        "Year & P25 & P50 & P75 & P99 & P25 & P50 & P75 & P99 \\\\",
        "\\midrule",
        "\\multicolumn{9}{l}{\\textit{Panel A: Rural stations}\\textsuperscript{b}} \\\\",
        build_rows(tab_rural),
        "\\midrule",
        "\\multicolumn{9}{l}{\\textit{Panel B: Urban stations}\\textsuperscript{c}} \\\\",
        build_rows(tab_urban),
        "\\bottomrule",
        "\\end{tabular}")

##==: 5. Export :==##
writeLines(latex, "output/tables/Table_8.tex")
