## R version 4.5.2
## Last run 11-05-26
## Percentiles of polling-station capacity overshoot by year

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import :==##
census <- as.data.table(import("output/databases/census.parquet"))

##==: 2. Compute percentiles of pct_overshoot by year :==##
tab <- census[, .(
          P5  = quantile(pct_overshoot, 0.05, na.rm = TRUE),
          P25 = quantile(pct_overshoot, 0.25, na.rm = TRUE),
          P50 = quantile(pct_overshoot, 0.50, na.rm = TRUE),
          P75 = quantile(pct_overshoot, 0.75, na.rm = TRUE),
          P95 = quantile(pct_overshoot, 0.95, na.rm = TRUE)
        ), keyby = year]

##==: 3. Format values :==##
fmt <- function(x) {
       formatC(
       round(x, 2),
       format = "f",
       digits = 2,
       big.mark = "{,}")}

rows <- apply(tab, 1, function(r) {
        sprintf(
        "%s & %s & %s & %s & %s & %s \\\\",
        r["year"],
        fmt(as.numeric(r["P5"])),
        fmt(as.numeric(r["P25"])),
        fmt(as.numeric(r["P50"])),
        fmt(as.numeric(r["P75"])),
        fmt(as.numeric(r["P95"]))
        )})

##==: 4. Assemble LaTeX table :==##
latex <- c(
        "\\begin{tabular}{lrrrrr}",
        "\\toprule",
        "& \\multicolumn{5}{c}{$\\delta_{j}^{(\\text{final})}$ (\\%)\\textsuperscript{a}} \\\\",
        "\\cmidrule(l{3pt}r{3pt}){2-6}",
        "Year & P5 & P25 & P50 & P75 & P95 \\\\",
        "\\midrule",
        rows,
        "\\bottomrule",
        "\\end{tabular}")

##==: 5. Export :==##
writeLines(latex, "output/tables/Table_7.tex")
