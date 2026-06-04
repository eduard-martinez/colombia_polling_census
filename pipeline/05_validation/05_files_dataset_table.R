## R version 4.5.2
## Last run 13-05-26
## Build the "Files comprising the dataset release" table for the paper.

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Define rows (one per file in the release) :==##
files <- list(
          list(name = "votes\\_r1.parquet", fmt = "Parquet",
          unit = "(\\textit{station}, \\textit{year}, \\textit{candidate})",
          keys = "\\texttt{station\\_id}, \\texttt{year}"),
          list(name = "votes\\_r2.parquet", fmt = "Parquet",
          unit = "(\\textit{station}, \\textit{year}, \\textit{candidate})",
          keys = "\\texttt{station\\_id}, \\texttt{year}"),
          list(name = "census.parquet",    fmt = "Parquet",
          unit = "(\\textit{station}, \\textit{year})",
          keys = "\\texttt{station\\_id}, \\texttt{year}"),
          list(name = "stations.parquet",  fmt = "Parquet",
          unit = "(\\textit{station}, \\textit{year})",
          keys = "\\texttt{station\\_id,year}")
          )

##==: 2. Prepare latex :==##

## setup
tbl    <- "\\begin{tabular}{llll}"
tbl[2] <- "\\toprule"
tbl[3] <- "File & Format & Unit of observation & Join key(s) \\\\"
tbl[4] <- "\\midrule"

## body rows (one per file)
for (f in files) {
  tbl <- append(tbl, values = paste0(
    "\\texttt{", f$name, "} & ", f$fmt, " & ", f$unit, " & ", f$keys, " \\\\"
  ))
}

## close table
tbl <- append(tbl, values = "\\bottomrule")
tbl <- append(tbl, values = "\\end{tabular}")
tbl <- str_remove_all(tbl, "  ")

##==: 3. Export :==##
writeLines(tbl, "output/tables/Table_5.tex")
