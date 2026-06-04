## R version 4.5.2
## Last run 13-05-26
## Compare total first-round votes: raw panel vs. filtered (excluding excluded=1)

##==: 0. Initial setup :==##
rm(list = ls())
source("config/packages.R")

##==: 1. Import data :==##
votes_r1 <- import("output/databases/votes_r1.parquet")
stations <- import("output/databases/stations.parquet") %>%
            distinct(station_id, year, excluded)

##==: 2. Aggregate total votes :==##
# All polling stations
votes_raw <- votes_r1 %>%
             group_by(year) %>%
             summarise(
              total_votes_raw = sum(votes_r1, na.rm = TRUE),
              .groups = "drop"
             )

# Valid polling stations only
votes_valid <- votes_r1 %>%
               mutate(station_id = as.character(station_id)) %>%
               left_join(
                stations %>% select(station_id, year, excluded),
                by = c("station_id", "year")
               ) %>%
               filter(is.na(excluded) | excluded == 0) %>%
               group_by(year) %>%
               summarise(
                total_votes_valid = sum(votes_r1, na.rm = TRUE),
                .groups = "drop")
            
# Excluded stations with their vote counts
excluded_votes <- votes_r1 %>%
                  mutate(station_id = as.character(station_id)) %>%
                  left_join(
                  stations %>% select(station_id, year, excluded),
                  by = c("station_id", "year")
                  ) %>%
                  filter(excluded == 1) %>%
                  group_by(year, station_id) %>%
                  summarise(votes = sum(votes_r1, na.rm = TRUE), .groups = "drop")

# Statistics for excluded stations
stats_excluded <- excluded_votes %>%
                  group_by(year) %>%
                  summarise(
                  n_stations_lost = n_distinct(station_id),
                  p25_votes       = quantile(votes, 0.25, na.rm = TRUE),
                  p50_votes       = quantile(votes, 0.50, na.rm = TRUE),
                  p75_votes       = quantile(votes, 0.75, na.rm = TRUE),
                  p99_votes       = quantile(votes, 0.99, na.rm = TRUE),
                  .groups = "drop"
                  )

##==: 3. Build comparison table :==##
table_votes <- votes_raw %>%
                left_join(votes_valid,    by = "year") %>%
                left_join(stats_excluded, by = "year") %>%
                mutate(
                loss_pct = round(
                100 * (total_votes_raw - total_votes_valid) / total_votes_raw, 2)) %>%
                transmute(
                Year                   = year,
                `All polling stations` = round(total_votes_raw / 1e6, 2),
                `Loss (\\%)`           = loss_pct,
                `$N$ excluded`         = format(n_stations_lost, big.mark = ",", scientific = FALSE),
                `P25`                  = format(round(p25_votes), big.mark = ",", scientific = FALSE),
                `P50`                  = format(round(p50_votes), big.mark = ",", scientific = FALSE),
                `P75`                  = format(round(p75_votes), big.mark = ",", scientific = FALSE),
                `P99`                  = format(round(p99_votes), big.mark = ",", scientific = FALSE)
                )

##==: 4. Assemble LaTeX table :==##
fmt_2dec <- function(x) formatC(x, format = "f", digits = 2)

rows <- apply(table_votes, 1, function(r) {
        sprintf(
        "%s & %s & %s & %s & %s & %s & %s & %s \\\\",
        r["Year"],
        fmt_2dec(as.numeric(r["All polling stations"])),
        fmt_2dec(as.numeric(r["Loss (\\%)"])),
        r["$N$ excluded"],
        r["P25"],
        r["P50"],
        r["P75"],
        r["P99"]
        )
        })

latex <- c(
        "\\begin{tabular}{lrrrrrrr}",
        "\\toprule",
        "\\multicolumn{1}{c}{ } & \\multicolumn{2}{c}{First-round votes} & \\multicolumn{1}{c}{} & \\multicolumn{4}{c}{Votes per excluded station\\textsuperscript{d}} \\\\",
        "\\cmidrule(l{3pt}r{3pt}){2-3} \\cmidrule(l{3pt}r{3pt}){5-8}",
        "Year & Official total\\textsuperscript{a} & Loss (\\%)\\textsuperscript{b} & $N$\\textsuperscript{c} & P25 & P50 & P75 & P99 \\\\",
        "\\midrule",
        rows,
        "\\bottomrule",
        "\\end{tabular}"
        )

##==: 5. Export :==##
writeLines(latex, "output/tables/Table_6.tex")
