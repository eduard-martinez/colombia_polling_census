## R version 4.5.2
## Last run 19-05-26
## Build capacity T vs T-1 table: mean diff (thousands) and pct-change percentiles

##==: 0. Initial setup :==##
rm(list = ls())

source("config/packages.R")

##==: 1. Import station dictionaries :==##
dic_2006 <- import("data/raw/electoral/stations_dict_2006.parquet")
dic_2010 <- import("data/raw/electoral/stations_dict_2010.parquet")
dic_2014 <- import("data/raw/electoral/stations_dict_2014.parquet")
dic_2018 <- import("data/raw/electoral/stations_dict_2018.parquet")
dic_2022 <- import("data/raw/electoral/stations_dict_2022.parquet")

##==: 2. Prepare capacity data :==##
prep_dic <- function(dic) {
            dic %>%
            filter(!is.na(station_id)) %>%
            mutate(station_id = as.character(station_id)) %>%
            group_by(station_id) %>%
            summarise(registered_voters = sum(registered_voters, na.rm = TRUE),
            .groups = "drop")
            }

dic <- list(
      `2006` = prep_dic(dic_2006),
      `2010` = prep_dic(dic_2010),
      `2014` = prep_dic(dic_2014),
      `2018` = prep_dic(dic_2018),
      `2022` = prep_dic(dic_2022)
      )

##==: 3. Build capacity T vs T-1 pairs :==##
pair_cap <- function(yr_t, yr_tm1) {
            inner_join(
            dic[[as.character(yr_t)]]   %>% rename(t   = registered_voters),
            dic[[as.character(yr_tm1)]] %>% rename(tm1 = registered_voters),
            by = "station_id"
            ) %>% mutate(year_t = yr_t)
            }

pairs <- list(c(2010, 2006), c(2014, 2010),
              c(2018, 2014), c(2022, 2018))

panel_capacity <- bind_rows(lapply(pairs, \(p) pair_cap(p[1], p[2]))) %>%
                  filter(t > 0, tm1 > 0) %>%
                  mutate(diff_abs = t - tm1,
                         diff_pct = 100 * (t - tm1) / tm1) %>%
                  as.data.table()

##==: 4. Compute statistics by election year :==##
tab <- panel_capacity[
       , .(
       Mean = mean(diff_abs, na.rm = TRUE),
       P25  = quantile(diff_pct, 0.25, na.rm = TRUE),
       P50  = quantile(diff_pct, 0.50, na.rm = TRUE),
       P75  = quantile(diff_pct, 0.75, na.rm = TRUE),
       P99  = quantile(diff_pct, 0.99, na.rm = TRUE)),
       keyby = year_t]

##==: 5. Format values :==##
fmt2 <- function(x) formatC(round(x, 2), format = "f", digits = 2, big.mark = ",")

cycle_lookup <- setNames(
                sapply(pairs, \(p) sprintf("%d--%d", p[2], p[1])),
                sapply(pairs, \(p) as.character(p[1]))
                )

rows <- apply(tab, 1, function(r) {
        sprintf(
        "%s & %s & %s & %s & %s & %s \\\\",
        cycle_lookup[as.character(r["year_t"])],
        fmt2(as.numeric(r["Mean"])),
        fmt2(as.numeric(r["P25"])),
        fmt2(as.numeric(r["P50"])),
        fmt2(as.numeric(r["P75"])),
        fmt2(as.numeric(r["P99"]))
        )
        })

##==: 6. Assemble LaTeX table :==##
latex <- c(
          "\\begin{tabular}{lrrrrr}",
          "\\toprule",
          " & & \\multicolumn{4}{c}{Pct.\\ change (\\%)\\textsuperscript{b}} \\\\",
          "\\cmidrule(l{3pt}r{3pt}){3-6}",
          "Cycle & Mean $|\\Delta c|$\\textsuperscript{a} & P25 & P50 & P75 & P99 \\\\",
          "\\midrule",
          rows,
          "\\bottomrule",
          "\\end{tabular}"
          )

##==: 7. Export :==##
writeLines(latex, "output/tables/Table_9.tex")
