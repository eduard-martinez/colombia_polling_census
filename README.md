# Colombia Polling-Station Census Panel

A reproducible pipeline that builds a geolocated, longitudinally-harmonised panel of Colombian polling stations linked to census microdata, for the 2006, 2010, 2014, 2018 and 2022 presidential elections.

Electoral returns are sourced from the *Registraduría Nacional del Estado Civil*; census aggregates from the DANE 2005 General Census (linked to the 2006 and 2010 elections) and the 2018 National Population and Housing Census (linked to the 2014, 2018 and 2022 elections); cartography from the *Marco Geoestadístico Nacional* (DANE Geoportal).

## What this repository contains

Only the **code** — the R pipeline and its configuration. Raw inputs, intermediate files, and final outputs are **not** distributed here; the pipeline generates every intermediate and output file locally from the raw inputs.

```
.
├── run_all.R                          # Master pipeline driver
├── config/
│   ├── packages.R                     # Installs + loads every package used
│   ├── function_census.R              # Census aggregation helpers
│   └── functions_spatial.R            # Buffer-based block-to-station assignment
└── pipeline/
    ├── 01_polling_stations/
    ├── 02_electoral_panel/
    ├── 03_census_linkage/
    ├── 04_spatial_integration/
    ├── 05_validation/
    └── 06_figures_tables/
```

When you run the pipeline, two folders are created next to `run_all.R`:

- `data/processed/` — intermediate files produced by stages 1–4.
- `output/` — final databases (`output/databases/*.{parquet,csv}`), validation tables (`output/tables/Table_*.tex`), figures, and maps.

## What the pipeline produces

Four datasets in `output/databases/`, each in **Parquet** (analysis-friendly, columnar) and **CSV** (portable plain-text). All keyed on `station_id`, the harmonised longitudinal polling-station identifier.

| Base name | Unit of observation | Join keys |
|---|---|---|
| `votes_r1.{parquet,csv}` | (station, year, candidate) | `station_id`, `year` |
| `votes_r2.{parquet,csv}` | (station, year, candidate) | `station_id`, `year` |
| `stations.{parquet,csv}` | (station, year) | `station_id`, `year` |
| `census.{parquet,csv}` | (station, year) | `station_id`, `year` |

Coordinates use MAGNA-SIRGAS / WGS84 (EPSG:4326).

The pipeline also reproduces every paper table (`output/tables/Table_1.tex` … `Table_9.tex`) and figure (`output/figures/`, `output/maps/`).

## Requirements

- **R ≥ 4.5** (developed on 4.5.2)
- A working install of GDAL/GEOS/PROJ (needed by `sf`; on Windows the CRAN binary already ships them)
- An internet connection on the first run (CRAN packages are auto-installed)

The pipeline uses 13 CRAN packages, all listed in [`config/packages.R`](config/packages.R): `rio`, `arrow`, `dplyr`, `tidyr`, `stringr`, `data.table`, `sf`, `geodist`, `maptiles`, `tidyterra`, `ggplot2`, `ggrepel`, `gridExtra`. `pacman` bootstraps installation.

## How to run

From the project root in R or RStudio:

```r
source("run_all.R")
```

This installs missing packages, then executes every pipeline stage in order. Each pipeline script is also **self-sufficient** — you can `source()` any one of them in isolation and it will bootstrap the package environment via `source("config/packages.R")` and read its inputs from `data/` or `output/databases/`. Just make sure prior stages have already produced their outputs on disk.

## Pipeline stages

| Stage | Script(s) | What it does |
|---|---|---|
| **1a** | `01_polling_stations/01_create_panel.R` | Builds the polling-stations panel (one row per station × year) by joining yearly Registraduría dictionaries with geocoded coordinates. |
| **3a** | `03_census_linkage/01_merge_urban_rural_layers.R` | Merges MGN urban manzanas, rural sectors and centros poblados into one consistent block layer per census wave. |
| **1b** | `01_polling_stations/02_assign_zone.R` | Assigns each station a `zone` (0 = urban, 1 = rural) by point-in-polygon against the block cartography, restricted to the station's municipality. |
| **2** | `02_electoral_panel/01_prepare_data.R`, `02_create_panel.R` | Reshapes Registraduría results into the long candidate × station × round panel and splits first/second round. |
| **3b** | `03_census_linkage/02_aggregate_to_block.R`, `03_geometry_census.R` | Aggregates census microdata to the block level (people, dwellings, households) and filters cartography to blocks with census coverage. |
| **4** | `04_spatial_integration/01_assign_blocks.R`, `02_build_panel_census.R` | Buffer-based assignment of census blocks to stations and roll-up of block-level census variables to the station panel. |
| **5** | `05_validation/01_*.R` … `09_*.R` | Reproduces every validation table in the paper (`Table_1.tex` … `Table_9.tex`). |
| **6** | `06_figures_tables/01_figure_greedy_map.R` | Produces the capacity-greedy assignment illustration. |

`run_all.R` interleaves stages 1, 2 and 3 so that the zone assignment in 1b can use the merged cartography from 3a, and the electoral panel in 2 can use the harmonised stations from 1b.

## Method highlights

- **Geocoding harmonisation** of the 5 election waves into a single `station_id` so a polling station can be followed over time even when the Registraduría's internal IDs change.
- **Point-in-polygon zone assignment**, with municipality-level restriction and fall-back to nearest-polygon-by-edge for stations near municipal boundaries.
- **Progressive-buffer block assignment** (`config/functions_spatial.R`) that assigns each station the closest blocks until the station's registered-voter capacity is met, with a tolerance rule for the last block.

## Reproducibility notes

- Every output table in the paper is produced by an R script under `pipeline/05_validation/` and `pipeline/06_figures_tables/`. Re-running them is idempotent: outputs in `output/tables/` are overwritten in place.
- Re-running `02_assign_zone.R` is safe: the script drops any pre-existing `zone` column before recomputing.
- Stations without successful geocoding (`geo_validation == 3`) are deliberately left with `zone = NA` rather than guessed.
