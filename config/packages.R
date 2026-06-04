## R version 4.5.2
## Centralized package bootstrap for the pipeline.
## Sourced at the top of every pipeline script. Idempotent thanks to
## pacman::p_load(), so safe to source many times in one session.

if (!requireNamespace("pacman", quietly = TRUE)) {
  install.packages("pacman", dependencies = TRUE)
}
library(pacman)

p_load(
  ## I/O
  rio, arrow,
  ## Data wrangling
  dplyr, tidyr, stringr, data.table,
  ## Spatial
  sf, geodist, maptiles, tidyterra,
  ## Plotting
  ggplot2, ggrepel, gridExtra
)
