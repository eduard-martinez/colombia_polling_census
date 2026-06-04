# run_all.R
# Master execution script. Run from the project root: source("run_all.R")
# Requirements: R >= 4.3.2. Install packages first via config/packages.R.

source("config/packages.R")
source("config/function_census.R")
source("config/functions_spatial.R")

# ── Stage 1a: Polling stations panel (without zone) ─────────────────────────
source("pipeline/01_polling_stations/01_create_panel.R")

# ── Stage 3a: Merge urban+rural cartography (needed for zone assignment) ────
source("pipeline/03_census_linkage/01_merge_urban_rural_layers.R")

# ── Stage 1b: Assign zone to each polling station ───────────────────────────
source("pipeline/01_polling_stations/02_assign_zone.R")

# ── Stage 2: Electoral panel ────────────────────────────────────────────────
source("pipeline/02_electoral_panel/01_prepare_data.R")
source("pipeline/02_electoral_panel/02_create_panel.R")

# ── Stage 3b: Census linkage (continued) ────────────────────────────────────
source("pipeline/03_census_linkage/02_aggregate_to_block.R")
source("pipeline/03_census_linkage/03_geometry_census.R")

# ── Stage 4: Spatial integration ────────────────────────────────────────────
source("pipeline/04_spatial_integration/01_assign_blocks.R")
source("pipeline/04_spatial_integration/02_build_panel_census.R")

# ── Stage 5: Validation ─────────────────────────────────────────────────────
for (f in list.files("pipeline/05_validation", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

# ── Stage 6: Figures and tables ─────────────────────────────────────────────
for (f in list.files("pipeline/06_figures_tables", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

