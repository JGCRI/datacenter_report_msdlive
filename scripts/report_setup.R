#'##############################################################################
#
# report_setup.R
#
# Entry point for the GCAM-USA data center report figures.
# Sourcing this file (from the notebook, or from any R session whose working
# directory is the main folder or scripts/) will:
#   1. check / load the R packages,
#   2. define the configuration list `cfg` (run tag, paths, years, ...),
#   3. source the other report scripts (scenarios, data, helpers, plot functions),
#   4. load (or build and cache) the processed data into `report_data`,
#   5. source the figure scripts Fig_3.1_report.R ... Fig_3.15_report.R.
#
# After that, each figure is one call, e.g.  p <- fig_3_1();  show_fig(p)
#
# TO MOVE THIS FOLDER (e.g., to MSD-LIVE): only edit the "Paths" block below.
#
# Contact: Mengqi Zhao
#
#'##############################################################################


#'@=============================================================================
# 1. Packages ----
#'@=============================================================================

# Kept to a minimum so a fresh session installs quickly. (rmap, devtools, zoo,
# stringr, tibble are NOT needed: the two US state maps from rmap are shipped in
# data/rmap_us_maps.rds.) 'ragg' is optional and used for PNGs if installed.
report_packages <- c('dplyr', 'tidyr', 'data.table', 'sf', 'ggplot2', 'ggnewscale', 'patchwork')

#' Check that all packages needed by the report are installed
#'
#' @param install TRUE installs missing packages from CRAN (needed on a fresh
#'                environment such as a new MSD-LIVE session). Use binaries
#'                where the platform offers them to keep this fast.
check_report_packages <- function(install = FALSE) {
  missing <- report_packages[!vapply(report_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    if (install) {
      install.packages(missing, repos = 'https://cloud.r-project.org')
    } else {
      stop('Missing R packages: ', paste(missing, collapse = ', '),
           '\nRun check_report_packages(install = TRUE) to install them.')
    }
  }
  invisible(TRUE)
}

check_report_packages(install = isTRUE(getOption('report.install_packages', FALSE)))

suppressPackageStartupMessages({
  library(dplyr)       # %>% and data wrangling
  library(ggplot2)
  library(patchwork)   # combining plots with + and /
})


#'@=============================================================================
# 2. Configuration ----
#'@=============================================================================

# report_dir: the main folder (notebook, data/, cache/, figures/);
# scripts_dir: the R scripts (report_dir/scripts). Works when the working
# directory is either folder.
if (!exists('report_dir', inherits = FALSE)) {
  wd <- normalizePath(getwd())
  report_dir <- if (basename(wd) == 'scripts') dirname(wd) else wd
}
scripts_dir <- file.path(report_dir, 'scripts')
data_dir    <- file.path(report_dir, 'extdata')       # bundled input files

# ---- Paths (edit this block when moving to a new environment) ----
work_dir  <- '/rcfs/projects/gcims/projects/gcam-usa-datacenter'  # project root
run_tag   <- '20261229'   # GCAM run: output folder scenario_matrix_<run_tag>

cfg <- list(

  run_tag   = run_tag,

  ## Input files ----
  paths = list(
    # folder with one sub-folder per GCAM query (datacenter_inputs, final_energy, ...),
    # each holding scenario_<id>.csv files
    output_dir      = file.path(work_dir, 'output', 'gcam_output', paste0('scenario_matrix_', run_tag)),
    # the files below are copied into this folder's data/ (no need to edit them
    # when moving; only output_dir above has to point to the GCAM output)
    # scenario design tables
    scenario_lookup = file.path(data_dir, '0_datacenter_scenario_lookup.csv'),
    service_lookup  = file.path(data_dir, '0_service_demand_scenario_lookup.csv'),
    # 32 GCAM region boundaries (shapefile; the .dbf/.prj/.shx must sit next to it)
    region_shp      = file.path(data_dir, 'gcam_region_shp', 'gcam_region_post_v8p1.shp'),
    # state -> grid region mapping
    states_grid     = file.path(data_dir, 'states_subregions.csv'),
    # literature estimates of data center electricity
    lit_usa         = file.path(data_dir, 'Literature_estimates_usa_datacenter_elec.csv'),
    lit_global      = file.path(data_dir, 'Literature_estimates_global_datacenter_elec_v1_wide.csv')
  ),

  ## Output ----
  figure_dir = file.path(report_dir, 'figures'),     # saved figures
  cache_dir  = file.path(report_dir, 'cache'),       # processed-data cache (.rds)

  ## Analysis settings ----
  start_year   = 2020,
  end_year     = 2050,
  scen_ref     = 1,                 # baseline scenario id (all parameters at default)
  select_scenarios = seq(1, 21),    # scenario ids shown in the figures
  water_type   = 'consumption',     # 'consumption' or 'withdrawal'
  conv_ej_twh  = 277.7778,          # EJ -> TWh

  ## Display ----
  label_baseline = 'Base',          # legend name of the baseline scenario
  dpi_save    = 600,                # resolution of saved report figures
  dpi_preview = 110                 # resolution of figures shown in the notebook
)

# Water-type labels used in axis titles and column selection
cfg$water_input_suffix <- if (cfg$water_type == 'withdrawal') '_W' else '_C'
cfg$water_label        <- if (cfg$water_type == 'withdrawal') 'Withdrawal' else 'Consumption'

dir.create(cfg$figure_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(cfg$cache_dir,  recursive = TRUE, showWarnings = FALSE)


#'@=============================================================================
# 3. Source the report scripts ----
#'@=============================================================================

source(file.path(scripts_dir, 'report_helpers.R'))     # themes, mappings, small utilities
source(file.path(scripts_dir, 'report_scenarios.R'))   # scenario lookup + scenario groups
source(file.path(scripts_dir, 'report_data.R'))        # raw GCAM output -> report tables
source(file.path(scripts_dir, 'report_plot_fns.R'))    # plotting functions


#'@=============================================================================
# 4. Load data ----
#'@=============================================================================

# Reads the cached tables if present, otherwise builds them from the raw GCAM
# output (about a minute) and caches them. Use load_report_data(rebuild = TRUE)
# to force a rebuild.
report_data <- load_report_data(cfg)


#'@=============================================================================
# 5. Figure scripts ----
#'@=============================================================================

fig_scripts <- sprintf('Fig_3.%d_report.R', 1:15)
for (f in fig_scripts) source(file.path(scripts_dir, f))

message('Report setup complete: run_tag = ', cfg$run_tag,
        ', scenarios = ', length(cfg$select_scenarios),
        ', figure scripts = ', length(fig_scripts))
