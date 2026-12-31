#'##############################################################################
#
# report_data.R
#
# Turns the raw GCAM output (one CSV per scenario and query) into the tables used
# by the 15 report figures. The result is one named list, `report_data`, e.g.
#   report_data$elec_dc_state      data center electricity by state (TWh)
#   report_data$service_demand_region_agg   service demand by report region
#   report_data$water_indirect_dc_state     indirect water of data centers by state
#
# Sections follow the order of the figures:
#   1. Spatial and region mappings
#   2. Data center services       (Figs 3.1 - 3.5)
#   3. Data center electricity    (Figs 3.5 - 3.11)
#   4. Direct and indirect water  (Figs 3.12 - 3.15)
# The processing is cached in cfg$cache_dir, so the raw files are read only once
# per environment.
#
# Contact: Mengqi Zhao
#
#'##############################################################################


#'@=============================================================================
# Main function ----
#'@=============================================================================

#' Load the processed report tables (from cache, or build them)
#'
#' @param cfg     configuration list from report_setup.R
#' @param rebuild TRUE ignores the cache and rebuilds from the raw GCAM output
#' @return named list of tables (see section headers below)
load_report_data <- function(cfg, rebuild = FALSE) {
  cache_file <- file.path(cfg$cache_dir, paste0('report_data_', cfg$run_tag, '_', cfg$water_type, '.rds'))
  if (!rebuild && file.exists(cache_file)) {
    message('Loading cached report data: ', cache_file)
    return(readRDS(cache_file))
  }
  message('Building report data from the raw GCAM output (this takes about a minute) ...')
  dat <- build_report_data(cfg)
  saveRDS(dat, cache_file)
  message('Cached to: ', cache_file)
  dat
}

#' Build all report tables from the raw GCAM output
#'
#' @param cfg configuration list from report_setup.R
#' @return named list of tables
build_report_data <- function(cfg) {

  p     <- cfg$paths
  conv  <- cfg$conv_ej_twh      # EJ -> TWh
  y0    <- cfg$start_year
  out   <- list()

  # Reads one query folder
  read_query <- function(name) read_scenario_dir(file.path(p$output_dir, name))


  #'@===========================================================================
  # 1. Spatial and region mappings ----
  #'@===========================================================================

  # US states (simple features); Puerto Rico excluded
  out$state_sf <- us_maps$mapUS52Compact %>%
    dplyr::select(state = subRegion, geometry) %>%
    dplyr::filter(state != 'PR') %>%
    sf::st_transform(4326)

  # GCAM's 32 regions (post v8.1)
  out$region_sf <- sf::st_read(p$region_shp, quiet = TRUE) %>%
    dplyr::select(region = regn_nm, geometry)

  # Literature estimates of data center electricity (TWh)
  out$elec_usa_literature    <- data.table::fread(p$lit_usa)
  out$elec_global_literature <- data.table::fread(p$lit_global)


  #'@===========================================================================
  # 2. Data center services ----
  #'@===========================================================================

  dc_outputs <- read_query('datacenter_outputs')   # service supply and demand
  pop        <- read_query('population') %>%       # population (thousands -> persons)
    dplyr::mutate(value = value * 1e3)

  ## Service demand (regional) ----
  # 32 regions; sector names lose the 'regional ' prefix
  out$service_demand_region <- dc_outputs %>%
    dplyr::filter(grepl('regional', sector), !region %in% gcam_state) %>%
    dplyr::mutate(sector = gsub('regional ', '', sector)) %>%
    dplyr::group_by(scenario, region, sector, year, Units) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    dplyr::select(scenario, region, sector, year, value, units = Units)

  # aggregated to the six report regions
  out$service_demand_region_agg <- out$service_demand_region %>%
    update_region_report() %>%
    dplyr::group_by(scenario, region, sector, year, units) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop')

  ## Service demand per capita ----
  pop_agg <- pop %>%
    dplyr::filter(!region %in% gcam_state) %>%
    update_region_report() %>%
    dplyr::group_by(scenario, region, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop')

  out$service_demand_pc_region_agg <- out$service_demand_region_agg %>%
    dplyr::left_join(pop_agg, by = c('scenario', 'region', 'year'), suffix = c('', '.pop')) %>%
    dplyr::mutate(value = value / value.pop,
                  units = paste0(units, ' per capita')) %>%
    dplyr::select(scenario, region, sector, year, value, units)

  ## Service supply (regional) ----
  # all U.S. states are summed into 'USA'
  out$service_supply_region <- dc_outputs %>%
    dplyr::filter(!grepl('regional', sector), region != 'USA') %>%
    dplyr::mutate(region = ifelse(region %in% gcam_state, 'USA', region)) %>%
    dplyr::group_by(scenario, region, sector, year, Units) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    dplyr::select(scenario, region, sector, year, value, units = Units)

  out$service_supply_region_agg <- out$service_supply_region %>%
    update_region_report() %>%
    dplyr::group_by(scenario, region, sector, year, units) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop')

  ## Implied net trade = supply - demand ----
  out$net_trade_region <- out$service_supply_region %>%
    dplyr::left_join(out$service_demand_region,
                     by = c('scenario', 'region', 'sector', 'year', 'units'),
                     suffix = c('.supply', '.demand')) %>%
    dplyr::mutate(value = value.supply - value.demand) %>%
    dplyr::select(scenario, region, sector, year, value, units)


  #'@===========================================================================
  # 3. Data center electricity ----
  #'@===========================================================================

  dc_inputs    <- read_query('datacenter_inputs')   # data center inputs: electricity, water
  final_energy <- read_query('final_energy')        # electricity demand of all end uses

  # Fill years without a value (2025 onward) so every series is complete
  fill_years <- function(df) {
    df %>%
      dplyr::group_by(scenario, region, sector, subsector) %>%
      tidyr::fill(value, .direction = 'downup') %>%
      dplyr::mutate(value = value * conv,
                    units = 'TWh') %>%
      dplyr::ungroup() %>%
      dplyr::select(scenario, region, sector, subsector, year, value, units)
  }

  ## Data center electricity by state (51 states) and by region (32 regions; states -> 'USA') ----
  out$elec_dc_state <- dc_inputs %>%
    dplyr::filter(input == 'elect_td_ind', region %in% gcam_state) %>%
    fill_years()

  out$elec_dc_region <- dc_inputs %>%
    dplyr::filter(input == 'elect_td_ind') %>%
    dplyr::mutate(region = ifelse(region %in% gcam_state, 'USA', region)) %>%
    fill_years()

  ## Electricity demand of all end uses (TWh): building, industry (incl. data centers), transport ----
  elec_demand_region <- final_energy %>%
    dplyr::filter(input %in% c('elect_td_bld', 'elect_td_ind', 'elect_td_trn')) %>%
    dplyr::group_by(scenario, region, sector, input, year) %>%
    dplyr::summarise(value = sum(as.numeric(value)) * conv, .groups = 'drop') %>%
    dplyr::mutate(units = 'TWh')

  ## Data center share of total electricity demand (%) ----
  out$elec_dc_demand_share <- elec_demand_region %>%
    dplyr::filter(year >= y0) %>%
    dplyr::mutate(group  = ifelse(grepl('data center', sector), 'value_dc', 'value_nondc'),
                  region = ifelse(region %in% gcam_state, 'USA', region)) %>%
    dplyr::group_by(scenario, region, group, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    tidyr::pivot_wider(names_from = 'group', values_from = 'value') %>%
    dplyr::mutate(value_dc = ifelse(is.na(value_dc), 0, value_dc),
                  value = 100 * value_dc / (value_dc + value_nondc)) %>%
    dplyr::select(scenario, region, year, value)


  #'@===========================================================================
  # 4. Direct and indirect water ----
  #'@===========================================================================

  ## Direct water: used on site by data centers (cooling) ----
  out$water_direct_dc_state <- dc_inputs %>%
    dplyr::filter(grepl(paste0('water_td_ind', cfg$water_input_suffix), input),
                  region %in% gcam_state) %>%
    dplyr::group_by(scenario, region, sector, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop')

  ## Water use by sector and electricity-sector water by technology (km3) ----
  water_wd      <- read_query(paste0('water_', cfg$water_type)) %>%
    dplyr::mutate(type = cfg$water_type)
  water_wd_tech <- read_query(paste0('water_', cfg$water_type, '_tech')) %>%
    dplyr::mutate(type = cfg$water_type)

  # Water use by state and sector
  out$water_sector_state <- water_wd %>%
    dplyr::filter(region %in% gcam_state) %>%
    dplyr::mutate(sector = dplyr::case_when(
      grepl('_an_',   sector) ~ 'livestock',
      grepl('_elec_', sector) ~ 'electricity',
      grepl('_ind_',  sector) ~ 'industry',
      grepl('_irr_',  sector) ~ 'irrigation',
      grepl('_muni_', sector) ~ 'municipal',
      grepl('_pri_',  sector) ~ 'mining')) %>%
    dplyr::group_by(scenario, region, sector, year, type, units = Units) %>%
    dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = 'drop')

  ## Indirect water: water used by power plants to serve data center electricity ----
  # Proportional-sharing flow tracing within each grid region (Method 3').
  # Per state: W = electricity water use, G = generation, D = consumption,
  #            DC = data center electricity, w = W / G (water intensity)
  #  1. Net flows: self-use = min(G, D), export = max(G - D, 0), import = max(D - G, 0)
  #  2. Imports are supplied in proportion by the exporters of the same grid region,
  #     so every importer receives the export-weighted mean water intensity
  #  3. Data centers get the same supply mix as other consumers in their state:
  #     in-state DC water  = (DC / D) * w * self-use
  #     imported DC water  = (DC / D) * w_export * import
  #     exported DC water  = water used in exporting states to serve DC elsewhere
  mapping_states_grid <- data.table::fread(p$states_grid) %>%
    dplyr::mutate(grid_region = ifelse(state == 'VA', 'Mid-Atlantic grid', grid_region)) %>%
    dplyr::select(region = state, grid_region)

  # State electricity generation (TWh)
  elec_gen_state <- read_query('elec_gen') %>%
    dplyr::filter(region %in% gcam_state) %>%
    dplyr::group_by(scenario, region, year) %>%
    dplyr::summarise(generation = sum(as.numeric(value)) * conv, .groups = 'drop')

  # State electricity water use (km3)
  water_elec_state <- water_wd_tech %>%
    dplyr::filter(region %in% gcam_state, sector %in% 'electricity') %>%
    dplyr::group_by(scenario, region, type, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop')

  # State generation, consumption and net flows
  elec_trade_state <- elec_gen_state %>%
    dplyr::filter(year >= y0) %>%
    dplyr::left_join(out$elec_dc_state %>%
                       dplyr::group_by(scenario, region, year) %>%
                       dplyr::summarise(elec_dc = sum(value), .groups = 'drop'),
                     by = c('scenario', 'region', 'year')) %>%
    dplyr::left_join(elec_demand_region %>%
                       dplyr::filter(region %in% gcam_state) %>%
                       dplyr::group_by(scenario, region, year) %>%
                       dplyr::summarise(consumption = sum(value), .groups = 'drop'),
                     by = c('scenario', 'region', 'year')) %>%
    dplyr::left_join(mapping_states_grid, by = 'region') %>%
    tidyr::replace_na(list(elec_dc = 0, consumption = 0)) %>%
    dplyr::mutate(elec_selfuse = pmin(generation, consumption),
                  elec_export  = pmax(generation - consumption, 0),
                  elec_import  = pmax(consumption - generation, 0),
                  share_elec_dc = ifelse(consumption > 0, elec_dc / consumption, 0))

  # State water intensity and flows
  flow_state <- water_elec_state %>%
    dplyr::inner_join(elec_trade_state, by = c('scenario', 'region', 'year')) %>%
    dplyr::mutate(intensity = ifelse(generation > 0, value / generation, 0)) %>%
    dplyr::select(scenario, grid_region, region, type, year, water_elec = value, intensity,
                  generation, elec_selfuse, elec_export, elec_import, share_elec_dc)

  # Grid-region quantities: export-weighted intensity of exporters and
  # import-weighted data center share of importers
  trade_grid <- flow_state %>%
    dplyr::group_by(scenario, grid_region, type, year) %>%
    dplyr::summarise(elec_export_grid = sum(elec_export),
                     elec_import_grid = sum(elec_import),
                     intensity_export = ifelse(sum(elec_export) > 0,
                                               sum(intensity * elec_export) / sum(elec_export), 0),
                     share_dc_import  = ifelse(sum(elec_import) > 0,
                                               sum(share_elec_dc * elec_import) / sum(elec_import), 0),
                     .groups = 'drop')
  flow_state <- flow_state %>%
    dplyr::left_join(trade_grid, by = c('scenario', 'grid_region', 'type', 'year'))

  # In-state, imported and exported indirect water of data centers
  dc_instate <- flow_state %>%
    dplyr::mutate(value = share_elec_dc * intensity * elec_selfuse) %>%
    dplyr::select(scenario, region, type, year, value)
  dc_import <- flow_state %>%
    dplyr::mutate(value = share_elec_dc * intensity_export * elec_import) %>%
    dplyr::select(scenario, region, type, year, value)
  dc_export <- flow_state %>%
    dplyr::mutate(elec_export_delivered = ifelse(elec_export_grid > 0,
                                                 elec_export * pmin(elec_import_grid / elec_export_grid, 1), 0),
                  value = intensity * elec_export_delivered * share_dc_import) %>%
    dplyr::select(scenario, region, type, year, value)

  # Total indirect water of data centers by state
  out$water_indirect_dc_state <- dc_instate %>%
    dplyr::left_join(dc_import, by = c('scenario', 'region', 'type', 'year'),
                     suffix = c('_instate', '_import')) %>%
    tidyr::replace_na(list(value_instate = 0, value_import = 0)) %>%
    dplyr::mutate(value = value_instate + value_import)

  # Partition of each state's electricity water: non-data-center + data center use
  out$water_elec_dc_state <- water_elec_state %>%
    dplyr::filter(year >= y0) %>%
    dplyr::left_join(dc_instate %>% dplyr::rename(dc_instate = value),
                     by = c('scenario', 'region', 'type', 'year')) %>%
    dplyr::left_join(dc_export %>% dplyr::rename(dc_export = value),
                     by = c('scenario', 'region', 'type', 'year')) %>%
    dplyr::left_join(dc_import %>% dplyr::rename(dc_import = value),
                     by = c('scenario', 'region', 'type', 'year')) %>%
    tidyr::replace_na(list(dc_instate = 0, dc_export = 0, dc_import = 0)) %>%
    dplyr::select(scenario, region, type, year, dc_instate, dc_export, dc_import)

  ## Water by sector including data centers (direct + indirect) ----
  # Data center water is split out of the industry and electricity sectors so
  # the stacked bars of Figs 3.12 and 3.15 add up to total water use:
  #   electricity -> electricity - (in-state + exported data center water)
  #   industry    -> industry - direct data center water
  out$water_sector_dc <- out$water_sector_state %>%
    dplyr::group_by(scenario, region, sector, type, year) %>%
    dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = 'drop') %>%
    tidyr::pivot_wider(names_from = 'sector', values_from = 'value', values_fill = 0) %>%
    dplyr::left_join(out$water_direct_dc_state %>%
                       dplyr::group_by(scenario, region, year) %>%
                       dplyr::summarise(dc_direct = sum(value, na.rm = TRUE), .groups = 'drop'),
                     by = c('scenario', 'region', 'year')) %>%
    dplyr::left_join(out$water_elec_dc_state %>%
                       dplyr::mutate(dc_indirect  = dc_instate + dc_import,
                                     elec_excl_dc = dc_instate + dc_export) %>%
                       dplyr::select(scenario, region, type, year, dc_indirect, elec_excl_dc),
                     by = c('scenario', 'region', 'type', 'year')) %>%
    tidyr::replace_na(list(dc_direct = 0, dc_indirect = 0)) %>%
    dplyr::mutate(electricity = electricity - elec_excl_dc,
                  industry    = industry - dc_direct) %>%
    tidyr::pivot_longer(cols = c(electricity, industry, irrigation, livestock,
                                 mining, municipal, dc_direct, dc_indirect),
                        names_to = 'sector', values_to = 'value') %>%
    dplyr::mutate(subsector = sector) %>%
    dplyr::filter(year >= cfg$start_year, year <= cfg$end_year)

  out
}
