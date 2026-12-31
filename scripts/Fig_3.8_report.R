#'##############################################################################
#
# Fig_3.8_report.R
# Report section 3.3 (U.S. and global data center electricity demands)
#
# Figure: U.S. data center electricity by state (maps), Base and the two
#         state-suitability sensitivities.
#
#'##############################################################################

#' State-level data center electricity maps
#'
#' Top: Base scenario in 2025. Grid (rows = scenarios, columns = 2030 / 2040 /
#' 2050): Base electricity use (TWh) and, for the State suit_USGS and State
#' suit_2025 sensitivities, the DIFFERENCE from Base (diverging colours, white =
#' no change).
#'
#' @param dat report_data list (uses dat$elec_dc_state, dat$state_sf)
#' @return patchwork object with attribute fig_spec
fig_3_8 <- function(dat = report_data) {

  map_years     <- c(2030, 2040, 2050)
  map_scenarios <- c(cfg$label_baseline, 'State suit_USGS', 'State suit_2025')

  ## Step 1: state totals; non-baseline scenarios become differences from Base ----
  df_plot <- dat$elec_dc_state %>%
    dplyr::filter(year %in% c(2025, map_years)) %>%
    dplyr::group_by(scenario, region, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(scenario_label = as.character(scenario_label)) %>%
    dplyr::filter(scenario_label %in% map_scenarios) %>%
    calc_scenario_diff(ref_scenario = cfg$label_baseline)

  # Attach the state geometry
  sf_plot <- dat$state_sf %>%
    dplyr::inner_join(df_plot, by = c('state' = 'region')) %>%
    dplyr::select(region = state, year, scenario, scenario_label, value)

  ## Step 2: map breaks (uneven: a few states dominate, most differences are small) ----
  value_breaks <- c(0, 1, 5, 10, 15, 20, 35, 80, 130)
  diff_breaks  <- c(-70, -50, -30, -10, -5, -3, -1, -0.5, 0, 0.5, 1, 3, 5, 10, 30, 50, 70)

  ## Step 3: single map + grid ----
  p <- plot_diff_map(sf_plot,
                     type            = 'combined',
                     ref_scenario    = cfg$label_baseline,
                     single_year     = 2025,
                     single_scenario = cfg$label_baseline,
                     grid_years      = map_years,
                     grid_scenarios  = map_scenarios,
                     value_breaks    = value_breaks,
                     diff_breaks     = diff_breaks,
                     legend_value    = 'Data Center Electricity Consumption (TWh)',
                     legend_diff     = 'Difference from Base Scenario (TWh)',
                     legend_bar_length = 18,
                     legend_single   = FALSE,
                     single_shift    = 0.6,
                     heights         = c(1, 4.2))

  finish_fig(p, 'Fig_3.8_report', width = 9, height = 10)
}
