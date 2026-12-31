#'##############################################################################
#
# Fig_3.14_report.R
# Report section 3.4 (direct and indirect water use in the U.S.)
#
# Figure: Direct data center water by state (maps), Base and four sensitivities.
#
#'##############################################################################

#' State-level direct water use of data centers (maps)
#'
#' Rows: Base (values, km3/yr) and four sensitivities (WUE faster / slower,
#' State suit USGS / 2025) shown as DIFFERENCES from Base; columns: 2030, 2040,
#' 2050. White = no change from Base.
#'
#' @param dat report_data list (uses dat$water_direct_dc_state, dat$state_sf)
#' @return patchwork object with attribute fig_spec
fig_3_14 <- function(dat = report_data) {

  map_years     <- c(2030, 2040, 2050)
  map_scenarios <- c(cfg$label_baseline, 'WUE_faster', 'WUE_slower', 'State suit_USGS', 'State suit_2025')

  ## Step 1: state totals; non-baseline scenarios become differences from Base ----
  df_plot <- dat$water_direct_dc_state %>%
    dplyr::filter(year %in% c(2025, map_years)) %>%
    dplyr::group_by(scenario, region, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(scenario_label = as.character(scenario_label)) %>%
    dplyr::filter(scenario_label %in% map_scenarios) %>%
    calc_scenario_diff(ref_scenario = cfg$label_baseline)

  sf_plot <- dat$state_sf %>%
    dplyr::inner_join(df_plot, by = c('state' = 'region')) %>%
    dplyr::select(region = state, year, scenario, scenario_label, value)

  ## Step 2: map breaks ----
  value_breaks <- c(0, 0.001, 0.003, 0.005, 0.007, 0.009, 0.015, 0.03, 0.06)
  diff_breaks  <- c(-0.035, -0.02, -0.01, -0.006, -0.003, -0.001, -0.0005, 0,
                    0.0005, 0.001, 0.003, 0.006, 0.01, 0.02, 0.035)

  ## Step 3: map grid ----
  p <- plot_diff_map(sf_plot,
                     type            = 'grid',
                     ref_scenario    = cfg$label_baseline,
                     grid_years      = map_years,
                     grid_scenarios  = map_scenarios,
                     value_breaks    = value_breaks,
                     diff_breaks     = diff_breaks,
                     legend_value    = bquote('Data Center Direct Water ' * .(cfg$water_label) * ' (' * km^3 * '/year)'),
                     legend_diff     = bquote('Difference from Base Scenario (' * km^3 * '/year)'),
                     legend_bar_length = 22)

  finish_fig(p, 'Fig_3.14_report', width = 10, height = 13)
}
