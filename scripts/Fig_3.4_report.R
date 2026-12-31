#'##############################################################################
#
# Fig_3.4_report.R
# Report section 3.2 (global data center service trade)
#
# Figure: Implied net export of data center services by GCAM region (maps),
#         Base and the four siting / trade sensitivities, 2030-2050.
#
#'##############################################################################

#' Net export of services, world maps (rows = scenarios, columns = years)
#'
#' Map of the 32 GCAM regions coloured by net export (supply - demand, summed
#' over the non-crypto services); positive (teal) = net exporter, negative
#' (pink) = net importer. Top: Base in 2025; grid: Base and the four siting
#' sensitivities (investment capacity and domestic preference) in 2030, 2040, 2050.
#'
#' @param dat report_data list (uses dat$net_trade_region, dat$region_sf)
#' @return patchwork object with attribute fig_spec
fig_3_4 <- function(dat = report_data) {

  map_years     <- c(2030, 2040, 2050)
  map_scenarios <- c(cfg$label_baseline, 'Inv capac_GDP', 'Inv capac_2025',
                     'Dom pref_no trade', 'Dom pref_2025')

  ## Step 1: net export by region, scenario and year ----
  df_plot <- dat$net_trade_region %>%
    dplyr::filter(year %in% c(2025, map_years), !grepl('crypto', sector)) %>%
    dplyr::group_by(scenario, region, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    tidyr::complete(year = c(2025, map_years), tidyr::nesting(scenario, region),
                    fill = list(value = 0)) %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(scenario_label = as.character(scenario_label)) %>%
    dplyr::filter(scenario_label %in% map_scenarios)

  # Attach the region geometry
  sf_plot <- dat$region_sf %>%
    dplyr::inner_join(df_plot, by = 'region') %>%
    dplyr::select(region, year, scenario, scenario_label, value)

  ## Step 2: map breaks (uneven: most regions trade little) and palette ----
  value_breaks <- c(-10, -5, -1, -0.5, -0.1, 0, 0.1, 0.5, 1, 5, 10)
  pal_fun <- function(n) make_diverging_white(value_breaks, neg_color = '#C75DAA', pos_color = '#009B9F')

  ## Step 3: map grid, absolute values for all scenarios ----
  p <- plot_diff_map(sf_plot,
                     type            = 'combined',
                     ref_scenario    = NULL,          # every scenario shown as plain values
                     single_year     = 2025,
                     single_scenario = cfg$label_baseline,
                     grid_years      = map_years,
                     grid_scenarios  = map_scenarios,
                     value_breaks    = value_breaks,
                     pal_value_fun   = pal_fun,
                     legend_value    = bquote('Service Net Export (' * 10^18 * 'TFLOP/year)'),
                     legend_bar_length = 20,
                     legend_single   = FALSE,
                     single_shift    = 0.4,
                     heights         = c(1, 6.1))

  finish_fig(p, 'Fig_3.4_report', width = 10, height = 12)
}
