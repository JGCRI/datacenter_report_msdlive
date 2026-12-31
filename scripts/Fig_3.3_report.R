#'##############################################################################
#
# Fig_3.3_report.R
# Report section 3.2 (global data center service trade)
#
# Figure: Service supply, demand and net export by region (Base scenario).
#
#'##############################################################################

#' Service supply vs. demand vs. net export, by report region (stacked bars)
#'
#' Three panels (Supply, Demand, Net Export), each stacked by region. A region
#' whose supply exceeds its demand is a net exporter of data center services.
#' Crypto-mining is excluded. Net export = supply - demand (computed on the 32
#' GCAM regions first, then grouped into report regions).
#'
#' @param dat report_data list
#' @return ggplot with attribute fig_spec
fig_3_3 <- function(dat = report_data) {

  ## Step 1: supply, demand and net export by report region ----
  net_export <- dat$service_demand_region %>%
    dplyr::left_join(dat$service_supply_region,
                     by = c('region', 'year', 'scenario', 'sector'),
                     suffix = c('.demand', '.supply')) %>%
    dplyr::mutate(value = value.supply - value.demand) %>%
    update_region_report() %>%
    dplyr::group_by(scenario, region, year, sector) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop')

  df_combined <- dplyr::bind_rows(
    dat$service_demand_region_agg %>% dplyr::mutate(facet_row = 'Demand'),
    dat$service_supply_region_agg %>% dplyr::mutate(facet_row = 'Supply'),
    net_export                    %>% dplyr::mutate(facet_row = 'Net Export'))

  ## Step 2: Base scenario, non-crypto services summed ----
  df_plot <- df_combined %>%
    dplyr::filter(scenario == cfg$scen_ref,
                  year >= 2021, year <= cfg$end_year,
                  !grepl('crypto', sector)) %>%
    dplyr::group_by(scenario, region, year, facet_row) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    dplyr::mutate(region    = factor(region, levels = region_order),
                  facet_row = factor(facet_row, levels = c('Supply', 'Demand', 'Net Export')),
                  subsector = region,
                  group     = region)

  ## Step 3: stacked bars by region ----
  p <- plot_by_subsector(df_plot,
                         chart_type  = 'bar',
                         facet_type  = 'facet_wrap',
                         ylab        = bquote('Service (' * 10^18 * 'TFLOP/year)'),
                         pal_color   = pal_region,
                         stack_order = region_order,
                         legend_ncol = 5)

  finish_fig(p, 'Fig_3.3_report', width = 12, height = 5)
}
