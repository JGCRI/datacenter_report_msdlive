#'##############################################################################
#
# Fig_3.2_report.R
# Report section 3.1 (data center service demands)
#
# Figure: Service demand per capita by service (rows) and region (columns),
#         all 21 scenarios.
#
#'##############################################################################

#' Service demand per capita by service and region
#'
#' A grid of panels: rows are the services (AI inferencing, AI training,
#' traditional, other, crypto-mining), columns are the report regions. Each panel
#' shows the 21 scenarios; y axes are free because services differ by orders of
#' magnitude.
#'
#' @param dat report_data list (uses dat$service_demand_pc_region_agg)
#' @return ggplot with attribute fig_spec
fig_3_2 <- function(dat = report_data) {

  ## Step 1: data ----
  # Unit conversion: 10^18 TFLOP/capita -> 10^9 TFLOP/capita (x 1e9)
  df_plot <- dat$service_demand_pc_region_agg %>%
    dplyr::filter(year >= 2021, year <= cfg$end_year) %>%
    tidyr::complete(year = c(2021, seq(2025, cfg$end_year, 5)),
                    tidyr::nesting(scenario, region, sector, units),
                    fill = list(value = 0)) %>%
    add_scenario_info(cols = 'scenario_label') %>%
    update_service_name() %>%
    dplyr::mutate(facet_row = gsub('Hyperscale-', '', sector),
                  facet_row = factor(facet_row, levels = c('AI Inferencing', 'AI Training',
                                                           'Traditional', 'Other', 'Crypto-Mining')),
                  facet_col = region,
                  subsector = scenario_label,
                  group     = scenario_label,
                  value     = value * 1e9)

  ## Step 2: line styles ----
  sim_styles <- scenario_styles(lw_base = 0.9, lw_other = 0.7)

  ## Step 3: line chart, services x regions ----
  p <- plot_by_subsector(df_plot,
                         chart_type   = 'line',
                         facet_type   = 'facet_grid',
                         facet_scale  = 'free_y',
                         group_styles = sim_styles,
                         color_order  = c(setdiff(levels(scenario_lookup$scenario_label), cfg$label_baseline),
                                          cfg$label_baseline),
                         ylab         = bquote('Service Demand per Capita (' * 10^9 * 'TFLOP for Non-Crypto; ' * 10^9 * 'THash for Crypto)'),
                         legend_ncol  = 6,
                         theme_add    = ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 0.5, vjust = 0.5)))
  p <- p + ggplot2::theme(panel.border  = ggplot2::element_rect(color = 'grey50', fill = NA, linewidth = 1),
                          panel.spacing = grid::unit(1, 'lines'))

  finish_fig(p, 'Fig_3.2_report', width = 12, height = 11)
}
