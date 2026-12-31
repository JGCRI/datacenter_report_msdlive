#'##############################################################################
#
# Fig_3.1_report.R
# Report section 3.1 (data center service demands)
#
# Figure: Total data center service demand by region, all 21 scenarios
#         (non-crypto services), with the 2050 range of each parameter group.
#
#'##############################################################################

#' Service demand by region (all scenarios + range boxes)
#'
#' One panel per report region (USA, China, EU, India, ROW-Low, ROW-High). Each
#' line is one scenario (colour = the parameter it changes, linetype = first or
#' second deviant, thick black = Base). Boxes to the right of each panel show
#' the 2050 spread of the Service / Siting / Technology scenario groups.
#'
#' @param dat report_data list (uses dat$service_demand_region_agg)
#' @return ggplot with attribute fig_spec (see save_fig / show_fig)
fig_3_1 <- function(dat = report_data) {

  ## Step 1: data ----
  # Total service demand (10^18 TFLOP/yr), crypto-mining excluded; years
  # missing in the output are filled with 0 so every series has the same years
  df_plot <- dat$service_demand_region_agg %>%
    dplyr::filter(year >= cfg$start_year, year <= cfg$end_year,
                  !grepl('crypto', sector)) %>%
    tidyr::complete(year = c(2021, seq(2025, cfg$end_year, 5)),
                    tidyr::nesting(scenario, region, sector, units),
                    fill = list(value = 0)) %>%
    dplyr::group_by(scenario, region, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(region    = factor(region, levels = region_order),
                  facet_row = region,
                  subsector = scenario_label,
                  group     = scenario_label)

  ## Step 2: line styles (baseline thicker) ----
  sim_styles <- scenario_styles(lw_base = 1, lw_other = 0.8)

  ## Step 3: line chart, one panel per region ----
  p <- plot_by_subsector(df_plot,
                         chart_type   = 'line',
                         facet_type   = 'facet_wrap',
                         facet_ncol   = 3,
                         group_styles = sim_styles,
                         color_order  = c(setdiff(levels(scenario_lookup$scenario_label), cfg$label_baseline),
                                          cfg$label_baseline),
                         ylab         = bquote('Service Demand (' * 10^18 * 'TFLOP/year)'),
                         legend_ncol  = 6,
                         theme_add    = ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0)))
  p <- p + ggplot2::theme(panel.border  = ggplot2::element_rect(color = 'grey50', fill = NA, linewidth = 1),
                          panel.spacing = grid::unit(1.5, 'lines'))

  ## Step 4: 2050 range boxes of the scenario groups ----
  p <- add_scenario_range(p, data = df_plot, group = scenario_group, pal_color = pal_group, year = 2050)

  finish_fig(p, 'Fig_3.1_report', width = 12, height = 10)
}
