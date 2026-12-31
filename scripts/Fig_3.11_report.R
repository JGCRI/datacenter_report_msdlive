#'##############################################################################
#
# Fig_3.11_report.R
# Report section 3.3 (U.S. and global data center electricity demands)
#
# Figure: Data center share of total electricity consumption by region,
#         all 21 scenarios + 2050 range of parameter groups.
#
#'##############################################################################

#' Data center share of electricity consumption, by report region
#'
#' One panel per report region: data center electricity as % of the region's
#' total electricity consumption (buildings + industry + transport), with the
#' 2050 range boxes of the parameter groups. Regions inside ROW-Low / ROW-High
#' are averaged.
#'
#' @param dat report_data list (uses dat$elec_dc_demand_share)
#' @return ggplot with attribute fig_spec
fig_3_11 <- function(dat = report_data) {

  ## Step 1: share (%) by report region ----
  df_plot <- dat$elec_dc_demand_share %>%
    dplyr::filter(year >= 2021, year <= cfg$end_year) %>%
    update_region_report() %>%
    dplyr::group_by(scenario, region, year) %>%
    dplyr::summarise(value = mean(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(region    = factor(region, levels = region_order),
                  facet_row = region,
                  subsector = scenario_label,
                  group     = scenario_label)

  ## Step 2: line chart, one panel per region ----
  p <- plot_by_subsector(df_plot,
                         chart_type   = 'line',
                         facet_type   = 'facet_wrap',
                         facet_ncol   = 3,
                         group_styles = scenario_styles(lw_base = 0.9, lw_other = 0.7),
                         color_order  = c(setdiff(levels(scenario_lookup$scenario_label), cfg$label_baseline),
                                          cfg$label_baseline),
                         ylab         = 'Data Center Electricity Share of Total Electricity Consumption (%)',
                         legend_ncol  = 6,
                         theme_add    = ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0)))
  p <- p + ggplot2::theme(panel.border  = ggplot2::element_rect(color = 'grey50', fill = NA, linewidth = 1),
                          panel.spacing = grid::unit(1.5, 'lines'))

  ## Step 3: 2050 range boxes ----
  p <- add_scenario_range(p, data = df_plot, group = scenario_group, pal_color = pal_group, year = 2050)

  finish_fig(p, 'Fig_3.11_report', width = 12, height = 10)
}
