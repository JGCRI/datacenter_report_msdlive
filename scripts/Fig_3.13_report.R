#'##############################################################################
#
# Fig_3.13_report.R
# Report section 3.4 (direct and indirect water use in the U.S.)
#
# Figure: U.S. direct (a) and indirect (b) data center water, all 21 scenarios
#         + 2050 range of parameter groups.
#
#'##############################################################################

#' Direct vs. indirect data center water use, all scenarios
#'
#' Two panels (Direct / Indirect Water Consumption), U.S. total, one line per
#' scenario, with the 2050 range boxes of the parameter groups. Both panels share
#' the y axis.
#'
#' @param dat report_data list (uses dat$water_direct_dc_state, dat$water_indirect_dc_state)
#' @return ggplot with attribute fig_spec
fig_3_13 <- function(dat = report_data) {

  ## Step 1: U.S. total direct and indirect water by scenario (km3/yr) ----
  df_plot <- dplyr::bind_rows(
    dat$water_direct_dc_state   %>% dplyr::mutate(facet_row = 'Direct Water Consumption'),
    dat$water_indirect_dc_state %>% dplyr::filter(type == cfg$water_type) %>%
                                    dplyr::mutate(facet_row = 'Indirect Water Consumption')) %>%
    dplyr::filter(year >= 2021, year <= cfg$end_year) %>%
    dplyr::group_by(scenario, facet_row, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(subsector = scenario_label,
                  group     = scenario_label)

  ## Step 2: line chart, one panel each for direct and indirect ----
  p <- plot_by_subsector(df_plot,
                         chart_type   = 'line',
                         facet_type   = 'facet_wrap',
                         facet_ncol   = 2,
                         group_styles = scenario_styles(lw_base = 0.9, lw_other = 0.7),
                         color_order  = c(setdiff(levels(scenario_lookup$scenario_label), cfg$label_baseline),
                                          cfg$label_baseline),
                         ylab         = bquote('Data Center Water ' * .(cfg$water_label) * ' (' * km^3 * '/year)'),
                         ylim         = c(0, 2.5),
                         legend_ncol  = 6,
                         theme_add    = ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0)))
  p <- p + ggplot2::theme(panel.border  = ggplot2::element_rect(color = 'grey50', fill = NA, linewidth = 1),
                          panel.spacing = grid::unit(1.5, 'lines'),
                          strip.text    = ggplot2::element_text(size = 16))

  ## Step 3: 2050 range boxes ----
  p <- add_scenario_range(p, data = df_plot, group = scenario_group, pal_color = pal_group, year = 2050)

  finish_fig(p, 'Fig_3.13_report', width = 12, height = 8)
}
