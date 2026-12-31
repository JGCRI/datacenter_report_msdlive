#'##############################################################################
#
# Fig_3.7_report.R
# Report section 3.3 (U.S. and global data center electricity demands)
#
# Figure: U.S. data center electricity, all 21 scenarios + 2050 range of parameter groups.
#
#'##############################################################################

#' U.S. data center electricity by scenario, with range boxes
#'
#' Left: one line per scenario, 2020-2050, with the 2025 total U.S. electricity
#' use as a dashed reference. Right: spread of the Service / Siting / Technology
#' scenario groups in 2050 (light = full range, dark = without the highest and
#' lowest scenario, dashed = Base).
#'
#' @param dat report_data list (uses dat$elec_dc_state)
#' @return patchwork object with attribute fig_spec
fig_3_7 <- function(dat = report_data) {

  usa_elec_total       <- 4200   # TWh; total U.S. electricity in 2025 (EIA)
  usa_elec_total_label <- '2025 U.S. Total Electricity'
  ylim <- c(0, 4200)             # shared by the line chart and the range chart

  ## Step 1: U.S. total by scenario ----
  df_plot <- dat$elec_dc_state %>%
    dplyr::filter(scenario %in% cfg$select_scenarios,
                  year >= cfg$start_year, year <= cfg$end_year) %>%
    dplyr::group_by(scenario, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(facet_row = 'USA',
                  subsector = scenario_label,
                  group     = scenario_label)

  ## Step 2: line chart ----
  p <- plot_by_subsector(df_plot,
                         chart_type   = 'line',
                         facet_type   = 'facet_wrap',
                         group_styles = scenario_styles(lw_base = 1.2, lw_other = 0.8),
                         ylab         = 'Data Center Electricity Demand (TWh/year)',
                         ylim         = ylim,
                         legend_ncol  = 1)
  p <- p +
    ggplot2::geom_hline(yintercept = usa_elec_total, color = 'grey30', linetype = 'dashed', linewidth = 0.6) +
    ggplot2::annotate('text', x = 2.5, y = usa_elec_total, label = usa_elec_total_label,
                      hjust = 0.5, vjust = -0.5, color = 'grey30', size = 12 / ggplot2::.pt) +
    ggplot2::theme(strip.text = ggplot2::element_blank())

  ## Step 3: 2050 range boxes (same y limits, y axis labels hidden) ----
  p_range <- plot_scenario_range(df_plot, group = scenario_group, pal_color = pal_group,
                                 ylim = ylim, year = 2050, ylab = NULL,
                                 theme_add = ggplot2::theme(
                                   axis.text.y  = ggplot2::element_blank(),
                                   axis.text.x  = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0),
                                   axis.ticks.y = ggplot2::element_blank()))

  ## Step 4: combine (line chart wide | range narrow, one shared legend) ----
  p_combined <- p + p_range +
    patchwork::plot_layout(widths = c(4, 1), guides = 'collect') +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 0, r = 0, b = 0, l = 0, unit = 'pt'))

  finish_fig(p_combined, 'Fig_3.7_report', width = 11, height = 6.5)
}
