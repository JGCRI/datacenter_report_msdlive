#'##############################################################################
#
# Fig_3.9_report.R
# Report section 3.3 (U.S. and global data center electricity demands)
#
# Figure: Global data center electricity, GCAM sensitivities vs. literature (to 2035).
#
#'##############################################################################

#' Global data center electricity compared with published estimates
#'
#' Same layout as Fig 3.6 but global: GCAM Base (black) and the min-max band of
#' all sensitivities, against six highlighted literature sources (IEA, Goldman
#' Sachs, Semianalysis, McKinsey, Deloitte, The Shift Project).
#'
#' @param dat report_data list (uses dat$elec_dc_region, dat$elec_global_literature)
#' @return ggplot with attribute fig_spec
fig_3_9 <- function(dat = report_data) {

  last_year <- 2035

  ## Step 1: GCAM global total electricity (TWh) by scenario ----
  df_gcam <- dat$elec_dc_region %>%
    dplyr::filter(scenario %in% cfg$select_scenarios,
                  year >= cfg$start_year, year <= last_year) %>%
    dplyr::group_by(scenario, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(group = factor(as.character(scenario_label),
                                 levels = levels(scenario_lookup$scenario_label)))

  ## Step 2: literature: highlighted sources, one line per published scenario ----
  lit_line_colors <- c('IEA (2026)'               = '#40e006',
                       'Goldman Sachs (2025)'     = '#e9da06',
                       'Semianalysis (2024)'      = '#6c6efd',
                       'McKinsey (2024)'          = '#fd6c6c',
                       'Deloitte Global (2024)'   = '#9e56b4',
                       'The Shift Project (2019)' = '#6cb7fd')

  # Column names look like 'IEA (2026)-Base'; the part before '-' is the source.
  # Only series with 2+ years can be drawn as lines.
  lit_high <- dat$elec_global_literature %>%
    tidyr::pivot_longer(-year, names_to = 'group', values_to = 'value') %>%
    dplyr::filter(!is.na(value), year >= cfg$start_year, year <= last_year) %>%
    dplyr::mutate(source_plot = sub('-.*', '', group)) %>%
    dplyr::filter(source_plot %in% names(lit_line_colors)) %>%
    dplyr::group_by(group) %>%
    dplyr::filter(dplyr::n_distinct(year) > 1) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(source_plot = factor(source_plot, levels = names(lit_line_colors))) %>%
    dplyr::arrange(group, year)

  ## Step 3: GCAM band + Base line ----
  p <- plot_gcam_band(df_gcam,
                      group_styles = scenario_styles(lw_base = 1.2, lw_other = 1),
                      ylim = c(0, 11500),
                      ylab = 'Data Center Electricity Demand (TWh/year)')

  ## Step 4: literature on top, with its own colour scale and legend ----
  p <- p +
    ggnewscale::new_scale_color() +
    ggplot2::geom_line(data = lit_high,
                       ggplot2::aes(x = year, y = value, group = group, color = source_plot),
                       linetype = 'solid', linewidth = 0.8, alpha = 0.8) +
    ggplot2::scale_color_manual(values = lit_line_colors,
                                breaks = names(lit_line_colors),
                                drop   = FALSE,
                                name   = NULL,
                                guide  = ggplot2::guide_legend(ncol = 2, order = 2))

  finish_fig(p, 'Fig_3.9_report', width = 10, height = 7.5)
}
