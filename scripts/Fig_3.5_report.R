#'##############################################################################
#
# Fig_3.5_report.R
# Report section 3.3 (U.S. and global data center electricity demands)
#
# Figure: Global data center services (a) and electricity (b) by service type,
#         Base scenario, with growth relative to 2025.
#
#'##############################################################################

#' Global service demand and data center electricity, by service type
#'
#' Two stacked-area panels for the Base scenario: (a) service demand
#' (10^18 TFLOP) and (b) electricity (TWh), both summed over all regions. The
#' label at 2050 gives how many times larger the 2050 total is than 2025.
#'
#' @param dat report_data list (uses dat$service_demand_region, dat$elec_dc_region)
#' @return ggplot with attribute fig_spec
fig_3_5 <- function(dat = report_data) {

  panel_levels <- c('(a)~Data~Center~Services~(10^18~TFLOP)',
                    '(b)~Data~Center~Electricity~(TWh)')

  ## Step 1: global totals by service type, Base scenario ----
  df_plot <- dplyr::bind_rows(
    dat$service_demand_region %>% dplyr::mutate(facet_row = panel_levels[1]),
    dat$elec_dc_region        %>% dplyr::mutate(facet_row = panel_levels[2])) %>%
    dplyr::filter(scenario == cfg$scen_ref,
                  year >= cfg$start_year, year <= cfg$end_year) %>%
    dplyr::group_by(scenario, sector, facet_row, year) %>%
    dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = 'drop') %>%
    dplyr::mutate(facet_row = factor(facet_row, levels = panel_levels))

  ## Step 2: growth of the 2050 total relative to 2025 (label of each panel) ----
  df_label <- df_plot %>%
    dplyr::group_by(facet_row, year) %>%
    dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = 'drop') %>%
    dplyr::arrange(facet_row, year) %>%
    dplyr::group_by(facet_row) %>%
    dplyr::mutate(value_lag  = dplyr::lag(value),
                  value_2025 = value[year == 2025],
                  growth     = value / value_2025,
                  x          = (year + dplyr::lag(year)) / 2,   # midpoint of the last interval
                  y          = pmax(value, value_lag),
                  label      = paste0(sprintf('~%.1f', growth), 'x\n2025 level')) %>%
    dplyr::ungroup() %>%
    dplyr::filter(year == 2050)

  pal_service <- c('traditional data center'           = '#ffc759',
                   'hyperscale-other data center'      = '#ff7b9c',
                   'hyperscale-ai-training data center'  = '#607196',
                   'hyperscale-ai-inference data center' = '#babfd1',
                   'crypto-mining data center'         = '#e8e9ed')

  ## Step 3: stacked areas, one panel per quantity ----
  p <- ggplot2::ggplot() +
    ggplot2::geom_area(data = df_plot, ggplot2::aes(x = year, y = value, fill = sector)) +
    ggplot2::geom_text(data = df_label, ggplot2::aes(x = x, y = y, label = label),
                       inherit.aes = FALSE, hjust = 1, nudge_x = -1,
                       vjust = 0.9, size = 4, color = 'grey20') +
    ggplot2::facet_wrap(~facet_row, ncol = 2, scales = 'free_y', labeller = ggplot2::label_parsed) +
    ggplot2::scale_fill_manual(values = pal_service) +
    ggplot2::scale_y_continuous(breaks = scales::breaks_pretty(n = 5),
                                expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2)) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_report() +
    ggplot2::theme(strip.background = ggplot2::element_blank(),
                   legend.position  = 'bottom',
                   axis.ticks.x     = ggplot2::element_line(color = 'grey85'),
                   axis.text.x      = ggplot2::element_text(margin = ggplot2::margin(t = 10, unit = 'pt')),
                   strip.text       = ggplot2::element_text(hjust = 0, size = ggplot2::rel(1)),
                   panel.border     = ggplot2::element_rect(color = 'grey50', fill = NA, linewidth = 1),
                   panel.spacing    = grid::unit(1.5, 'lines'))

  finish_fig(p, 'Fig_3.5_report', width = 10, height = 6)
}
