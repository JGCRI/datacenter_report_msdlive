#'##############################################################################
#
# Fig_3.6_report.R
# Report section 3.3 (U.S. and global data center electricity demands)
#
# Figure: U.S. data center electricity, GCAM sensitivities vs. literature (to 2035).
#
#'##############################################################################

#' U.S. data center electricity compared with published estimates
#'
#' GCAM Base (black line) and the band spanned by all GCAM sensitivities (grey
#' lines + shaded min-max band), compared with literature estimates (LBNL, EIA,
#' EPRI, IEA, BloombergNEF). Each literature scenario (e.g., LBNL-Low / Ref /
#' High) is a line; BloombergNEF has only a single year and is drawn as a point.
#'
#' @param dat report_data list (uses dat$elec_dc_state, dat$elec_usa_literature)
#' @return ggplot with attribute fig_spec
fig_3_6 <- function(dat = report_data) {

  last_year <- 2035   # the literature is compared with GCAM only up to 2035

  ## Step 1: GCAM U.S. total electricity (TWh) by scenario ----
  df_gcam <- dat$elec_dc_state %>%
    dplyr::filter(scenario %in% cfg$select_scenarios,
                  year >= cfg$start_year, year <= last_year) %>%
    dplyr::group_by(scenario, year) %>%
    dplyr::summarise(value = sum(value), .groups = 'drop') %>%
    add_scenario_info(cols = 'scenario_label') %>%
    dplyr::mutate(group = factor(as.character(scenario_label),
                                 levels = levels(scenario_lookup$scenario_label)))

  ## Step 2: literature estimates in long format ----
  # Column names look like 'LBNL-Low': the part before '-' is the source
  lit_colors <- c('LBNL' = '#248fe7', 'EIA' = '#ffa886', 'EPRI' = '#db5ed5',
                  'IEA' = '#77e250', 'BloombergNEF*' = '#8e6fff')
  lit_point_groups <- 'BloombergNEF*'   # only a few scattered years -> points

  df_lit <- dat$elec_usa_literature %>%
    tidyr::pivot_longer(-year, names_to = 'group', values_to = 'value') %>%
    dplyr::filter(!is.na(value), year >= cfg$start_year, year <= last_year) %>%
    dplyr::mutate(source = factor(sub('-.*', '', group), levels = names(lit_colors))) %>%
    dplyr::arrange(group, year)
  lit_lines  <- df_lit %>% dplyr::filter(!group %in% lit_point_groups)
  lit_points <- df_lit %>% dplyr::filter( group %in% lit_point_groups)

  ## Step 3: GCAM band + Base line ----
  p <- plot_gcam_band(df_gcam,
                      group_styles = scenario_styles(lw_base = 1.2, lw_other = 0.8),
                      ylim = c(0, 2500),
                      ylab = 'Data Center Electricity Demand (TWh/year)')

  ## Step 4: literature on top, with its own colour scale and legend ----
  p <- p +
    ggnewscale::new_scale_color() +
    ggplot2::geom_line(data = lit_lines,
                       ggplot2::aes(x = year, y = value, group = group, color = source),
                       linetype = 'solid', linewidth = 0.8, alpha = 0.7) +
    ggplot2::geom_point(data = lit_points,
                        ggplot2::aes(x = year, y = value, group = group, color = source),
                        shape = 9, size = 3.5, stroke = 1) +
    ggplot2::scale_color_manual(values = lit_colors,
                                breaks = levels(droplevels(df_lit$source)),
                                name = NULL,
                                guide = ggplot2::guide_legend(ncol = 3, order = 3))

  finish_fig(p, 'Fig_3.6_report', width = 10, height = 7)
}
