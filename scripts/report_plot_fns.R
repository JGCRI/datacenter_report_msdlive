#'##############################################################################
#
# report_plot_fns.R
#
# The plotting functions behind the report figures. They are deliberately small:
# only the options the 15 figures use are kept.
#
#   plot_by_subsector()    line or stacked-bar chart, with optional facets
#   plot_scenario_range()  range of scenario results per parameter group (one year)
#   add_scenario_range()   the same range boxes added inside a faceted line chart
#   plot_gcam_band()       GCAM scenarios as a min-max band (for literature comparison)
#   plot_diff_map()        maps of values and differences from the baseline
#   plot_dc_water_sectors() water use by sector, data centers highlighted
#
# Contact: Mengqi Zhao
#
#'##############################################################################


#'@=============================================================================
# 1. Line / stacked-bar chart ----
#'@=============================================================================

#' Line or stacked-bar chart by subsector, with optional facets
#'
#' Years are placed at equal spacing (2021, 2025, 2030, ... evenly spread) and
#' labelled with the year.
#'
#' @param df_plot      long table with year, value, subsector, and for line charts
#'                     also scenario and group; facet_row (and facet_col for
#'                     facet_grid) when faceting
#' @param chart_type   'line' (one line per subsector, styled by `group_styles`) or
#'                     'bar' (stacked, fill = subsector)
#' @param facet_type   'facet_wrap' (by facet_row), 'facet_grid' (facet_row x
#'                     facet_col), or NULL for a single panel
#' @param facet_scale  scales argument of the facet ('fixed', 'free_y', ...)
#' @param facet_ncol   number of facet_wrap columns
#' @param group_styles line charts: data.frame with `group` (matched to subsector),
#'                     color, linetype, linewidth, zorder (see scenario_styles())
#' @param pal_color    bar charts: named fill colours by subsector
#' @param stack_order  bar charts: subsector order; the first is the TOP of the stack
#'                     and first in the legend
#' @param color_order  subsectors to put first in the legend, in this order (e.g.,
#'                     the baseline last in its own legend column)
#' @param ylab         y-axis label (character or expression)
#' @param ylim         y-axis limits; NULL for automatic
#' @param legend_ncol  number of legend columns
#' @param theme_add    extra ggplot theme/layers added last
#' @return ggplot object; the x position of each year is stored in column `.x`
#'         of p$data (used by add_scenario_range)
plot_by_subsector <- function(df_plot,
                              chart_type = 'line',
                              facet_type = 'facet_wrap',
                              facet_scale = 'fixed',
                              facet_ncol = 3,
                              group_styles = NULL,
                              pal_color = NULL,
                              stack_order = NULL,
                              color_order = NULL,
                              ylab = NULL,
                              ylim = NULL,
                              legend_ncol = 2,
                              theme_add = NULL) {

  chart_type <- match.arg(chart_type, c('line', 'bar'))

  ## Stack / legend order ----
  # The first factor level is the top of a stack and first in the legend
  if (!is.null(stack_order)) {
    missing <- setdiff(unique(as.character(df_plot$subsector)), stack_order)
    if (length(missing) > 0) stop('stack_order is missing subsectors: ', paste(missing, collapse = ', '))
    df_plot$subsector <- factor(df_plot$subsector, levels = stack_order)
  }
  if (!is.null(color_order)) {
    cur <- if (is.factor(df_plot$subsector)) levels(df_plot$subsector) else unique(as.character(df_plot$subsector))
    df_plot$subsector <- factor(as.character(df_plot$subsector),
                                levels = c(intersect(color_order, cur), setdiff(cur, color_order)))
  }

  ## Line styles per subsector (in legend order) ----
  sty <- NULL
  if (!is.null(group_styles)) {
    gs <- as.data.frame(group_styles)
    keys <- if (is.factor(df_plot$subsector)) {
      intersect(levels(df_plot$subsector), as.character(unique(df_plot$subsector)))
    } else {
      intersect(as.character(gs$group), unique(as.character(df_plot$subsector)))
    }
    missing <- setdiff(unique(as.character(df_plot$subsector)), as.character(gs$group))
    if (length(missing) > 0) stop('group_styles has no row for: ', paste(missing, collapse = ', '))
    idx <- match(keys, as.character(gs$group))
    sty <- data.frame(key = keys, color = gs$color[idx], linetype = gs$linetype[idx],
                      linewidth = gs$linewidth[idx], zorder = gs$zorder[idx])
    df_plot$subsector <- factor(as.character(df_plot$subsector), levels = keys)

    # Lines are drawn in group order: sorting groups by zorder puts the
    # baseline (highest zorder) on top
    if (chart_type == 'line') {
      draw <- factor(as.character(df_plot$subsector), levels = sty$key[order(sty$zorder)])
      df_plot$.grp <- interaction(draw, df_plot$scenario, df_plot$group, lex.order = TRUE, drop = TRUE)
    }
  }

  ## x positions: one equally spaced position per year ----
  years <- sort(unique(df_plot$year))
  to_x  <- function(y) stats::approx(years, seq_along(years), xout = y, rule = 2)$y
  df_plot$.x <- to_x(df_plot$year)

  p <- ggplot2::ggplot(data = df_plot, ggplot2::aes(x = .x, y = value))

  ## Data layer ----
  if (chart_type == 'line') {
    p <- p + ggplot2::geom_line(ggplot2::aes(color = subsector, linetype = subsector,
                                             linewidth = subsector, group = .grp))
  } else {
    bar_width <- 0.9 * min(diff(sort(unique(df_plot$.x))))
    p <- p + ggplot2::geom_col(ggplot2::aes(fill = subsector), position = 'stack',
                               width = bar_width, color = 'black', linewidth = 0.2)
  }

  ## Facets ----
  if (!is.null(facet_type) && facet_type == 'facet_wrap') {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(facet_row), scales = facet_scale, ncol = facet_ncol)
  } else if (!is.null(facet_type) && facet_type == 'facet_grid') {
    p <- p + ggplot2::facet_grid(ggplot2::vars(facet_row), ggplot2::vars(facet_col), scales = facet_scale)
  }

  ## Colour scales ----
  if (!is.null(sty)) {
    vals <- function(col) setNames(sty[[col]], sty$key)
    if (chart_type == 'line') {
      p <- p +
        ggplot2::scale_color_manual(values = vals('color'), breaks = sty$key) +
        ggplot2::scale_linetype_manual(values = vals('linetype'), breaks = sty$key) +
        ggplot2::scale_linewidth_manual(values = vals('linewidth'), breaks = sty$key)
    } else {
      p <- p + ggplot2::scale_fill_manual(values = vals('color'), breaks = sty$key)
    }
  } else if (!is.null(pal_color)) {
    p <- p + ggplot2::scale_fill_manual(values = pal_color)
  }

  ## x axis: every year in single panels, thinned to ~4 labels in facets ----
  x_breaks <- if (is.null(facet_type)) years else years[seq(1, length(years), by = ceiling(length(years) / 4))]

  guide_list <- list(color     = ggplot2::guide_legend(ncol = legend_ncol),
                     fill      = ggplot2::guide_legend(ncol = legend_ncol, order = 1),
                     linewidth = ggplot2::guide_legend(ncol = legend_ncol))
  if (chart_type == 'line') guide_list$linetype <- ggplot2::guide_legend(ncol = legend_ncol)

  p +
    ggplot2::scale_x_continuous(breaks = to_x(x_breaks), labels = x_breaks) +
    ggplot2::labs(x = NULL, y = ylab) +
    (if (!is.null(ylim)) ggplot2::lims(y = ylim)) +
    do.call(ggplot2::guides, guide_list) +
    theme_report() +
    ggplot2::theme(strip.background     = ggplot2::element_blank(),
                   legend.position      = 'bottom',
                   legend.key.size      = ggplot2::unit(1, 'cm'),
                   legend.key.spacing.y = ggplot2::unit(0, 'cm'),
                   legend.key.height    = ggplot2::unit(0.5, 'cm')) +
    theme_add
}


#'@=============================================================================
# 2. Scenario range boxes ----
#'@=============================================================================

#' Low and high end of the darker inner bar of a range box
#'
#' @param v    numeric vector (one value per scenario)
#' @param trim drop the `trim` lowest and highest values, then take the range
#'             (trim = 1 of 6 values = range of the middle 4)
inner_range <- function(v, trim = 1) {
  s <- sort(v)
  if (length(s) > 2 * trim) s <- s[(trim + 1):(length(s) - trim)]
  range(s)
}

#' Range of scenario results for each parameter group in one year
#'
#' Companion of the line chart: the line chart shows every scenario over time,
#' this plot shows the spread of the scenarios of each parameter group in one
#' year. Per group it draws a light bar (lowest to highest scenario), a darker
#' bar (range after dropping the highest and lowest scenario), and a dashed
#' line at the baseline. Use the same `ylim` as the line
#' chart so the two can sit side by side.
#'
#' @param data       table with scenario_label, year, value (one row per
#'                   scenario x year; sum over other dimensions first)
#' @param group      named list: group name -> scenario labels in that group
#'                   (scenario_group)
#' @param ylim       y-axis limits (same as the line chart)
#' @param pal_color  named colours by group name (pal_group)
#' @param year       year summarized
#' @param inner_trim number of lowest/highest scenarios dropped for the dark bar
#' @param ylab       y-axis label; NULL when sharing the axis with a line chart
#' @param theme_add  extra ggplot theme/layers added last
#' @return ggplot object
plot_scenario_range <- function(data, group, ylim = NULL, pal_color = NULL, year = 2050,
                                inner_trim = 1, ylab = NULL, theme_add = NULL) {

  d <- data.frame(scen = as.character(data$scenario_label), year = data$year,
                  value = data$value, stringsAsFactors = FALSE)
  d <- d[d$year == year & is.finite(d$value), ]

  ## Summary per group ----
  df_stat <- do.call(rbind, lapply(names(group), function(g) {
    v <- d$value[d$scen %in% group[[g]]]
    if (length(v) == 0) return(NULL)
    q <- inner_range(v, inner_trim)
    data.frame(group = g, ymin = min(v), ymax = max(v), lo = q[1], hi = q[2],
               med = stats::median(v), stringsAsFactors = FALSE)
  }))
  df_stat$x     <- match(df_stat$group, names(group))
  df_stat$color <- unname(pal_color[df_stat$group])
  df_stat$color[is.na(df_stat$color)] <- 'grey40'
  half <- 0.5 / 2

  # Baseline value (dashed line)
  ref_value <- d$value[d$scen == cfg$label_baseline]

  ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = ref_value[1], linetype = 'dashed', colour = 'grey30', linewidth = 0.5) +
    # light bar = full range
    ggplot2::geom_rect(data = df_stat, alpha = 0.35,
                       ggplot2::aes(xmin = x - half, xmax = x + half, ymin = ymin, ymax = ymax, fill = color)) +
    # dark bar = inner range
    ggplot2::geom_rect(data = df_stat, alpha = 0.75,
                       ggplot2::aes(xmin = x - half, xmax = x + half, ymin = lo, ymax = hi, fill = color)) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(breaks = seq_along(group), labels = names(group),
                                limits = c(0.5, length(group) + 0.5), expand = c(0, 0)) +
    ggplot2::coord_cartesian(ylim = ylim) +
    ggplot2::labs(x = NULL, y = ylab) +
    theme_report() +
    ggplot2::theme(legend.position = 'none') +
    theme_add
}

#' Add scenario range boxes to the right of a (faceted) line chart
#'
#' Use on the output of plot_by_subsector(chart_type = 'line'). In every facet
#' panel, one box per parameter group is drawn after the last year (light bar =
#' full range, dark bar = range without the highest and lowest scenario), a
#' dashed baseline line runs across the boxes, and the x axis gets the group
#' names as extra labels. A box too thin to see (range below `thin_tick` of the
#' panel's y range, e.g. all scenarios of a group give the same value) is marked
#' with a tick at its median.
#'
#' @param p          ggplot from plot_by_subsector (line chart)
#' @param data       the same df_plot given to plot_by_subsector (needs
#'                   scenario_label, year, value, facet_row)
#' @param group      named list: group name -> scenario labels (scenario_group)
#' @param pal_color  named colours by group name (pal_group)
#' @param year       year summarized by the boxes
#' @param inner_trim number of lowest/highest scenarios dropped for the dark bar
#' @param bar_width  box width in x units (1 = one year step)
#' @param gap        space between the last year and the first box
#' @param thin_tick  boxes thinner than this fraction of the panel's y range get a tick
#' @return ggplot
add_scenario_range <- function(p, data, group, pal_color, year = 2050,
                               inner_trim = 1, bar_width = 0.7, gap = 0.5, thin_tick = 0.01) {

  d <- data.frame(facet_row = data$facet_row, scen = as.character(data$scenario_label),
                  year = data$year, value = data$value, stringsAsFactors = FALSE)
  d <- d[d$year == year & is.finite(d$value), ]

  x_last <- max(p$data$.x, na.rm = TRUE)
  pos    <- x_last + gap + seq_along(group)     # box centres
  half   <- bar_width / 2

  ## Summary per facet panel x group ----
  st <- do.call(rbind, lapply(split(d, d['facet_row'], drop = TRUE), function(dd) {
    do.call(rbind, lapply(seq_along(group), function(i) {
      v <- dd$value[dd$scen %in% group[[i]]]
      if (length(v) == 0) return(NULL)
      q <- inner_range(v, inner_trim)
      data.frame(facet_row = dd$facet_row[1], x = pos[i], ymin = min(v), ymax = max(v),
                 lo = q[1], hi = q[2], med = stats::median(v),
                 color = unname(pal_color[names(group)[i]]), stringsAsFactors = FALSE)
    }))
  }))
  rownames(st) <- NULL
  st$color[is.na(st$color)] <- 'grey40'

  ## Baseline value per panel (dashed line over the range section only) ----
  df_ref <- do.call(rbind, lapply(split(d, d['facet_row'], drop = TRUE), function(dd) {
    v <- dd$value[dd$scen == cfg$label_baseline]
    if (length(v) == 0) return(NULL)
    data.frame(facet_row = dd$facet_row[1], yref = v[1], stringsAsFactors = FALSE)
  }))

  ## Boxes too thin to see: mark them with a tick (judged per panel y range) ----
  y_span  <- tapply(data$value, as.character(data$facet_row), function(v) diff(range(v[is.finite(v)])))
  st_thin <- st[(st$ymax - st$ymin) < thin_tick * y_span[as.character(st$facet_row)], ]

  ## Layers (colours via I() so they bypass the plot's colour scales) ----
  if (!is.null(df_ref)) {
    p <- p + ggplot2::geom_segment(data = df_ref, ggplot2::aes(y = yref, yend = yref),
                                   x = (x_last + pos[1] - half) / 2, xend = Inf,
                                   inherit.aes = FALSE, show.legend = FALSE,
                                   linetype = 'dashed', colour = 'grey30', linewidth = 0.5)
  }
  p <- p +
    ggplot2::geom_rect(data = st, inherit.aes = FALSE, show.legend = FALSE, alpha = 0.35,
                       ggplot2::aes(xmin = x - half, xmax = x + half, ymin = ymin, ymax = ymax, fill = I(color))) +
    ggplot2::geom_rect(data = st, inherit.aes = FALSE, show.legend = FALSE, alpha = 0.75,
                       ggplot2::aes(xmin = x - half, xmax = x + half, ymin = lo, ymax = hi, fill = I(color))) +
    ggplot2::geom_vline(xintercept = (x_last + pos[1] - half) / 2,
                        linetype = 'dashed', colour = 'grey60', linewidth = 0.4)
  if (nrow(st_thin) > 0) {
    p <- p + ggplot2::geom_segment(data = st_thin, inherit.aes = FALSE, show.legend = FALSE, linewidth = 1.2,
                                   ggplot2::aes(x = x - half, xend = x + half, y = med, yend = med, colour = I(color)))
  }

  ## x axis: year labels, then the group names under the boxes ----
  yrs <- p$data[!duplicated(p$data$.x), c('year', '.x')]
  yrs <- yrs[order(yrs$.x), ]
  yrs_lab <- yrs[seq(1, nrow(yrs), by = ceiling(nrow(yrs) / 4)), ]
  # (replaces the year axis of the line chart; the "scale already present" message is expected)
  suppressMessages(
    p + ggplot2::scale_x_continuous(breaks = c(yrs_lab$.x, pos),
                                    labels = c(yrs_lab$year, names(group)))
  )
}


#'@=============================================================================
# 3. GCAM sensitivities vs. literature ----
#'@=============================================================================

#' GCAM scenarios as a min-max band, with the baseline as a line
#'
#' Base for the literature comparison figures: all GCAM scenarios are drawn as
#' thin grey lines on top of a shaded min-max band, and the baseline is drawn as
#' a thicker black line. Literature lines are added on top by the caller.
#'
#' @param data          table with year, value, group (= scenario label; a factor
#'                      whose levels give the legend order)
#' @param group_styles  data.frame with group, linetype, linewidth (see scenario_styles())
#' @param ylim          y-axis limits
#' @param ylab          y-axis label
#' @param grey_linewidth line width of the grey scenario lines
#' @param ribbon_fill, ribbon_alpha  colour and transparency of the band
#' @param grey_color    colour of the grey scenario lines
#' @param base_label    legend text of the baseline
#' @param grey_label    legend text of the grey lines
#' @return ggplot object
plot_gcam_band <- function(data, group_styles, ylim, ylab,
                           grey_linewidth = 0.4,
                           ribbon_fill = '#4C78A8', ribbon_alpha = 0.25,
                           grey_color = '#9eafc0',
                           base_label = 'GCAM Base',
                           grey_label = 'GCAM Sensitivities') {

  data <- data %>% dplyr::mutate(group = as.character(group))
  base_group <- cfg$label_baseline
  base_style <- group_styles[group_styles$group == base_group, ]

  # Min-max band over all scenarios (exact where lines cross)
  df_ribbon <- data %>%
    dplyr::transmute(x = year, y = value, grp = group) %>%
    envelope_exact()

  df_grey <- data %>% dplyr::filter(group != base_group) %>% dplyr::mutate(key = grey_label)
  df_base <- data %>% dplyr::filter(group == base_group)  %>% dplyr::mutate(key = base_label)

  # All three scales share the same breaks and guide, so they merge into one legend
  keys    <- c(base_label, grey_label)
  guide   <- ggplot2::guide_legend(ncol = 1, order = 2)

  ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = df_ribbon, ggplot2::aes(x = x, ymin = ymin, ymax = ymax),
                         fill = ribbon_fill, alpha = ribbon_alpha) +
    ggplot2::geom_line(data = df_grey,
                       ggplot2::aes(x = year, y = value, group = group,
                                    color = key, linetype = key, linewidth = key)) +
    ggplot2::geom_line(data = df_base,
                       ggplot2::aes(x = year, y = value, group = group,
                                    color = key, linetype = key, linewidth = key)) +
    ggplot2::scale_color_manual(values = setNames(c(base_style$color, grey_color), keys),
                                breaks = keys, name = NULL, guide = guide) +
    ggplot2::scale_linetype_manual(values = setNames(c(base_style$linetype, 'solid'), keys),
                                   breaks = keys, name = NULL, guide = guide) +
    ggplot2::scale_linewidth_manual(values = setNames(c(base_style$linewidth, grey_linewidth), keys),
                                    breaks = keys, name = NULL, guide = guide) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(n = 6)) +
    ggplot2::coord_cartesian(ylim = ylim) +
    ggplot2::labs(x = NULL, y = ylab) +
    theme_report()
}


#'@=============================================================================
# 4. Maps ----
#'@=============================================================================

#' Single map, map grid, or both: values and differences from the baseline
#'
#' Plots the `value` column of an sf table as given (use calc_scenario_diff()
#' first to turn non-baseline scenarios into differences). Layout: one row per
#' scenario, one column per year, scenario names on the left, one colour legend
#' under each kind of map (values / differences).
#'
#' Scenarios equal to `ref_scenario` use a sequential palette (values); all other
#' scenarios use a diverging palette with white at 0 (differences) and share one
#' legend. With ref_scenario = NULL every scenario is shown as plain values on one
#' shared scale.
#'
#' @param sf_plot        sf table with region, year, scenario_label, value, geometry
#' @param type           'single' (one map: single_year x single_scenario), 'grid'
#'                       (grid_years x grid_scenarios), or 'combined' (single map
#'                       above the grid)
#' @param ref_scenario   scenario shown as values; the rest as differences from it.
#'                       NULL = all scenarios shown as values
#' @param single_year, single_scenario  the single map
#' @param grid_years     years (columns) of the grid
#' @param grid_scenarios scenarios (rows) of the grid, in order
#' @param value_breaks   breaks of the value maps (bins between consecutive breaks)
#' @param diff_breaks    breaks of the difference maps; must include 0
#' @param pal_value_fun  function(n) returning n colours (low -> high) for values
#' @param legend_value, legend_diff  legend titles (character or expression)
#' @param legend_bar_length colour bar length in cm
#' @param legend_single  FALSE hides the legend of the single map (when the grid
#'                       below already shows the same scale)
#' @param single_shift   'combined' only: shift the single map right (+) or left (-) by
#'                       this many cm, to line it up with the grid
#' @param heights        'combined' only: relative heights of the single map and grid
#' @return ggplot / patchwork object
plot_diff_map <- function(sf_plot,
                          type = 'combined',
                          ref_scenario = cfg$label_baseline,
                          single_year = NULL,
                          single_scenario = ref_scenario,
                          grid_years = NULL,
                          grid_scenarios = NULL,
                          value_breaks,
                          diff_breaks = NULL,
                          pal_value_fun = function(n) rev(grDevices::hcl.colors(n, 'YlGnBu')),
                          legend_value = 'Value',
                          legend_diff = 'Difference',
                          legend_bar_length = 6,
                          legend_single = TRUE,
                          single_shift = 0,
                          heights = c(1.3, 2)) {

  type <- match.arg(type, c('single', 'grid', 'combined'))
  border_color <- 'black'; border_width <- 0.3; na_fill <- 'grey90'

  ## Projection: CONUS Albers for the U.S., Eckert IV for world maps ----
  bb <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(sf_plot)), 4326))
  is_global <- (bb[['xmax']] - bb[['xmin']]) > 90
  crs <- if (is_global) '+proj=eck4 +lon_0=0 +datum=WGS84' else '+proj=aea +lat_0=23 +lon_0=-96 +lat_1=29.5 +lat_2=45.5 +x_0=0 +y_0=0 +datum=WGS84 +units=m'  # = EPSG:5070 without needing datum-shift grid files
  sf_plot <- sf::st_transform(sf_plot, crs)
  sf_plot$.scen <- as.character(sf_plot$scenario_label)

  # Ocean background for world maps: outline of the whole earth
  globe_layer <- NULL
  if (is_global) {
    lon <- seq(-180, 180, by = 1); lat <- seq(-90, 90, by = 1)
    ring <- rbind(cbind(lon, -90), cbind(180, lat), cbind(rev(lon), 90), cbind(-180, rev(lat)))
    globe <- sf::st_sfc(sf::st_polygon(list(ring)), crs = 4326) %>% sf::st_transform(crs)
    globe_layer <- ggplot2::geom_sf(data = globe, fill = '#d2f1f7', colour = 'grey60',
                                    linewidth = 0.3, inherit.aes = FALSE)
  }

  # Value maps use the sequential palette; the rest are differences
  is_value <- function(sc) is.null(ref_scenario) || sc == ref_scenario
  scen_title <- function(sc) if (is_value(sc)) sc else paste0(sc, ' \u2212 ', ref_scenario)

  ## Colour scale (binned legend) ----
  # One colour per bin, pinned at the bin midpoints; end colours repeated at 0 and 1
  legend_theme <- function(pos) {
    bar_style <- ggplot2::theme(legend.frame = ggplot2::element_rect(colour = 'gray50'),
                                legend.ticks = ggplot2::element_line(colour = 'gray50', linewidth = 0.5))
    bar_style + if (pos == 'bottom') {
      ggplot2::theme(legend.title.position = 'top',
                     legend.key.width  = grid::unit(legend_bar_length, 'cm'),
                     legend.key.height = grid::unit(0.35, 'cm'))
    } else {
      ggplot2::theme(legend.title.position = 'top',
                     legend.key.height = grid::unit(legend_bar_length * 0.8, 'cm'),
                     legend.key.width  = grid::unit(0.35, 'cm'))
    }
  }

  fill_scale <- function(sc, show = TRUE) {
    is_val <- is_value(sc)
    breaks <- if (is_val) value_breaks else diff_breaks
    colors <- if (is_val) pal_value_fun(length(breaks) - 1) else make_diverging_white(breaks)
    mids   <- (utils::head(breaks, -1) + utils::tail(breaks, -1)) / 2
    pal_values <- c(0, scales::rescale(mids, from = range(breaks)), 1)
    colors     <- c(colors[1], colors, colors[length(colors)])
    ggplot2::scale_fill_stepsn(colours = colors, values = pal_values,
                               breaks = breaks, limits = range(breaks),
                               oob = scales::squish, na.value = na_fill,
                               name = if (is_val) legend_value else legend_diff,
                               guide = if (show) ggplot2::guide_coloursteps(show.limits = TRUE, even.steps = TRUE,
                                                                            theme = legend_theme('bottom')) else 'none')
  }

  map_theme <- ggplot2::theme_void(base_size = 13) +
    ggplot2::theme(plot.title   = ggplot2::element_text(hjust = 0.5, face = 'bold', size = 13),
                   legend.title = ggplot2::element_text(size = 11, hjust = 0.5),
                   legend.text  = ggplot2::element_text(size = 10, margin = ggplot2::margin(t = 3, l = 3)),
                   legend.box   = 'vertical',
                   strip.text   = ggplot2::element_text(face = 'bold', size = 12, margin = ggplot2::margin(3, 3, 3, 3)),
                   plot.background = ggplot2::element_rect(fill = 'transparent', color = NA))

  ## Single map ----
  map_single <- function(yr, sc) {
    d <- sf_plot[sf_plot$year == yr & sf_plot$.scen == sc, ]
    if (nrow(d) == 0) stop('No data for year ', yr, ' and scenario "', sc, '".')
    ggplot2::ggplot(d) +
      globe_layer +
      ggplot2::geom_sf(ggplot2::aes(fill = value), color = border_color, linewidth = border_width) +
      fill_scale(sc) +
      ggplot2::labs(title = paste0(scen_title(sc), ', ', yr)) +
      map_theme +
      ggplot2::theme(legend.position = if (legend_single) 'bottom' else 'none')
  }

  ## Grid: one row of maps per scenario, one map per year ----
  map_grid <- function() {
    wrap_label <- function(x) vapply(x, function(l) paste(strwrap(l, width = 20), collapse = '\n'),
                                     character(1), USE.NAMES = FALSE)

    # The difference rows share one set of breaks, so one legend (under the last
    # difference row) is enough; value rows keep their own legend
    diff_idx <- if (is.null(ref_scenario)) seq_along(grid_scenarios) else which(grid_scenarios != ref_scenario)
    shared   <- length(diff_idx) > 1
    show_legend <- function(i) if (!shared || !(i %in% diff_idx)) TRUE else i == max(diff_idx)

    plots <- lapply(seq_along(grid_scenarios), function(i) {
      sc <- grid_scenarios[i]
      d  <- sf_plot[sf_plot$year %in% grid_years & sf_plot$.scen == sc, ]
      if (nrow(d) == 0) stop('No data for scenario "', sc, '" in grid_years.')
      d$year   <- factor(d$year, levels = grid_years)
      d$.title <- scen_title(sc)

      p <- ggplot2::ggplot(d) +
        globe_layer +
        ggplot2::geom_sf(ggplot2::aes(fill = value), color = border_color, linewidth = border_width) +
        fill_scale(sc, show = show_legend(i)) +
        map_theme +
        # legend centred under the row
        ggplot2::theme(legend.position = 'bottom',
                       legend.justification.bottom = 'center',
                       legend.margin     = ggplot2::margin(0, 0, 0, 0),
                       legend.box.margin = ggplot2::margin(2, 0, 0, 0)) +
        ggplot2::theme(plot.margin = ggplot2::margin(t = 4, r = 4, b = 12, l = 4)) +
        # scenario name as a vertical strip left of the row; years above the first row only
        ggplot2::facet_grid(rows = ggplot2::vars(.title), cols = ggplot2::vars(year), switch = 'y',
                            labeller = ggplot2::labeller(.title = wrap_label)) +
        ggplot2::theme(strip.text.y.left = ggplot2::element_text(angle = 90, face = 'bold', size = 12),
                       strip.placement = 'outside',
                       strip.clip = 'off')
      if (i > 1) p <- p + ggplot2::theme(strip.text.x = ggplot2::element_blank())
      p
    })
    patchwork::wrap_plots(plots, ncol = 1)
  }

  ## Assemble ----
  switch(type,
    single = map_single(single_year, single_scenario),
    grid   = map_grid(),
    combined = {
      p_single <- map_single(single_year, single_scenario)
      # A margin of 2 * shift on one side moves the panel centre by `shift` cm
      if (single_shift != 0) {
        p_single <- p_single + ggplot2::theme(
          plot.margin = ggplot2::margin(l = 2 * max(single_shift, 0), r = 2 * max(-single_shift, 0), unit = 'cm'))
      }
      patchwork::wrap_elements(full = p_single) /
        patchwork::wrap_elements(full = map_grid()) +
        patchwork::plot_layout(heights = heights)
    })
}


#'@=============================================================================
# 5. Water use by sector ----
#'@=============================================================================

#' Water use of data centers vs. all sectors, for one region
#'
#' Two panels: (a) data center direct + indirect water (stacked bars, with the
#' direct share on top of each bar); (b) total water use of all sectors, with
#' data centers shown separately from industry and electricity.
#'
#' @param dat     report_data list (uses dat$water_sector_dc)
#' @param region  'USA' (sum of all states) or a state code such as 'VA'
#' @return ggplot object
plot_dc_water_sectors <- function(dat, region = 'U.S.') {

  plot_region <- if (region == 'U.S.') gcam_state else region
  order_sector <- c('irrigation', 'electricity', 'industry', 'livestock', 'mining', 'municipal',
                    'dc_direct', 'dc_indirect')
  panel_levels <- c('Data Centers', 'All Sectors')

  ## Data: panel (a) = data center sectors only, panel (b) = all sectors ----
  df_all <- dat$water_sector_dc %>%
    dplyr::filter(type == cfg$water_type, scenario == cfg$scen_ref,
                  year >= cfg$start_year, year <= cfg$end_year, region %in% plot_region)

  df_combined <- dplyr::bind_rows(
    df_all %>% dplyr::filter(sector %in% c('dc_direct', 'dc_indirect')) %>% dplyr::mutate(facet_row = panel_levels[1]),
    df_all %>% dplyr::mutate(facet_row = panel_levels[2])
  ) %>%
    dplyr::mutate(facet_row = factor(facet_row, levels = panel_levels),
                  facet_col = tools::toTitleCase(as.character(type))) %>%
    dplyr::group_by(scenario, sector, subsector, facet_row, facet_col, year) %>%
    dplyr::summarise(value = sum(value, na.rm = TRUE), .groups = 'drop')

  # Direct share of data center water, printed on top of the bars of panel (a)
  years_plotted <- sort(unique(df_combined$year))
  df_label <- df_combined %>%
    dplyr::filter(facet_row == panel_levels[1]) %>%
    dplyr::group_by(facet_row, facet_col, year) %>%
    dplyr::summarise(y = sum(value, na.rm = TRUE),
                     share = sum(value[sector == 'dc_direct'], na.rm = TRUE) / y,
                     .groups = 'drop') %>%
    dplyr::mutate(label = scales::percent(share, accuracy = 1),
                  x = match(year, years_plotted))

  # Panel titles placed above each panel
  df_title <- tidyr::expand_grid(facet_row = factor(panel_levels, levels = panel_levels),
                                 facet_col = tools::toTitleCase(cfg$water_type)) %>%
    dplyr::mutate(label = c(paste0('(a) Data Center Water ', cfg$water_label, ', ', region),
                            paste0('(b) Total Water ', cfg$water_label, ' by Sector', ', ', region)))

  ## Colours ----
  pal_dc    <- c(dc_direct = '#f28482', dc_indirect = '#f5cac3')
  pal_water <- c(irrigation = '#84a59d', electricity = '#f6bd60', industry = '#f7ede2',
                 livestock = '#fab4f6', mining = '#babfd1', municipal = '#607196')

  ## Plot ----
  p <- plot_by_subsector(df_plot = df_combined,
                         chart_type = 'bar',
                         facet_type = 'facet_wrap',
                         facet_scale = 'free_y',
                         ylab = bquote('Water ' * .(cfg$water_label) * ' (' * km^3 * '/year)'),
                         pal_color = c(pal_dc, pal_water),
                         legend_ncol = 5,
                         stack_order = order_sector)

  # (the final fill scale replaces the one from plot_by_subsector: message expected)
  suppressMessages(p +
    ggplot2::geom_text(data = df_label, ggplot2::aes(x = x, y = y, label = label),
                       vjust = -0.4, size = 3.5, inherit.aes = FALSE) +
    # panel titles just above each panel, left-aligned to the panel edge
    ggplot2::geom_text(data = df_title, ggplot2::aes(x = -Inf, y = Inf, label = label),
                       hjust = 0, vjust = -0.6, size = 4.5, inherit.aes = FALSE) +
    ggplot2::coord_cartesian(clip = 'off') +
    # headroom so the labels do not clip
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::scale_fill_manual(values = c(pal_dc, pal_water),
                          breaks = order_sector,
                          labels = c('irrigation' = 'Irrigation',
                                      'electricity' = 'Electricity',
                                      'industry' = 'Industry',
                                      'livestock' = 'Livestock',
                                      'mining' = 'Mining',
                                      'municipal' = 'Municipal',
                                      'dc_direct' = 'DC Direct', 
                                      'dc_indirect' = 'DC Indirect')) +
    ggplot2::theme(panel.border = ggplot2::element_rect(color = 'grey50', fill = NA, linewidth = 0.5),
                   panel.spacing = grid::unit(2.5, 'lines'),
                   plot.margin   = ggplot2::margin(t = 25, r = 10, b = 10, l = 10),
                   strip.background = ggplot2::element_blank(),
                   strip.text       = ggplot2::element_blank()))
}
