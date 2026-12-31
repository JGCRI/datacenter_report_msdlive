#'##############################################################################
#
# report_helpers.R
#
# Small shared utilities used by the data, scenario and figure scripts:
#   1. Constants and mappings (states, report regions, palettes)
#   2. Table helpers (read GCAM output, add scenario info, differences, names)
#   3. Plot styling (report theme, colour palettes, min/max envelope)
#   4. Figure output (finish_fig / save_fig / show_fig)
#
# Contact: Mengqi Zhao
#
#'##############################################################################


#'@=============================================================================
# 1. Constants and mappings ----
#'@=============================================================================

# 51 state codes (50 states + DC; Puerto Rico excluded)
# US state maps (sf), saved once from the rmap package so rmap need not be installed
us_maps <- readRDS(file.path(report_dir, 'extdata', 'rmap_us_maps.rds'))

gcam_state <- us_maps$mapUS52 %>%
  sf::st_drop_geometry() %>%
  dplyr::pull(subRegion) %>%
  setdiff('PR') %>%
  sort()

# Report regions (GCAM's 32 regions are grouped into these six) and their order
region_order <- c('USA', 'China', 'EU', 'India', 'ROW-Low', 'ROW-High')

# GCAM regions grouped into the two "rest of world" classes (low / high
# data center service demand per capita); everything else not listed in
# USA / China / India / EU falls into 'ROW'
.row_low  <- c('Africa_Eastern', 'Africa_Southern', 'Pakistan', 'Africa_Western', 'South Asia',
               'Ukraine', 'Africa_Northern', 'Indonesia', 'Southeast Asia', 'Central Asia',
               'Central America and Caribbean', 'South Africa', 'Colombia')
.row_high <- c('South America_Southern', 'Brazil', 'South America_Northern', 'Mexico',
               'Middle East', 'Russia', 'Europe_Non_EU', 'Argentina', 'Taiwan', 'South Korea',
               'Japan', 'Canada', 'Australia_NZ', 'European Free Trade Association')

# Colours of the report regions
pal_region <- c('USA'      = '#3d405b',
                'China'    = '#e07a5f',
                'EU'       = '#81b29a',
                'India'    = '#f2cc8f',
                'ROW-Low'  = '#f4f1de',
                'ROW-High' = '#e3cbbe')


#'@=============================================================================
# 2. Table helpers ----
#'@=============================================================================

#' Read all scenario files of one GCAM query folder
#'
#' Each file is named scenario_<id>.csv; the id becomes the `scenario` column.
#'
#' @param data_dir folder with the scenario_<id>.csv files
#' @return data.table of all scenarios stacked, with an integer `scenario` column
read_scenario_dir <- function(data_dir) {
  files <- list.files(data_dir, pattern = 'scenario', full.names = TRUE)
  if (length(files) == 0) stop('No scenario files found in ', data_dir)
  out <- lapply(files, function(f) {
    d <- data.table::fread(f)
    d[['scenario']] <- NULL   # the file has its own 'scenario_<id>' text column; replace it
    d[['scenario']] <- as.integer(strsplit(basename(f), '\\_|\\.')[[1]][2])
    d
  })
  data.table::rbindlist(out)
}

#' Group GCAM regions into the six report regions
#'
#' @param data table with a `region` column
#' @return data with `region` replaced by USA, China, India, EU, ROW-Low,
#'         ROW-High (or ROW for any region not listed)
update_region_report <- function(data) {
  data %>%
    dplyr::mutate(region = dplyr::case_when(
      region %in% c('USA', 'China', 'India') ~ region,
      region %in% c('EU-12', 'EU-15') ~ 'EU',
      region %in% .row_low  ~ 'ROW-Low',
      region %in% .row_high ~ 'ROW-High',
      TRUE ~ 'ROW'))
}

#' Join scenario labels onto a table with a `scenario` column
#'
#' @param data   table with a `scenario` column
#' @param cols   columns of the scenario lookup to add
#' @param lookup scenario lookup table (see report_scenarios.R)
add_scenario_info <- function(data,
                              cols = c('scenario_label', 'is_baseline', 'param_label', 'value_label'),
                              lookup = scenario_lookup) {
  data %>%
    dplyr::left_join(lookup %>% dplyr::select(scenario, dplyr::all_of(cols)), by = 'scenario')
}

#' Difference of every scenario from the baseline scenario
#'
#' Rows are matched to the baseline on all other columns (e.g., region, year).
#' In the output the baseline rows keep their own values, while every other
#' scenario's `value` is replaced by (value - baseline value). This lets a map
#' show Base as values and the other scenarios as differences.
#'
#' @param data         table with scenario_label, value and key columns
#' @param ref_scenario scenario_label of the baseline (e.g., 'Base')
#' @param ref_missing  baseline value assumed where a key is missing from the
#'                     baseline (e.g., 0 for a state with no data centers)
#' @return data with added columns value_ref, value_diff, is_ref, value_orig
calc_scenario_diff <- function(data, ref_scenario, ref_missing = 0) {

  data <- dplyr::as_tibble(data)
  by <- setdiff(names(data), c('scenario', 'scenario_label', 'value'))

  ref <- data %>%
    dplyr::filter(as.character(scenario_label) == ref_scenario) %>%
    dplyr::select(dplyr::all_of(by), value_ref = value)
  if (nrow(ref) == 0) stop('Reference scenario "', ref_scenario, '" not found.')

  data %>%
    dplyr::left_join(ref, by = by) %>%
    dplyr::mutate(value_ref  = dplyr::coalesce(value_ref, ref_missing),
                  is_ref     = as.character(scenario_label) == ref_scenario,
                  value_diff = value - value_ref,
                  value_orig = value,
                  value      = ifelse(is_ref, value, value_diff))
}

#' Rename data center service names to report labels
#'
#' @param data table with a `sector` column; becomes an ordered factor
update_service_name <- function(data) {
  data %>%
    dplyr::mutate(
      sector = dplyr::case_when(
        sector == 'traditional data center' ~ 'Traditional',
        sector == 'hyperscale-ai-inference data center' ~ 'Hyperscale-AI Inferencing',
        sector == 'hyperscale-ai-training data center' ~ 'Hyperscale-AI Training',
        sector == 'hyperscale-other data center' ~ 'Hyperscale-Other',
        sector == 'crypto-mining data center' ~ 'Crypto-Mining',
        TRUE ~ sector),
      sector = factor(sector, levels = c('Traditional', 'Hyperscale-AI Inferencing',
                                         'Hyperscale-AI Training', 'Hyperscale-Other',
                                         'Crypto-Mining')))
}


#'@=============================================================================
# 3. Plot styling ----
#'@=============================================================================

#' Report ggplot theme
#'
#' @param base_size base font size in points
theme_report <- function(base_size = 14) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      plot.title        = ggplot2::element_text(face = 'bold'),
      axis.text         = ggplot2::element_text(size = ggplot2::rel(0.9), color = 'grey20'),
      axis.title        = ggplot2::element_text(size = ggplot2::rel(1)),
      legend.text       = ggplot2::element_text(size = ggplot2::rel(0.85)),
      legend.position   = 'bottom',
      legend.title      = ggplot2::element_blank(),
      legend.key.width  = grid::unit(1.2, 'cm'),
      legend.key.height = grid::unit(0.45, 'cm'),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = 'grey85'),
      panel.border       = ggplot2::element_blank(),
      axis.ticks         = ggplot2::element_line(color = 'grey85'),
      axis.ticks.x       = ggplot2::element_blank()
    )
}

#' One colour per map bin, with white for the bins next to zero
#'
#' @param breaks    numeric bin breaks; must contain 0
#' @param neg_color colour of the most negative bin
#' @param pos_color colour of the most positive bin
#' @param mid_color colour at zero
#' @return character vector of length(breaks) - 1 colours
make_diverging_white <- function(breaks,
                                 neg_color = '#B2182B',
                                 pos_color = '#2166AC',
                                 mid_color = '#FFFFFF') {
  zero_idx <- which(breaks == 0)
  if (length(zero_idx) == 0) stop('breaks must contain 0 for a diverging-white palette.')
  n_neg <- zero_idx - 1
  n_pos <- length(breaks) - zero_idx
  c(grDevices::colorRampPalette(c(neg_color, mid_color))(n_neg),
    grDevices::colorRampPalette(c(mid_color, pos_color))(n_pos))
}

#' Exact min/max envelope of several lines
#'
#' Computing min/max only at the observed x values would cut straight across an
#' interval where two lines cross between time steps. Here the crossing x of
#' every pair of lines is added as an extra grid point, so the ribbon edges
#' follow the boundary lines exactly.
#'
#' @param df table with columns x, y, grp (one line per grp)
#' @return data.frame with x, ymin, ymax
envelope_exact <- function(df) {
  df <- df[!is.na(df$x) & !is.na(df$y), ]
  grps <- split(df, df$grp)
  grps <- lapply(grps, function(d) { d <- d[order(d$x), ]; d[!duplicated(d$x), ] })
  xs <- sort(unique(df$x))
  # values of every group on a grid (NA outside its own range)
  interp <- function(d, at) {
    if (nrow(d) == 1) return(ifelse(at == d$x, d$y, NA_real_))
    stats::approx(d$x, d$y, xout = at, rule = 1)$y
  }
  m <- sapply(grps, interp, at = xs)
  if (!is.matrix(m)) m <- matrix(m, nrow = length(xs))
  extra <- numeric(0)
  if (length(xs) > 1 && ncol(m) > 1) {
    for (i in seq_len(length(xs) - 1)) {
      a <- m[i, ]; b <- m[i + 1, ]
      ok <- which(!is.na(a) & !is.na(b))
      if (length(ok) < 2) next
      pr <- utils::combn(ok, 2)
      d0 <- a[pr[1, ]] - a[pr[2, ]]
      d1 <- b[pr[1, ]] - b[pr[2, ]]
      cross <- which(d0 * d1 < 0)   # strict sign change inside the interval
      if (length(cross) > 0) {
        t <- d0[cross] / (d0[cross] - d1[cross])
        extra <- c(extra, xs[i] + t * (xs[i + 1] - xs[i]))
      }
    }
  }
  grid <- sort(unique(c(xs, extra)))
  mm <- sapply(grps, interp, at = grid)
  if (!is.matrix(mm)) mm <- matrix(mm, nrow = length(grid))
  data.frame(x    = grid,
             ymin = apply(mm, 1, function(r) if (all(is.na(r))) NA_real_ else min(r, na.rm = TRUE)),
             ymax = apply(mm, 1, function(r) if (all(is.na(r))) NA_real_ else max(r, na.rm = TRUE)))
}


#'@=============================================================================
# 4. Figure output ----
#'@=============================================================================
# Every fig_3_N() function returns a ggplot carrying a small "fig_spec"
# (file name, width, height in inches). show_fig() displays it in the notebook;
# save_fig() writes the full-resolution PNG used in the report.

#' Attach the output specification to a figure
#'
#' @param p      ggplot / patchwork object
#' @param name   file name without extension (e.g., 'Fig_3.1_report')
#' @param width, height size in inches of the report figure
finish_fig <- function(p, name, width, height) {
  attr(p, 'fig_spec') <- list(name = name, width = width, height = height)
  p
}

#' Save a figure as PNG (ragg device)
#'
#' @param p    figure returned by a fig_3_N() function
#' @param dpi  resolution (default: report resolution cfg$dpi_save)
#' @param file output file; default <cfg$figure_dir>/<fig name>.png
#' @return the file path (invisibly)
# PNG device: ragg if installed (nicer text), otherwise ggplot2's default
png_device <- if (requireNamespace('ragg', quietly = TRUE)) ragg::agg_png else 'png'

save_fig <- function(p, dpi = cfg$dpi_save, file = NULL) {
  spec <- attr(p, 'fig_spec')
  if (is.null(spec)) stop('p has no fig_spec; use a figure from fig_3_N().')
  if (is.null(file)) file <- file.path(cfg$figure_dir, paste0(spec$name, '.png'))
  ggplot2::ggsave(file, p, width = spec$width, height = spec$height, units = 'in',
                  dpi = dpi, device = png_device)
  message('Saved: ', file)
  invisible(file)
}

#' Show a figure in the notebook
#'
#' Renders the figure at report size but a lower resolution (cfg$dpi_preview),
#' so the notebook stays light while text sizes and proportions match the report.
#' Outside a notebook it simply prints the plot.
#'
#' @param p   figure returned by a fig_3_N() function
#' @param dpi preview resolution
show_fig <- function(p, dpi = cfg$dpi_preview) {
  spec <- attr(p, 'fig_spec')
  in_jupyter <- isTRUE(getOption('jupyter.in_kernel')) && requireNamespace('IRdisplay', quietly = TRUE)
  if (is.null(spec) || !in_jupyter) return(print(p))
  tmp <- tempfile(fileext = '.png')
  ggplot2::ggsave(tmp, p, width = spec$width, height = spec$height, units = 'in',
                  dpi = dpi, device = png_device)
  # fall back to a normal print if the notebook display is not available
  tryCatch(IRdisplay::display_png(file = tmp), error = function(e) print(p))
  invisible(unlink(tmp))
}
