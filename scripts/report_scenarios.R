#'##############################################################################
#
# report_scenarios.R
#
# Scenario design of the GCAM-USA data center report.
#
# The 21 scenarios follow a one-at-a-time design: scenario 1 sets every
# parameter at its default (the "Base" scenario) and each other scenario changes
# ONE parameter to a low or high value. This script builds:
#   scenario_lookup  one row per scenario: label, which parameter deviates, and
#                    plotting style (colour by parameter, linetype by 1st/2nd deviant)
#   scenario_group   the three parameter groups (Service, Siting, Technology)
#                    shown as range boxes next to the line charts
#   pal_group        colours of those three groups
# and the helper scenario_styles() that converts the lookup into line styles.
#
# Contact: Mengqi Zhao
#
#'##############################################################################


#'@=============================================================================
# 1. Parameter labels and colours ----
#'@=============================================================================

# Display names of the parameters (keyed by column name in the scenario table)
# and of their non-default values
param_overrides <- list(
  start_year    = list(label = 'Hist intens'),
  converge_year = list(label = 'Fut intens'),
  diffusion     = list(label = 'Adopt rate',
                       value_labels = c(const = '2024', predict = '2024', predict_1.5 = '1.5')),
  price_elas    = list(label = 'Price elast'),
  Trade_Shrwt   = list(label = 'Inv capac',
                       value_labels = c(gdp = 'GDP', gdppc = 'GDP per capita', const = '2025')),
  Region_Shrwt  = list(label = 'Dom pref',
                       value_labels = c(domestic_market = 'no trade', const = '2025')),
  State_Shrwt   = list(label = 'State suit',
                       value_labels = c(usgs = 'USGS', cerf = 'CERF', const = '2025')),
  Compute_Eff   = list(label = 'Compute', value_labels = c(high = 'faster', low = 'slower')),
  PUE           = list(label = 'PUE',     value_labels = c(high = 'faster', low = 'slower')),
  WUE           = list(label = 'WUE',     value_labels = c(high = 'faster', low = 'slower')),
  Cooling_Cost  = list(label = 'Cooling cost'),
  IT_Cost       = list(label = 'IT cost')
)

# One colour per parameter; the order also sets the plotting order of scenarios
param_colors <- c(
  start_year    = '#EB6534',
  converge_year = '#f4a261',
  diffusion     = '#cfb850',
  price_elas    = '#eaec66',
  State_Shrwt   = '#47549c',
  Trade_Shrwt   = '#5BC0EB',
  Region_Shrwt  = '#ACBEA3',
  Compute_Eff   = '#c22480',
  PUE           = '#fa72cd',
  WUE           = '#e0979b'
)

# Linetype by deviant order: first deviant dashed, second solid, ...
color_baseline <- 'black'
color_multiple <- 'grey50'
lty_deviant <- c(baseline = 'solid', first = 'dashed', second = 'solid',
                 third = 'dotted', fourth = 'dotdash', multiple = 'longdash')


#'@=============================================================================
# 2. Build the scenario lookup ----
#'@=============================================================================

#' Build the scenario lookup table
#'
#' Reads the scenario design CSVs, detects which parameters vary, finds each
#' parameter's default (most common value), and labels every scenario by the
#' parameter(s) it changes, e.g. "WUE_faster" or "State suit_USGS".
#'
#' @param cfg configuration list from report_setup.R
#' @return tibble with one row per scenario (scenario, scenario_label,
#'         is_baseline, param_label, value_label, color, linetype, ...)
build_scenario_lookup <- function(cfg) {

  label_baseline <- cfg$label_baseline

  ## Read the design (all as character so values compare consistently) ----
  scenario_raw <- data.table::fread(cfg$paths$scenario_lookup, colClasses = 'character') %>%
    dplyr::as_tibble()

  service_lookup <- data.table::fread(cfg$paths$service_lookup, colClasses = 'character') %>%
    dplyr::as_tibble() %>%
    dplyr::rename(Service = scenario_id, converge_year = trad_elas_year)

  # The Service column (SD1, SD2, ...) is expanded into its service demand
  # parameters, so each scenario is labelled by the parameter it actually changes
  scenario_wide <- scenario_raw %>%
    dplyr::left_join(service_lookup, by = 'Service') %>%
    dplyr::relocate(dplyr::all_of(setdiff(names(service_lookup), 'Service')), .after = Service) %>%
    dplyr::mutate(scenario = as.integer(scenario_id)) %>%
    dplyr::select(-scenario_id) %>%
    dplyr::relocate(scenario) %>%
    dplyr::arrange(scenario)

  ## Detect the varying parameters ----
  param_cols <- setdiff(names(scenario_wide), c('scenario', 'Service'))
  params <- param_cols[vapply(param_cols, function(p) dplyr::n_distinct(scenario_wide[[p]]) > 1, logical(1))]
  params <- params[!duplicated(as.list(scenario_wide[params]))]   # drop identical columns

  missing_color <- setdiff(params, names(param_colors))
  if (length(missing_color) > 0) stop('Add a color to param_colors for: ', paste(missing_color, collapse = ', '))

  # Default (middle) value of a parameter = its most common value
  mode_value <- function(x) {
    tab <- table(x)
    top <- names(tab)[tab == max(tab)]
    if (length(top) > 1) NA_character_ else top
  }

  param_report <- setNames(lapply(params, function(p) {
    vals <- scenario_wide[[p]]
    ov   <- as.list(param_overrides[[p]])
    default <- if (!is.null(ov$default)) ov$default else mode_value(vals)
    if (is.na(default)) stop('No single most common value for ', p)
    utils::modifyList(
      list(default  = default,
           deviants = setdiff(unique(vals), default),   # ordered by first appearance
           label    = gsub('_', ' ', p),
           color    = unname(param_colors[[p]])),
      ov)
  }), params)

  param_info <- dplyr::tibble(
    param       = params,
    param_label = vapply(param_report[params], `[[`, character(1), 'label'),
    param_color = vapply(param_report[params], `[[`, character(1), 'color'),
    default     = vapply(param_report[params], `[[`, character(1), 'default'),
    param_order = match(params, names(param_colors))
  )

  # Display label of a parameter value
  format_value <- function(p, v) {
    lbl <- param_report[[p]]$value_labels
    if (!is.null(lbl) && v %in% names(lbl)) return(unname(lbl[[v]]))
    v <- gsub('_', ' ', v)
    paste0(toupper(substring(v, 1, 1)), substring(v, 2))
  }

  ## Long design table: scenario x parameter ----
  scenario_design <- scenario_wide %>%
    dplyr::select(scenario, dplyr::all_of(params)) %>%
    tidyr::pivot_longer(-scenario, names_to = 'param', values_to = 'value') %>%
    dplyr::left_join(param_info, by = 'param') %>%
    dplyr::mutate(
      is_deviant    = value != default,
      value_label   = mapply(format_value, param, value, USE.NAMES = FALSE),
      deviant_rank  = mapply(function(p, v) match(v, param_report[[p]]$deviants, nomatch = 0L),
                             param, value, USE.NAMES = FALSE),
      deviant_order = names(lty_deviant)[deviant_rank + 1])

  ## One row per scenario ----
  scenario_deviants <- scenario_design %>%
    dplyr::filter(is_deviant) %>%
    dplyr::arrange(scenario, param_order) %>%
    dplyr::group_by(scenario) %>%
    dplyr::summarise(
      scenario_label = paste0(param_label, '_', value_label, collapse = '; '),
      n_deviant      = dplyr::n(),
      param_label    = paste(param_label, collapse = ' + '),
      value_label    = paste(value_label, collapse = ' + '),
      deviant_order  = if (n_deviant == 1) deviant_order else 'multiple',
      color          = if (n_deviant == 1) param_color else color_multiple,
      sort_param     = min(param_order),
      sort_rank      = deviant_rank[1],
      .groups = 'drop')

  scenario_lookup <- scenario_wide %>%
    dplyr::left_join(scenario_deviants, by = 'scenario') %>%
    dplyr::mutate(
      n_deviant      = dplyr::coalesce(n_deviant, 0L),
      is_baseline    = n_deviant == 0,
      param_label    = ifelse(is_baseline, label_baseline, param_label),
      value_label    = ifelse(is_baseline, label_baseline, value_label),
      deviant_order  = ifelse(is_baseline, 'baseline', deviant_order),
      scenario_label = ifelse(is_baseline, label_baseline, scenario_label),
      color          = ifelse(is_baseline, color_baseline, color),
      linetype       = unname(lty_deviant[deviant_order]),
      sort_param     = dplyr::coalesce(sort_param, 0L)) %>%
    # Baseline first, then by parameter order, then first -> second deviant
    dplyr::arrange(sort_param, sort_rank, scenario) %>%
    dplyr::mutate(
      param_label    = factor(param_label, levels = unique(param_label)),
      scenario_label = factor(scenario_label, levels = unique(scenario_label)),
      deviant_order  = factor(deviant_order, levels = names(lty_deviant))) %>%
    dplyr::select(scenario, scenario_label, is_baseline, n_deviant, param_label, value_label,
                  deviant_order, color, linetype)

  scenario_lookup
}

#' Line styles of the scenarios, as used by the line charts
#'
#' The baseline is drawn thicker and on top; each other scenario gets the colour
#' of the parameter it changes and a linetype for its first / second deviant.
#'
#' @param lookup       scenario lookup table
#' @param scenarios    scenario ids to include
#' @param lw_base      line width of the baseline
#' @param lw_other     line width of the other scenarios
#' @return data.frame with group (= scenario label), color, linetype, linewidth, zorder
scenario_styles <- function(lookup = scenario_lookup,
                            scenarios = cfg$select_scenarios,
                            lw_base = 0.9, lw_other = 0.7) {
  lookup %>%
    dplyr::filter(scenario %in% scenarios) %>%
    dplyr::transmute(group     = as.character(scenario_label),
                     color, linetype,
                     linewidth = ifelse(is_baseline, lw_base, lw_other),
                     zorder    = ifelse(is_baseline, -1, -2))
}


#'@=============================================================================
# 3. Scenario groups for the range boxes ----
#'@=============================================================================
# Boxes to the right of the line charts summarize the spread of each group of
# scenarios in 2050 (light bar = full range; dark bar = range after dropping
# the highest and lowest scenario; tick = median).

scenario_group <- list(
  'Service'    = c('Hist intens_2022', 'Hist intens_2024',
                   'Fut intens_2030', 'Fut intens_2040',
                   'Adopt rate_2024', 'Adopt rate_1.5',
                   'Price elast_-0.2', 'Price elast_-0.6'),
  'Siting'     = c('Inv capac_GDP', 'Inv capac_2025',
                   'Dom pref_no trade', 'Dom pref_2025',
                   'State suit_USGS', 'State suit_2025'),
  'Technology' = c('Compute_slower', 'Compute_faster',
                   'PUE_slower', 'PUE_faster',
                   'WUE_slower', 'WUE_faster')
)

pal_group <- c(Service = '#f2cc8f', Siting = '#1b4965', Technology = '#e07a5f')

# Build the lookup (the figure scripts use the global `scenario_lookup`)
scenario_lookup <- build_scenario_lookup(cfg)
