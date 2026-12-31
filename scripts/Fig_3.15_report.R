#'##############################################################################
#
# Fig_3.15_report.R
# Report section 3.4 (direct and indirect water use in the U.S.)
#
# Figure: Virginia water consumption: data centers (direct vs. indirect) and all sectors.
#
#'##############################################################################

#' Virginia data center water use and total water use by sector (Base scenario)
#'
#' Same as Fig 3.12 but for Virginia, one of the leading data center states. Any
#' other state can be shown with plot_dc_water_sectors(report_data, region = 'TX').
#'
#' @param dat report_data list (uses dat$water_sector_dc)
#' @return ggplot with attribute fig_spec
fig_3_15 <- function(dat = report_data) {
  p <- plot_dc_water_sectors(dat, region = 'VA')
  finish_fig(p, 'Fig_3.15_report', width = 10, height = 5)
}
