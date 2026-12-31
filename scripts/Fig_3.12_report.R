#'##############################################################################
#
# Fig_3.12_report.R
# Report section 3.4 (direct and indirect water use in the U.S.)
#
# Figure: U.S. water consumption: data centers (direct vs. indirect) and all sectors.
#
#'##############################################################################

#' U.S. data center water use and total water use by sector (Base scenario)
#'
#' (a) Data center water: direct (cooling on site) and indirect (water used by
#' power plants to generate the data centers' electricity), with the direct share
#' printed on top of each bar. (b) Total U.S. water consumption by sector, with
#' data centers split out of industry (direct) and electricity (indirect).
#' The calculation of the table is in report_data.R; the plot in
#' plot_dc_water_sectors() (report_plot_fns.R).
#'
#' @param dat report_data list (uses dat$water_sector_dc)
#' @return ggplot with attribute fig_spec
fig_3_12 <- function(dat = report_data) {
  p <- plot_dc_water_sectors(dat, region = 'U.S.')
  finish_fig(p, 'Fig_3.12_report', width = 10, height = 5)
}
