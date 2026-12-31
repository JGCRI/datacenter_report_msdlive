#'##############################################################################
#
# run_all_figures.R
#
# Builds and saves all 15 report figures (without the notebook), e.g. to test
# the scripts or to regenerate the PNGs:
#   Rscript scripts/run_all_figures.R            # all figures, report resolution
#   Rscript scripts/run_all_figures.R 3 7 12     # only Fig_3.3, 3.7, 3.12
# Run it from the main folder (or from scripts/).
#
#'##############################################################################

args <- commandArgs(trailingOnly = TRUE)
source(file.path(if (basename(getwd()) == 'scripts') '.' else 'scripts', 'report_setup.R'))

ids <- if (length(args) > 0) as.integer(args) else 1:15
dpi <- as.numeric(Sys.getenv('REPORT_DPI', unset = cfg$dpi_save))

for (i in ids) {
  t0 <- Sys.time()
  p  <- get(paste0('fig_3_', i))()
  save_fig(p, dpi = dpi)
  message(sprintf('Fig_3.%d done in %.0f s', i, as.numeric(difftime(Sys.time(), t0, units = 'secs'))))
}
