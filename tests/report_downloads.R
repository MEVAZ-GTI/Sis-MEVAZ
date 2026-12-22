# Execute na raiz: Rscript tests/report_downloads.R
source('SisMEVAZ/inst/shiny/R/plot_download_helpers.R')
html <- as.character(downloadable_plot('results_series_volume'))
stopifnot(grepl('Baixar figura',html,fixed=TRUE), grepl('value="png"',html,fixed=TRUE),
  grepl('value="jpeg"',html,fixed=TRUE),grepl('value="svg"',html,fixed=TRUE),
  grepl('data-plot-id="results_series_volume"',html,fixed=TRUE))
cat('PASS: controles de download PNG/JPG/SVG.\n')
