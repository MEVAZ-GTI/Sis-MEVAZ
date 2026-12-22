# Rscript --vanilla tests/basin_trace.R
# Grade sintética em disco, sem acesso às entradas ou saídas operacionais.
source("SisMEVAZ/inst/shiny/R/io_helpers.R")
source("SisMEVAZ/inst/shiny/R/bacia_helpers.R")
DADOS_DASH <- WORK_SHAPES_DIR <- tempfile("teste_bacia_")
dir.create(WORK_SHAPES_DIR)
work_shape_path <- function(nome) file.path(WORK_SHAPES_DIR, nome)

# D8 Whitebox: todas as células da linha escoam para leste (2).
# A contribuição começa na borda real, além do recorte inicial.
grade <- terra::rast(nrows = 8, ncols = 3200, xmin = -41, xmax = -37.8,
                     ymin = -4.008, ymax = -4, crs = "EPSG:4326")
terra::values(grade) <- 2
grade[1] <- NA
terra::writeRaster(grade, work_shape_path("direcao_fluxo_anadem_v1_24M_recortado.tif"),
                   datatype = "INT2S", NAflag = -32768)
for (coluna in c(3000, 40)) {
  xy <- terra::xyFromCell(grade, terra::cellFromRowCol(grade, 4, coluna))
  bacia <- trace_bacia_direct(xy[1], xy[2])
  resultado <- terra::rast(work_shape_path("bacia.tif"))
  stopifnot(sf::st_crs(bacia)$epsg == 4326,
            sum(!is.na(terra::values(resultado))) == coluna,
            abs(sf::st_bbox(bacia)[["xmin"]] - terra::xmin(grade)) < 1e-8)
}
for (lon in c(-42, -40.9995)) {
  erro <- tryCatch(trace_bacia_direct(lon, -4.0005), error = identity)
  stopifnot(inherits(erro, "error"), grepl("fora da área", conditionMessage(erro)))
}
cat("PASS: expansão do recorte, borda, traçados consecutivos e pontos sem dados.\n")
