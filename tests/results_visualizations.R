# Execute na raiz: Rscript tests/results_visualizations.R
# Testa alinhamento mensal, lacunas, referencias e os objetos Plotly.
source("SisMEVAZ/inst/shiny/R/results_helpers.R")
before <- data.frame(Datas = as.Date(c("2020-01-01", "2020-03-01", "2020-04-01")),
  Vol_fimmes_hm3 = c(10, 8, 7))
after <- data.frame(Datas = as.Date(c("2020-01-31", "2020-03-31", "2020-05-31")),
  Vol_fimmes_hm3 = c(9, 6, 5))
joined <- compare_storage_series(before, after)
stopifnot(nrow(joined) == 3, identical(joined$Antes, c(10, NA_real_, 8)),
  identical(joined$Depois, c(9, NA_real_, 6)))
stopifnot(inherits(try(compare_storage_series(before[1, ], after[2, ]), silent = TRUE), "try-error"))
stopifnot(inherits(try(compare_storage_series(rbind(before, before[1, ]), after), silent = TRUE), "try-error"))
period <- as.Date(c("2020-01-01", "2020-06-30"))
flows <- data.frame(Datas = as.Date(c("2020-01-01", "2020-02-01", "2020-03-01", "2020-04-01", "2020-05-01")),
  Ret_m3s = c(1, .8, NA, 1 - 1e-12, 0))
calendar <- prepare_failure_calendar(flows, 1, period)
stopifnot(identical(calendar$Estado, c(0L, 1L, 2L, 0L, 1L, 2L)),
  abs(calendar$Deficit[2] - 20) < 1e-9, calendar$Deficit[5] == 100)
zero <- prepare_failure_calendar(flows, 0, period)
stopifnot(!any(zero$Estado == 1), all(zero$Deficit[zero$Estado == 0] == 0))
stopifnot(inherits(try(prepare_failure_calendar(flows, NA_real_, period), silent = TRUE), "try-error"))
comparison_plot <- plotly::plotly_build(results_storage_comparison_plot(joined))
calendar_plot <- plotly::plotly_build(results_failure_calendar_plot(calendar))
stopifnot(length(comparison_plot$x$data) == 2,
  identical(calendar_plot$x$data[[1]]$type, "heatmap"))
analytics <- data.frame(Datas = as.Date(c("2020-01-01", "2021-01-01", "2020-02-01", "2020-03-01", "2020-04-01")),
  Aflu_m3s = c(0, 4, 2, NA, Inf), Ret_m3s = c(0, 2, 2, 1, 1),
  Ver_m3s = c(0, 0, 1, 0, 0), Vol_fimmes_hm3 = c(10, 20, 0, NA, Inf))
season <- prepare_seasonal_results(analytics, "Aflu_m3s")
stopifnot(season$Media[1] == 2, season$N[1] == 2, season$Media[2] == 2,
  is.na(season$Media[3]), season$N[3] == 0, nrow(season) == 12)
duration <- prepare_inflow_duration(analytics)
stopifnot(identical(duration$Vazao, c(4, 2, 0)),
  identical(duration$Permanencia, c(25, 50, 75)))
for (graph in list(results_seasonal_plot(analytics), results_seasonal_plot(analytics, TRUE),
    results_inflow_duration_plot(analytics), results_storage_distribution_plot(analytics))) {
  stopifnot(length(plotly::plotly_build(graph)$x$data) > 0)
}
single <- analytics[1, ]
stopifnot(prepare_inflow_duration(single)$Permanencia == 50,
  length(plotly::plotly_build(results_storage_distribution_plot(single))$x$data) == 1)
invalid <- analytics; invalid$Aflu_m3s <- NA_real_; invalid$Vol_fimmes_hm3 <- NA_real_
stopifnot(inherits(try(prepare_inflow_duration(invalid), silent = TRUE), "try-error"),
  inherits(try(results_storage_distribution_plot(invalid), silent = TRUE), "try-error"))
comparison <- data.frame(Codigo = c("1", "2", "3"), Reservatorio = c("A", "B", "C"),
  Antes = c(2, 1, 0), Depois = c(1, 2, 1), Diferenca = c(-1, 1, 1), Percentual = c(-50, 100, NA))
points <- data.frame(ID = c(2, 1, 3), LONG = c(-39, -40, NA), LAT = c(-5, -4, -6))
locations <- prepare_impact_locations(comparison, points)
stopifnot(locations$missing == 1, identical(locations$data$LONG, c(-40, -39)),
  inherits(results_impact_map(locations$data), "leaflet"),
  inherits(results_impact_map(locations$data[1, ]), "leaflet"))
stopifnot(nrow(prepare_impact_locations(comparison, points["ID"])$data) == 0)
# Verifica tambem a leitura e a renderizacao com a referencia real, sem alterá-la.
path <- "dados/RededeReservatorios_consolidada"
if (file.exists(file.path(path, "output", "Resultados_SimulacaoRede_Selec.rds"))) {
  series <- read_results_series(path)
  snapshot <- read_results_snapshot(path)
  id <- intersect(names(series$Q90), snapshot$general$ID)[1]
  df <- prepare_results_series(series, id, "Q90")
  target <- snapshot$general$Q90[match(id, snapshot$general$ID)]
  actual <- prepare_failure_calendar(df, target, range(df$Datas))
  stopifnot(nrow(actual) >= nrow(df))
  invisible(plotly::plotly_build(results_failure_calendar_plot(actual)))
}
cat("PASS: comparacao mensal, lacunas, falhas, referencia zero e graficos interativos.\n")
