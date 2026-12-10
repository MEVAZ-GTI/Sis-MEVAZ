# Dados do painel: Qgaran_Selec usa o metodo escolhido por reservatorio,
# e suas vazoes ja estao em m3/s (a sintese de balanco usa litros/s).
read_results_snapshot <- function(network_dir) {
  out <- file.path(network_dir, "output")
  general <- readRDS(file.path(out, "sintese", "DadosGerais.rds"))
  flows <- readRDS(file.path(out, "Qgaran_Selec.rds"))
  reservoirs <- openxlsx::read.xlsx(file.path(out, "Dados_Reservatorios.xlsx"))
  required <- c("Q90", "Q95", "Q98")
  if (is.null(rownames(flows)) || !all(required %in% colnames(flows))) {
    stop("As vazões regularizadas não possuem códigos ou garantias válidas.")
  }
  general$ID <- as.character(general$ID)
  for (q in required) general[[q]] <- flows[match(general$ID, rownames(flows)), q]
  general$Metodo <- reservoirs$MODELO_REGIONALIZACAO[match(general$ID, as.character(reservoirs$ID))]
  list(general = general, reservoirs = reservoirs)
}

results_connected_ids <- function(reservoirs, new_id) {
  ids <- as.character(reservoirs$ID)
  downstream <- as.character(reservoirs$ID_ACJUS)
  connected <- as.character(new_id)
  repeat {
    expanded <- intersect(ids, unique(c(connected,
      downstream[ids %in% connected], ids[downstream %in% connected])))
    if (setequal(expanded, connected)) return(expanded)
    connected <- expanded
  }
}

compare_results <- function(after, before, new_id, guarantee) {
  connected <- results_connected_ids(after$reservoirs, new_id)
  current <- after$general
  current <- current[current$ID %in% connected & current$ID != as.character(new_id), ]
  reference <- before$general
  index <- match(current$ID, reference$ID)
  previous <- reference[[guarantee]][index]
  simulated <- current[[guarantee]]
  difference <- simulated - previous
  percent <- rep(NA_real_, length(previous))
  valid <- is.finite(previous) & previous != 0 & is.finite(difference)
  percent[valid] <- difference[valid] / previous[valid] * 100
  comparison <- data.frame(Codigo = current$ID, Reservatorio = current$Reservatorio,
    Metodo_antes = reference$Metodo[index], Metodo_depois = current$Metodo,
    Antes = previous, Depois = simulated, Diferenca = difference, Percentual = percent,
    stringsAsFactors = FALSE)
  # Desconsidera ruido numerico e casos sem referencia para comparacao.
  comparison[is.finite(comparison$Diferenca) & abs(comparison$Diferenca) > 1e-8, , drop = FALSE]
}

results_number <- function(value, digits = 3) {
  if (length(value) != 1L || !is.finite(value)) return("Não disponível")
  formatC(value, format = "f", digits = digits, decimal.mark = ",", big.mark = ".")
}

read_results_series <- function(network_dir) {
  series <- readRDS(file.path(network_dir, "output", "Resultados_SimulacaoRede_Selec.rds"))
  if (!is.list(series) || !all(c("Q90", "Q95", "Q98") %in% names(series))) {
    stop("O arquivo de séries não contém as garantias Q90, Q95 e Q98.")
  }
  series
}

prepare_results_series <- function(series, reservoir_id, guarantee, period = NULL) {
  if (!guarantee %in% c("Q90", "Q95", "Q98")) stop("Selecione uma garantia válida.")
  df <- series[[guarantee]][[as.character(reservoir_id)]]
  columns <- c("Datas", "Aflu_m3s", "Ret_m3s", "Ver_m3s", "Vol_fimmes_hm3")
  if (!is.data.frame(df) || !nrow(df) || !all(columns %in% names(df))) {
    stop("Não há séries completas para este reservatório e esta garantia.")
  }
  df <- df[, columns, drop = FALSE]
  df$Datas <- as.Date(df$Datas)
  df <- df[!is.na(df$Datas), , drop = FALSE]
  df <- df[order(df$Datas), , drop = FALSE]
  if (!nrow(df)) stop("As séries não possuem datas válidas.")
  if (!all(vapply(df[, columns[-1], drop = FALSE], is.numeric, logical(1)))) {
    stop("As séries não possuem valores numéricos válidos.")
  }
  if (!is.null(period)) {
    period <- as.Date(period)
    if (length(period) != 2L || anyNA(period) || period[1] > period[2]) {
      stop("Selecione um período válido.")
    }
    df <- df[df$Datas >= period[1] & df$Datas <= period[2], , drop = FALSE]
    if (!nrow(df)) stop("Não há dados mensais no período selecionado.")
  }
  df
}

results_time_plot <- function(df, variables, volume = FALSE) {
  labels <- c(Aflu_m3s = "Afluência", Ret_m3s = "Retirada atendida",
    Ver_m3s = "Vertimento", Vol_fimmes_hm3 = "Volume ao fim do mês")
  colors <- c(Aflu_m3s = "#2471a3", Ret_m3s = "#00793C", Ver_m3s = "#b56912", Vol_fimmes_hm3 = "#12B0A0")
  unit <- if (volume) "hm³" else "m³/s"
  graph <- plotly::plot_ly()
  for (variable in variables) {
    graph <- plotly::add_trace(graph, x = df$Datas, y = df[[variable]],
      type = "scatter", mode = "lines", name = unname(labels[variable]),
      line = list(color = unname(colors[variable])), connectgaps = FALSE,
      hovertemplate = paste0("%{x|%m/%Y}<br>%{y:.3f} ", unit, "<extra>%{fullData.name}</extra>"))
  }
  graph |>
    plotly::layout(
      xaxis = list(title = "", type = "date", rangeslider = list(visible = TRUE, thickness = 0.12)),
      yaxis = list(title = if (volume) "Volume armazenado (hm³)" else "Vazão (m³/s)", rangemode = "tozero"),
      hovermode = "x unified", legend = list(orientation = "h", x = 0, y = 1.15),
      margin = list(l = 75, r = 25, b = 55, t = 55)) |>
    plotly::config(displaylogo = FALSE, locale = "pt-BR")
}

# Compara somente meses comuns, sem preencher lacunas nem interpolar volumes.
compare_storage_series <- function(before, after) {
  a <- data.frame(Mes = format(before$Datas, "%Y-%m"), Antes = before$Vol_fimmes_hm3)
  b <- data.frame(Mes = format(after$Datas, "%Y-%m"), Depois = after$Vol_fimmes_hm3)
  if (anyDuplicated(a$Mes) || anyDuplicated(b$Mes)) stop("Há mais de um registro para o mesmo mês.")
  joined <- merge(a, b, by = "Mes", sort = TRUE)
  joined$Datas <- as.Date(paste0(joined$Mes, "-01"))
  joined <- joined[is.finite(joined$Antes) & is.finite(joined$Depois), , drop = FALSE]
  if (!nrow(joined)) stop("Não há meses com volumes disponíveis nos dois cenários neste período.")
  # Mantém meses ausentes como NA para não ligar curvas através das lacunas.
  months <- data.frame(Datas = seq(min(joined$Datas), max(joined$Datas), by = "month"))
  merge(months, joined[, c("Datas", "Antes", "Depois")], by = "Datas", all.x = TRUE)
}

results_storage_comparison_plot <- function(df) {
  graph <- plotly::plot_ly()
  for (scenario in c("Antes", "Depois")) {
    graph <- plotly::add_trace(graph, x = df$Datas, y = df[[scenario]],
      type = "scatter", mode = "lines", name = scenario, connectgaps = FALSE,
      line = list(color = if (scenario == "Antes") "#2471a3" else "#00793c"),
      hovertemplate = "%{x|%m/%Y}<br>%{y:.3f} hm³<extra>%{fullData.name}</extra>")
  }
  graph |>
    plotly::layout(xaxis = list(title = "", type = "date", rangeslider = list(visible = TRUE)),
      yaxis = list(title = "Volume armazenado (hm³)", rangemode = "tozero"),
      hovermode = "x unified", legend = list(orientation = "h", y = 1.15),
      margin = list(l = 75, r = 25, b = 55, t = 55)) |>
    plotly::config(displaylogo = FALSE, locale = "pt-BR")
}

prepare_failure_calendar <- function(df, target, period) {
  if (length(target) != 1L || !is.finite(target) || target < 0) {
    stop("A vazão de referência deste cenário não está disponível.")
  }
  period <- as.Date(period)
  months <- seq(as.Date(format(period[1], "%Y-%m-01")),
    as.Date(format(period[2], "%Y-%m-01")), by = "month")
  keys <- format(df$Datas, "%Y-%m")
  if (anyDuplicated(keys)) stop("Há mais de um registro para o mesmo mês.")
  actual <- df$Ret_m3s[match(format(months, "%Y-%m"), keys)]
  valid <- is.finite(actual) & actual >= 0
  # Tolerância apenas para ruído de conversão entre hm³/mês e m³/s.
  tolerance <- max(1e-10, abs(target) * 1e-8)
  failed <- valid & actual < target - tolerance
  status <- rep(2L, length(months))
  status[valid] <- as.integer(failed[valid])
  deficit <- rep(NA_real_, length(months))
  deficit[valid] <- if (target > 0) pmax(0, (target - actual[valid]) / target * 100) else 0
  data.frame(Datas = months, Ano = as.integer(format(months, "%Y")),
    Mes = as.integer(format(months, "%m")), Retirada = actual,
    Referencia = target, Deficit = deficit, Estado = status)
}

results_failure_calendar_plot <- function(df) {
  years <- sort(unique(df$Ano))
  z <- matrix(2L, nrow = length(years), ncol = 12)
  hover <- matrix("Fora do período selecionado", nrow = length(years), ncol = 12)
  for (i in seq_len(nrow(df))) {
    row <- match(df$Ano[i], years); month <- df$Mes[i]
    z[row, month] <- df$Estado[i]
    hover[row, month] <- paste0(format(df$Datas[i], "%m/%Y"), "<br>",
      c("Atendida", "Falha de atendimento", "Sem dados")[df$Estado[i] + 1L],
      if (df$Estado[i] != 2L) paste0("<br>Retirada: ", results_number(df$Retirada[i]),
        " m³/s<br>Referência: ", results_number(df$Referencia[i]),
        " m³/s<br>Déficit: ", results_number(df$Deficit[i], 1), "%"))
  }
  plotly::plot_ly(x = 1:12, y = years, z = z, text = hover,
    type = "heatmap", zmin = 0, zmax = 2, xgap = 2, ygap = 2,
    colorscale = list(c(0, "#d5efdf"), c(.2499, "#d5efdf"),
      c(.25, "#d65a4a"), c(.7499, "#d65a4a"), c(.75, "#e5e7eb"), c(1, "#e5e7eb")),
    colorbar = list(tickvals = c(0, 1, 2), ticktext = c("Atendida", "Falha", "Sem dados / fora do período")),
    hovertemplate = "%{text}<extra></extra>") |>
    plotly::layout(xaxis = list(title = "", tickvals = 1:12,
      ticktext = c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")),
      yaxis = list(title = "Ano", dtick = max(1, ceiling(length(years) / 20)), autorange = "reversed"),
      margin = list(l = 70, r = 30, b = 45, t = 20)) |>
    plotly::config(displaylogo = FALSE, locale = "pt-BR")
}

results_month_labels <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")

prepare_seasonal_results <- function(df, variables) {
  month <- as.integer(format(df$Datas, "%m"))
  do.call(rbind, lapply(variables, function(variable) {
    do.call(rbind, lapply(1:12, function(m) {
      values <- df[[variable]][month == m]
      values <- values[is.finite(values) & values >= 0]
      data.frame(Mes = m, Variavel = variable, N = length(values),
        Media = if (length(values)) mean(values) else NA_real_)
    }))
  }))
}

results_seasonal_plot <- function(df, volume = FALSE) {
  variables <- if (volume) "Vol_fimmes_hm3" else c("Aflu_m3s", "Ret_m3s", "Ver_m3s")
  summary <- prepare_seasonal_results(df, variables)
  if (!any(is.finite(summary$Media))) stop("Não há valores válidos para a análise sazonal.")
  labels <- c(Aflu_m3s = "Afluência", Ret_m3s = "Retirada atendida", Ver_m3s = "Vertimento", Vol_fimmes_hm3 = "Volume ao fim do mês")
  colors <- c(Aflu_m3s = "#2471a3", Ret_m3s = "#00793c", Ver_m3s = "#b56912", Vol_fimmes_hm3 = "#12b0a0")
  unit <- if (volume) "hm³" else "m³/s"
  graph <- plotly::plot_ly()
  for (variable in variables) {
    rows <- summary[summary$Variavel == variable, ]
    graph <- plotly::add_trace(graph, x = rows$Mes, y = rows$Media,
      text = paste0(results_month_labels, "<br>", rows$N, " meses com dados"),
      type = "scatter", mode = "lines+markers", connectgaps = FALSE,
      name = unname(labels[variable]), line = list(color = unname(colors[variable])),
      hovertemplate = paste0("%{text}<br>Média: %{y:.3f} ", unit, "<extra>%{fullData.name}</extra>"))
  }
  graph |>
    plotly::layout(xaxis = list(title = "Mês do ano", tickvals = 1:12, ticktext = results_month_labels),
      yaxis = list(title = if (volume) "Volume médio (hm³)" else "Vazão média (m³/s)", rangemode = "tozero"),
      legend = list(orientation = "h", y = 1.15), margin = list(l = 75, r = 20, t = 55, b = 50)) |>
    plotly::config(displaylogo = FALSE, locale = "pt-BR")
}

prepare_inflow_duration <- function(df) {
  values <- df$Aflu_m3s[is.finite(df$Aflu_m3s) & df$Aflu_m3s >= 0]
  if (!length(values)) stop("Não há afluências válidas no período selecionado.")
  data.frame(Permanencia = seq_along(values) / (length(values) + 1) * 100,
    Vazao = sort(values, decreasing = TRUE))
}

results_inflow_duration_plot <- function(df) {
  curve <- prepare_inflow_duration(df)
  plotly::plot_ly(x = curve$Permanencia, y = curve$Vazao,
    type = "scatter", mode = "lines+markers", line = list(color = "#2471a3"),
    marker = list(size = 3),
    hovertemplate = "Permanência: %{x:.1f}%<br>Afluência: %{y:.3f} m³/s<extra></extra>") |>
    plotly::layout(xaxis = list(title = "Permanência estimada (%)", range = c(0, 100)),
      yaxis = list(title = "Afluência mensal (m³/s)", rangemode = "tozero"),
      margin = list(l = 75, r = 20, t = 20, b = 65)) |>
    plotly::config(displaylogo = FALSE, locale = "pt-BR")
}

results_storage_distribution_plot <- function(df) {
  values <- df$Vol_fimmes_hm3[is.finite(df$Vol_fimmes_hm3) & df$Vol_fimmes_hm3 >= 0]
  if (!length(values)) stop("Não há volumes válidos no período selecionado.")
  plotly::plot_ly(x = values, type = "histogram", histnorm = "percent",
    nbinsx = min(20, max(1, ceiling(sqrt(length(values))))),
    marker = list(color = "#12b0a0", line = list(color = "#ffffff", width = 1)),
    hovertemplate = "Volume: %{x} hm³<br>Frequência: %{y:.1f}%<extra></extra>") |>
    plotly::layout(xaxis = list(title = "Volume ao fim do mês (hm³)", rangemode = "tozero"),
      yaxis = list(title = "Meses com dados válidos (%)", rangemode = "tozero"),
      bargap = 0.04, margin = list(l = 75, r = 20, t = 20, b = 60)) |>
    plotly::config(displaylogo = FALSE, locale = "pt-BR")
}

prepare_impact_locations <- function(comparison, reservoirs) {
  index <- match(as.character(comparison$Codigo), as.character(reservoirs$ID))
  coordinate <- function(name) {
    if (!name %in% names(reservoirs)) return(rep(NA_real_, nrow(comparison)))
    suppressWarnings(as.numeric(as.character(reservoirs[[name]][index])))
  }
  comparison$LONG <- coordinate("LONG")
  comparison$LAT <- coordinate("LAT")
  valid <- is.finite(comparison$LONG) & abs(comparison$LONG) <= 180 &
    is.finite(comparison$LAT) & abs(comparison$LAT) <= 90
  list(data = comparison[valid, , drop = FALSE], missing = sum(!valid))
}

results_impact_map <- function(df) {
  # Usa apenas pontos ja cadastrados, sem recarregar os shapes do mapa inicial.
  color <- ifelse(df$Diferenca < 0, "#b33a3a", "#00793c")
  radius <- 6 + 12 * sqrt(abs(df$Diferenca) / max(abs(df$Diferenca)))
  popup <- paste0("<strong>", htmltools::htmlEscape(as.character(df$Reservatorio)), "</strong>",
    "<br>Código: ", htmltools::htmlEscape(as.character(df$Codigo)),
    "<br>Antes: ", vapply(df$Antes, results_number, character(1)), " m³/s",
    "<br>Depois: ", vapply(df$Depois, results_number, character(1)), " m³/s",
    "<br>Diferença: ", vapply(df$Diferenca, results_number, character(1)), " m³/s",
    "<br>Variação: ", vapply(df$Percentual, results_number, character(1)), "%")
  map <- leaflet::leaflet() |>
    leaflet::addProviderTiles(leaflet::providers$OpenStreetMap) |>
    leaflet::addCircleMarkers(lng = df$LONG, lat = df$LAT, radius = radius,
      color = color, fillColor = color, fillOpacity = .75, weight = 1,
      label = as.character(df$Reservatorio), popup = popup) |>
    leaflet::addLegend(position = "bottomright", colors = c("#b33a3a", "#00793c"),
      labels = c("Redução", "Aumento"), title = "Vazão regularizada")
  if (nrow(df) == 1L || (diff(range(df$LONG)) == 0 && diff(range(df$LAT)) == 0)) {
    leaflet::setView(map, lng = df$LONG[1], lat = df$LAT[1], zoom = 10)
  } else {
    leaflet::fitBounds(map, min(df$LONG), min(df$LAT), max(df$LONG), max(df$LAT))
  }
}
