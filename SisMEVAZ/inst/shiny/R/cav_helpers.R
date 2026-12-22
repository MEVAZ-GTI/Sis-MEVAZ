cav_example_data <- function() {
  data.frame(COTA = c(100, 101, 102), AREA_KM2 = c(0.20, 0.35, 0.50),
    VOLUME_M3 = c(100000, 350000, 750000))
}

write_cav_template <- function(file) {
  workbook <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(workbook, "CAV")
  header <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#00793C", textDecoration = "bold")
  openxlsx::writeData(workbook, "CAV", cav_example_data(), headerStyle = header)
  openxlsx::setColWidths(workbook, "CAV", cols = 1:3, widths = 18)
  openxlsx::freezePane(workbook, "CAV", firstRow = TRUE)
  openxlsx::writeComment(workbook, "CAV", col = 1, row = 1, comment = openxlsx::createComment(
    "Valores apenas ilustrativos. Substitua pelas informações do seu açude. Mantenha os cabeçalhos COTA, AREA_KM2 e VOLUME_M3. Cota em metros, área em km² e volume em m³. A cota do vertedouro deve estar dentro do intervalo da curva.", author = "Sis-MEVAZ"))
  openxlsx::saveWorkbook(workbook, file, overwrite = TRUE)
}

validate_cav <- function(df) {
  fields <- c("COTA", "AREA_KM2", "VOLUME_M3")
  if (!all(fields %in% names(df))) stop("Use as colunas COTA, AREA_KM2 e VOLUME_M3.")
  if (nrow(df) < 2L) stop("Informe pelo menos duas cotas na CAV.")
  df <- df[, fields, drop = FALSE]
  for (field in fields) {
    values <- suppressWarnings(as.numeric(as.character(df[[field]])))
    if (is.numeric(df[[field]])) values <- df[[field]]
    invalid <- !is.finite(values) | (field != "COTA" & values < 0)
    if (any(invalid)) stop("Valor inválido em ", field, ", linha ", which(invalid)[1] + 1, ".")
    df[[field]] <- values
  }
  duplicate <- anyDuplicated(df$COTA)
  if (duplicate) stop("Cota repetida na linha ", duplicate + 1, ".")
  index <- order(df$COTA)
  for (field in fields[-1]) {
    falling <- which(diff(df[[field]][index]) < 0)
    if (length(falling)) stop(field, " diminui com o aumento da cota. Confira a linha ", index[falling[1]+1] + 1, ".")
  }
  df[index, , drop = FALSE]
}

# A curva validada permanece em m³. A interface e o motor trabalham em hm³.
cav_selection <- function(df, field, value) {
  volume <- df$VOLUME_M3 / 1e6
  inverse <- identical(field, "capacity")
  x <- if (inverse) volume else df$COTA
  if (length(value) != 1L || !is.finite(value)) stop("Informe um valor numérico.")
  if (value < min(x) || value > max(x)) {
    stop("Informe um valor entre ", format(min(x), decimal.mark = ","),
         " e ", format(max(x), decimal.mark = ","), if (inverse) " hm³." else " m.")
  }
  if (inverse && sum(volume == value) > 1L)
    stop("Essa capacidade corresponde a mais de uma cota. Informe a cota do vertedouro.")
  level <- if (inverse) SisMEVAZ::Interpola(volume, df$COTA, value) else value
  list(cota = level, capacity_hm3 = SisMEVAZ::Interpola(df$COTA, volume, level),
       area = SisMEVAZ::Interpola(df$COTA, df$AREA_KM2, level))
}

cav_curve_plot <- function(df, cota_sang, curve = c("volume", "area")) {
  volume <- match.arg(curve) == "volume"
  x <- if (volume) df$VOLUME_M3 / 1e6 else df$AREA_KM2
  axis <- if (volume) "Volume (hm³)" else "Área (km²)"
  color <- if (volume) "#17669f" else "#008653"
  hover <- if (volume) "Volume: %{x:.3f} hm³" else "Área: %{x:.3f} km²"
  plot <- plotly::plot_ly(x = x, y = df$COTA, type = "scatter", mode = "lines+markers",
    line = list(color = color, width = 2.5, simplify = FALSE), marker = list(size = 5, color = color),
    hovertemplate = paste0(hover, "<br>Cota: %{y:.3f} m<extra></extra>"))
  lines <- list()
  if (length(cota_sang) == 1L && is.finite(cota_sang)) {
    at <- SisMEVAZ::Interpola(df$COTA, x, cota_sang)
    dash <- list(color = "#aa5416", width = 1.5, dash = "dash")
    lines <- list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                       y0 = cota_sang, y1 = cota_sang, line = dash, layer = "below"),
                  list(type = "line", x0 = at, x1 = at, y0 = min(df$COTA),
                       y1 = cota_sang, line = dash, layer = "below"))
    plot <- plotly::add_markers(plot, x = at, y = cota_sang, inherit = FALSE,
      marker = list(color = "#c25a11", size = 12, line = list(color = "white", width = 2)),
      hovertemplate = paste0(hover, "<br>Vertedouro: %{y:.3f} m<extra></extra>"))
  }
  padding <- diff(range(df$COTA)) * .06
  plotly::layout(plot, showlegend = FALSE, margin = list(l = 65, r = 18, b = 55, t = 20),
    xaxis = list(title = axis), yaxis = list(title = "Cota (m)", range = range(df$COTA) + c(-padding, padding)),
    shapes = lines) |> plotly::config(displaylogo = FALSE, displayModeBar = FALSE, responsive = TRUE)
}

save_cav <- function(codigo, cota_sang, table_data) {
  df <- validate_cav(table_data)
  selection <- cav_selection(df, "level", cota_sang)
  df <- data.frame(ID = as.integer(codigo), df)
  input_dir <- file.path(REDE_RES_TEST, "input")
  network <- file.path(input_dir, "Dados_Novos_Reservatorios.xlsx")
  out <- file.path(input_dir, "CAVs_Novos_Reservatorios.xlsx")
  openxlsx::write.xlsx(df, out)
  update_reservoir_cell(network, codigo, "COTA_VERT_M", selection$cota)
  selection
}
