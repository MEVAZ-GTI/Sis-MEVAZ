# Relatorio da inclusao. Todas as garantias e datas, sem filtros da interface.
write_inclusion_summary <- function(file, after_dir, before_dir, new_id) {
  new_id <- as.character(new_id)
  after <- read_results_snapshot(after_dir)
  if (sum(after$general$ID == new_id) != 1L) stop("Novo reservatório não encontrado nos resultados.")
  read_optional <- function(path) {
    if (!file.exists(path)) return(NULL)
    tryCatch(readRDS(path), error = function(e) NULL)
  }
  before <- if (file.exists(file.path(before_dir, 'output', 'sintese', 'DadosGerais.rds'))) {
    tryCatch(read_results_snapshot(before_dir), error = function(e) NULL)
  } else NULL
  series <- read_optional(file.path(after_dir, 'output', 'Resultados_SimulacaoRede_Selec.rds'))
  basin <- read_optional(file.path(after_dir, 'output', 'sintese', 'L_DadBacInc.rds'))
  balance <- read_optional(file.path(after_dir, 'output', 'sintese', 'L_DadosRedeBalancoMedio.rds'))
  guarantees <- c('Q90', 'Q95', 'Q98')
  general <- after$general[after$general$ID == new_id, , drop = FALSE]
  metadata <- after$reservoirs[as.character(after$reservoirs$ID) == new_id, , drop = FALSE]
  impacts <- setNames(lapply(guarantees, function(q) {
    if (is.null(before)) return(NULL)
    rows <- compare_results(after, before, new_id, q)
    data.frame(Garantia = rep(q, nrow(rows)), rows)
  }), guarantees)
  all_impacts <- do.call(rbind, impacts)
  new_series <- setNames(lapply(guarantees, function(q) {
    tryCatch(prepare_results_series(series, new_id, q), error = function(e) NULL)
  }), guarantees)
  wb <- openxlsx::createWorkbook(creator = 'Sis-MEVAZ')
  openxlsx::modifyBaseFont(wb, fontName = 'Calibri', fontSize = 11, fontColour = '#243D35')
  styles <- list(
    title = openxlsx::createStyle(fontSize = 22, fontColour = '#FFFFFF', fgFill = '#006B49', textDecoration = 'bold', valign = 'center'),
    subtitle = openxlsx::createStyle(fontSize = 11, fontColour = '#527165', wrapText = TRUE, valign = 'center'),
    section = openxlsx::createStyle(fontSize = 12, fgFill = '#E7F1EB', fontColour = '#006B49', textDecoration = 'bold', valign = 'center'),
    label = openxlsx::createStyle(fontColour = '#527165', fontSize = 10, valign = 'center'),
    value = openxlsx::createStyle(fontColour = '#163D2D', textDecoration = 'bold', valign = 'center', wrapText = TRUE),
    header = openxlsx::createStyle(fgFill = '#006B49', fontColour = '#FFFFFF', textDecoration = 'bold', wrapText = TRUE, valign = 'center'),
    number = openxlsx::createStyle(numFmt = '#,##0.000'),
    date = openxlsx::createStyle(numFmt = 'dd/mm/yyyy'),
    note = openxlsx::createStyle(fontColour = '#527165', fontSize = 10, wrapText = TRUE, valign = 'top'),
    card = openxlsx::createStyle(fgFill = '#E7F1EB', fontColour = '#006B49', fontSize = 24, textDecoration = 'bold', halign = 'center', valign = 'center', numFmt = '0.000" m³/s"')
  )
  merge_text <- function(sheet, text, row, from = 1, to = 12, style = 'note', height = 32) {
    openxlsx::mergeCells(wb, sheet, cols = from:to, rows = row)
    openxlsx::writeData(wb, sheet, text, startRow = row, startCol = from, colNames = FALSE)
    openxlsx::addStyle(wb, sheet, styles[[style]], rows = row, cols = from:to, gridExpand = TRUE)
    openxlsx::setRowHeights(wb, sheet, rows = row, heights = height)
  }
  create <- function(name, title, subtitle, columns = 12) {
    openxlsx::addWorksheet(wb, name, gridLines = FALSE, tabColour = '#00793C', zoom = 85)
    openxlsx::setColWidths(wb, name, cols = 1:columns, widths = 12)
    openxlsx::setRowHeights(wb, name, rows = 1:3, heights = c(10, 42, 10))
    merge_text(name, title, 2, to = columns, style = 'title', height = 42)
    merge_text(name, subtitle, 4, to = columns, style = 'subtitle', height = 36)
    openxlsx::freezePane(wb, name, firstActiveRow = 7)
    openxlsx::pageSetup(wb, name, orientation = 'landscape', paperSize = 9,
      fitToWidth = TRUE, fitToHeight = FALSE, left = .3, right = .3, top = .4, bottom = .4)
    openxlsx::setHeaderFooter(wb, name, footer = c('Sis-MEVAZ', NA, 'Página &P de &N'))
  }
  table <- function(sheet, df, row, filter = FALSE) {
    if (is.null(df) || !nrow(df)) {
      merge_text(sheet, 'Nenhum registro disponível para esta seção.', row)
      return(row + 3L)
    }
    openxlsx::writeData(wb, sheet, df, startRow = row, headerStyle = styles$header, withFilter = filter, keepNA = FALSE)
    openxlsx::setRowHeights(wb, sheet, rows = row, heights = 42)
    numeric_cols <- which(vapply(df, is.numeric, logical(1)))
    date_cols <- which(vapply(df, inherits, logical(1), 'Date'))
    if (length(numeric_cols)) openxlsx::addStyle(wb, sheet, styles$number,
      rows = (row + 1):(row + nrow(df)), cols = numeric_cols, gridExpand = TRUE, stack = TRUE)
    if (length(date_cols)) openxlsx::addStyle(wb, sheet, styles$date,
      rows = (row + 1):(row + nrow(df)), cols = date_cols, gridExpand = TRUE, stack = TRUE)
    row + nrow(df) + 3L
  }
  # Imagens geradas a partir dos mesmos dados das tabelas, sem dependencia de navegador.
  plot_dir <- tempfile('mevaz_report_'); dir.create(plot_dir)
  on.exit(unlink(plot_dir, recursive = TRUE), add = TRUE)
  picture <- function(sheet, row, draw, height = 3.1) {
    path <- tempfile('chart_', tmpdir = plot_dir, fileext = '.png')
    grDevices::png(path, width = 1500, height = round(height * 170), res = 170, type = 'cairo')
    tryCatch({
      graphics::par(mar = c(4.4, 5, 2.8, 1.3), family = 'sans', col.axis = '#527165', col.lab = '#243D35', fg = '#527165')
      draw()
    }, finally = grDevices::dev.off())
    openxlsx::insertImage(wb, sheet, path, startRow = row, startCol = 1,
      width = 10.1, height = height, units = 'in')
  }
  blank_plot <- function(message) { graphics::plot.new(); graphics::text(.5, .5, message, col = '#527165') }
  impact_chart <- function() {
    graphics::par(mfrow = c(1, 3), mar = c(4, 8, 3, 1), cex = .75)
    for (q in guarantees) {
      df <- impacts[[q]]
      if (is.null(df) || !nrow(df)) { blank_plot(paste(q, if (is.null(before)) '— referência indisponível' else '— sem alteração')); next }
      df <- head(df[order(abs(df$Diferenca), decreasing = TRUE), ], 6)
      df <- df[rev(seq_len(nrow(df))), ]
      graphics::barplot(df$Diferenca, names.arg = abbreviate(df$Reservatorio, 22), horiz = TRUE, las = 1,
        col = ifelse(df$Diferenca < 0, '#C85E55', '#00793C'), border = NA, main = q, xlab = 'Diferença (m³/s)')
      graphics::abline(v = 0, col = '#527165')
    }
  }
  show_value <- function(df, column, unit = '') {
    value <- df[[column]]
    if (length(value) != 1L || is.na(value)) return('Não disponível')
    if (is.numeric(value)) paste0(results_number(value), unit) else as.character(value)
  }
  create('Resumo', 'SÍNTESE DA INCLUSÃO DO NOVO AÇUDE',
    paste0(show_value(general, 'Reservatorio'), '  •  Código ', new_id, '  •  Exportação: ', format(Sys.time(), '%d/%m/%Y %H:%M')))
  merge_text('Resumo', 'IDENTIFICAÇÃO E CARACTERÍSTICAS', 6, style = 'section', height = 25)
  labels <- c('Rio / curso d’água', 'Região hidrográfica', 'Área total da bacia', 'Área incremental',
    'Capacidade do açude', 'Cota do sangradouro', 'Modelo de regionalização', 'Localização (longitude / latitude)')
  values <- c(show_value(general, 'Rio_Barrado'), show_value(general, 'Regiao_Hidrografica'),
    show_value(general, 'Bacia_Hidrografica_km2', ' km²'), show_value(general, 'Area_nao_Controlada_km2', ' km²'),
    show_value(general, 'Capacidade_hm3', ' hm³'), show_value(metadata, 'COTA_VERT_M', ' m'),
    show_value(general, 'Metodo'), paste(show_value(metadata, 'LONG'), '/', show_value(metadata, 'LAT')))
  for (i in seq_along(labels)) {
    row <- 8 + (i - 1) %/% 2 * 3; from <- if (i %% 2 == 1) 1 else 7
    merge_text('Resumo', labels[i], row, from, from + 5, 'label', 18)
    merge_text('Resumo', values[i], row + 1, from, from + 5, 'value', 27)
  }
  merge_text('Resumo', 'VAZÕES REGULARIZADAS DO NOVO AÇUDE', 21, style = 'section', height = 25)
  for (i in seq_along(guarantees)) {
    from <- (i - 1) * 4 + 1; q <- guarantees[i]
    merge_text('Resumo', paste(q, '• garantia de', paste0(sub('Q', '', q), '%')), 23, from, from + 3, 'value', 22)
    value <- general[[q]]
    merge_text('Resumo', if (length(value) == 1 && is.finite(value)) value else 'Não disponível',
      24, from, from + 3, 'card', 50)
  }
  merge_text('Resumo', 'IMPACTOS NOS RESERVATÓRIOS EXISTENTES', 27, style = 'section', height = 25)
  counts <- data.frame(Garantia = guarantees,
    'Com alteração' = vapply(impacts, function(x) if (is.null(before)) NA_integer_ else nrow(x), integer(1)),
    'Com redução' = vapply(impacts, function(x) if (is.null(before)) NA_integer_ else sum(x$Diferenca < 0), integer(1)),
    'Com aumento' = vapply(impacts, function(x) if (is.null(before)) NA_integer_ else sum(x$Diferenca > 0), integer(1)), check.names = FALSE)
  table('Resumo', counts, 29)
  openxlsx::addStyle(wb, 'Resumo', openxlsx::createStyle(numFmt = '0'), rows = 30:32, cols = 2:4, gridExpand = TRUE, stack = TRUE)
  openxlsx::setColWidths(wb, 'Resumo', cols = 1:12, widths = 12)
  # Contagens compactas em quatro blocos de tres colunas para evitar cabecalhos apertados.
  # A tabela anterior usa quatro colunas; sua largura segue os rotulos completos.
  for (r in 29:32) {
    vals <- if (r == 29) names(counts) else as.list(counts[r - 29, ])
    openxlsx::deleteData(wb, 'Resumo', cols = 1:4, rows = r, gridExpand = TRUE)
    for (j in 1:4) merge_text('Resumo', vals[[j]], r, (j - 1)*3 + 1, j*3,
      if (r == 29) 'section' else 'value', if (r == 29) 30 else 23)
  }
  merge_text('Resumo', if (is.null(before)) 'Referência anterior indisponível: não é possível calcular os impactos.' else
    'Contagens por garantia; o mesmo reservatório pode aparecer em mais de uma. O novo açude não possui cenário anterior.', 34, height = 30)
  picture('Resumo', 36, impact_chart, height = 2.7)
  merge_text('Resumo', 'Maiores alterações por garantia • vermelho: redução • verde: aumento. Detalhamento na aba Impactos na rede.', 51, height = 28)
  openxlsx::pageSetup(wb, 'Resumo', fitToWidth = TRUE, fitToHeight = TRUE, left = .3, right = .3, top = .4, bottom = .4)

  create('Hidrologia do novo açude', 'HIDROLOGIA DO NOVO AÇUDE',
    'Indicadores da bacia incremental e balanço simulado. Resultados do método de regionalização escolhido.')
  merge_text('Hidrologia do novo açude', 'BACIA INCREMENTAL', 6, style = 'section', height = 25)
  hydro <- if (is.data.frame(basin$Selec) && new_id %in% rownames(basin$Selec)) basin$Selec[new_id, , drop = FALSE] else NULL
  fields <- c(Prec_media = 'Precipitação média (mm/ano)', Deflu_medio_mm_ano = 'Deflúvio médio (mm/ano)',
    Deflu_medio_hm3_ano = 'Deflúvio médio (hm³/ano)', CE = 'Coeficiente de escoamento (adimensional)', CV = 'Variabilidade anual do deflúvio — CV')
  for (i in seq_along(fields)) {
    merge_text('Hidrologia do novo açude', unname(fields[i]), 8 + i*2, 1, 7, 'label', 22)
    merge_text('Hidrologia do novo açude', show_value(hydro, names(fields)[i]), 8 + i*2, 8, 12, 'value', 22)
  }
  merge_text('Hidrologia do novo açude', 'BALANÇO POR GARANTIA', 21, style = 'section', height = 25)
  balance_fields <- c(Afluencia_hm3_ano = 'Afluência (hm³/ano)', Q9X_l_s = 'Vazão regularizada (m³/s)',
    Regularizado_hm3_ano = 'Retirada (hm³/ano)', Vertido_hm3_ano = 'Vertimento (hm³/ano)',
    Evaporado_hm3_ano = 'Evaporação (hm³/ano)')
  balances <- do.call(rbind, lapply(guarantees, function(q) {
    df <- balance$Selec[[q]]
    vals <- lapply(names(balance_fields), function(field) {
      if (!is.data.frame(df) || !new_id %in% rownames(df) || !field %in% names(df)) return(NA_real_)
      as.numeric(df[new_id, field]) / if (field == 'Q9X_l_s') 1000 else 1
    })
    names(vals) <- unname(balance_fields)
    data.frame(Garantia = q, vals, check.names = FALSE)
  }))
  table('Hidrologia do novo açude', balances, 23)
  openxlsx::setColWidths(wb, 'Hidrologia do novo açude', cols = 1:6, widths = 23)
  merge_text('Hidrologia do novo açude', 'Células vazias: resultado indisponível. Valores do balanço original, com vazões convertidas para m³/s.', 29, height = 28)
  merge_text('Hidrologia do novo açude', 'PARÂMETROS DO MODELO', 31, style = 'section', height = 25)
  params <- c('SAT', 'PES', 'CREC', 'K')
  table('Hidrologia do novo açude', data.frame(Parâmetro = params,
    Valor = vapply(params, function(x) show_value(hydro, x), character(1))), 33)
  merge_text('Hidrologia do novo açude', 'Parâmetros conforme o modelo de regionalização; podem não se aplicar ao Multimodelo. CE e CV são adimensionais.', 40, height = 30)
  picture('Hidrologia do novo açude', 43, function() {
    df <- new_series$Q95
    if (is.null(df)) { blank_plot('Sazonalidade indisponível para Q95'); return() }
    s <- prepare_seasonal_results(df, c('Aflu_m3s', 'Ret_m3s', 'Ver_m3s'))
    y <- matrix(s$Media, ncol = 3)
    if (!any(is.finite(y))) { blank_plot('Sazonalidade indisponível'); return() }
    graphics::matplot(1:12, y, type = 'o', pch = 16, lty = 1, col = c('#2471A3','#00793C','#B56912'),
      xaxt = 'n', xlab = 'Mês do ano', ylab = 'Vazão média (m³/s)', main = 'Sazonalidade das vazões — Q95')
    graphics::axis(1, 1:12, results_month_labels)
    graphics::legend('topright', c('Afluência','Retirada atendida','Vertimento'), col = c('#2471A3','#00793C','#B56912'), lty = 1, bty = 'n', cex = .8)
  })
  picture('Hidrologia do novo açude', 63, function() {
    curves <- lapply(new_series, function(df) if (!is.null(df)) tryCatch(prepare_inflow_duration(df), error=function(e) NULL) else NULL)
    vals <- unlist(lapply(curves, function(x) x$Vazao))
    if (!length(vals)) { blank_plot('Permanência das afluências indisponível'); return() }
    graphics::plot(NA, xlim = c(0,100), ylim = range(c(0, vals)), xlab = 'Permanência estimada (%)',
      ylab = 'Afluência mensal (m³/s)', main = 'Permanência das afluências — novo açude')
    for (i in 1:3) if (!is.null(curves[[i]])) graphics::lines(curves[[i]]$Permanencia, curves[[i]]$Vazao, col = c('#2471A3','#00793C','#B56912')[i], lty = i)
    graphics::legend('topright', guarantees, col = c('#2471A3','#00793C','#B56912'), lty = 1:3, bty = 'n')
  })
  merge_text('Hidrologia do novo açude', 'Gráficos: todos os meses disponíveis. Permanência pela posição m/(n+1); não equivale à garantia de atendimento.', 83, height = 28)

  create('Impactos na rede', 'IMPACTOS NA REDE EXISTENTE',
    'Somente reservatórios com alteração na vazão regularizada • comparação depois − antes • Q90, Q95 e Q98.', columns = 10)
  picture('Impactos na rede', 7, impact_chart)
  merge_text('Impactos na rede', 'Métodos e vazões de referência podem mudar entre cenários; a comparação reúne esses efeitos. Percentual vazio quando a vazão anterior é zero.', 27, to = 10, height = 40)
  if (!is.null(all_impacts) && nrow(all_impacts)) {
    names(all_impacts) <- c('Garantia','Código','Reservatório','Modelo anterior','Modelo após inclusão',
      'Antes (m³/s)','Após inclusão (m³/s)','Diferença (m³/s)','Variação (%)')
    table('Impactos na rede', all_impacts, 30, filter = TRUE)
  } else merge_text('Impactos na rede', if (is.null(before)) 'Referência anterior indisponível.' else 'Nenhuma alteração na vazão regularizada foi identificada.', 30, to = 10)
  openxlsx::setColWidths(wb, 'Impactos na rede', cols = 1:9, widths = c(13,12,32,23,23,19,19,19,18))
  connected <- setdiff(results_connected_ids(after$reservoirs, new_id), new_id)
  missing_reference <- if (is.null(before)) connected else setdiff(connected,
    before$general$ID[apply(before$general[guarantees], 1, function(x) all(is.finite(x)))])
  end <- 34 + if (is.null(all_impacts)) 0 else nrow(all_impacts)
  merge_text('Impactos na rede', paste0('Desconsideradas diferenças numéricas até 0,00000001 m³/s. ',
    if (length(missing_reference)) paste('Reservatórios sem referência completa, fora das respectivas comparações:', paste(missing_reference,collapse=', ')) else 'Referência disponível para os reservatórios conectados.'), end, to = 10, height = 45)

  create('Curva CAV','CURVA COTA–ÁREA–VOLUME',
    paste0(show_value(general,'Reservatorio'),' • Cota do sangradouro: ',show_value(metadata,'COTA_VERT_M',' m')))
  cav <- tryCatch(openxlsx::read.xlsx(file.path(after_dir,'output','CAVs.xlsx')),error=function(e)NULL)
  if(!is.null(cav) && all(c('ID','COTA','AREA_KM2','VOLUME_M3') %in% names(cav))) cav <- cav[as.character(cav$ID)==new_id,c('COTA','AREA_KM2','VOLUME_M3'),drop=FALSE] else cav <- NULL
  picture('Curva CAV',7,function() {
    if(is.null(cav)||!nrow(cav)){blank_plot('Curva CAV indisponível');return()}
    graphics::par(mfrow=c(1,2),mar=c(4,5,3,1))
    cota <- suppressWarnings(as.numeric(metadata$COTA_VERT_M)); idx<-order(cav$COTA)
    for(variable in c('VOLUME_M3','AREA_KM2')){
      x<-cav[[variable]]/if(variable=='VOLUME_M3')1e6 else 1
      graphics::plot(x[idx],cav$COTA[idx],type='l',col='#00793C',lwd=2,
        xlab=if(variable=='VOLUME_M3')'Volume (hm³)' else 'Área (km²)',ylab='Cota (m)',
        main=if(variable=='VOLUME_M3')'Cota × volume' else 'Cota × área')
      if(length(cota)==1&&is.finite(cota)) graphics::abline(h=cota,col='#C85E55',lty=2)
    }
  },height=3.3)
  merge_text('Curva CAV','Linha tracejada vermelha: cota do sangradouro. Volumes apresentados em hm³ (1 hm³ = 1 milhão de m³).',28,height=30)
  if(!is.null(cav)&&nrow(cav)) {
    cav$VOLUME_M3<-cav$VOLUME_M3/1e6
    names(cav)<-c('Cota (m)','Área (km²)','Volume (hm³)')
    table('Curva CAV',cav,31)
    cota<-suppressWarnings(as.numeric(metadata$COTA_VERT_M))
    if(length(cota)==1&&is.finite(cota)) {
      selected<-which(abs(cav[[1]]-cota)<1e-8)+31L
      if(length(selected)) openxlsx::addStyle(wb,'Curva CAV',styles$section,rows=selected,cols=1:3,gridExpand=TRUE,stack=TRUE)
    }
  } else table('Curva CAV',NULL,31)
  openxlsx::setColWidths(wb,'Curva CAV',cols=1:3,widths=25)
  openxlsx::saveWorkbook(wb,file,overwrite=TRUE)
  invisible(file)
}
