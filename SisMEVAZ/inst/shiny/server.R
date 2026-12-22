# =====================================================================
# MEVAZ - versao Shiny
# server.R  -  Fase 3: reatividade completa, usando os helpers validados na
#              helpers em SisMEVAZ/inst/shiny/R/ e o layout de ui.R.
# =====================================================================

# O Shiny pode reler server.R sem recarregar global.R ou os auxiliares
# em R/. Mantenha a lógica da rede na mesma versão do servidor.
app_dir <- shiny::getShinyOption("appDir")
if (!is.null(app_dir)) {
  for (helper in c("network_summary_helpers.R", "io_helpers.R", "cav_helpers.R"))
    source(file.path(app_dir, "R", helper), local = TRUE, encoding = "UTF-8")
}

server <- function(input, output, session) {

  # =====================================================================
  # Estado do assistente (Fase 2)
  # =====================================================================
  wizard_step <- reactiveVal(1)
  erro_identificacao <- reactiveVal(NULL)
  codigo_digitado <- reactive({
    valor <- input$input_cod
    if (is.null(valor) || is.na(valor)) "" else trimws(as.character(valor))
  })
  # Preserva o texto para validar e fornece um ID inteiro às demais etapas.
  codigo_reservatorio <- reactive({
    texto <- codigo_digitado()
    if (!grepl("^-?[0-9]+$", texto)) return(NA_integer_)
    suppressWarnings(as.integer(texto))
  })
  wizard_branch <- reactiveVal("B")
  ponto_bloqueado <- reactiveVal(FALSE)
  etapas_concluidas <- reactiveVal(rep(FALSE, 7))
  bacia_tracada <- reactiveVal(FALSE)
  results_snapshot <- reactiveVal(NULL)
  confirmed_cav <- reactiveVal(NULL)
  observe({
    shinyjs::toggleState("open_results_button", condition = etapas_concluidas()[7])
  })

  marcar_etapas <- function(etapas, concluida) {
    estado <- isolate(etapas_concluidas())
    estado[etapas] <- concluida
    etapas_concluidas(estado)
  }

  # Alteracoes nas entradas tornam pendentes os resultados que dependem delas.
  observeEvent(list(input$input_cod, input$input_nomeac), {
    erro_identificacao(NULL)
    marcar_etapas(c(1, 3:7), FALSE)
    bacia_tracada(FALSE)
    basin_feedback_msg(NULL)
    network_feedback_msg(NULL)
  }, ignoreInit = TRUE, priority = 100)
  observeEvent(input$input_mod_reg, {
    marcar_etapas(6:7, FALSE)
    model_feedback_msg(NULL)
  }, ignoreInit = TRUE, priority = 100)
  observeEvent(input$input_id_jusante, {
    if (identical(wizard_branch(), "A")) {
      marcar_etapas(4:7, FALSE)
      network_feedback_msg(NULL)
    }
  }, ignoreInit = TRUE, priority = 100)
  observeEvent(input$upload_shapefile_a, {
    if (identical(wizard_branch(), "A")) {
      if (bacia_tracada()) {
        removeNotification("basin-ready")
        leaflet::leafletProxy("map") |> leaflet::clearGroup("bacia") |> leaflet::clearGroup("cascata")
        ponto_bloqueado(FALSE)
      }
      marcar_etapas(3:7, FALSE)
      bacia_tracada(FALSE)
      imported_basin(NULL)
      basin_feedback_msg(NULL)
      network_feedback_msg(NULL)
    }
  }, ignoreInit = TRUE, priority = 100)

  observe({
    shinyjs::toggleState("location_method", condition = !ponto_bloqueado())
    for (id in c("input_lat", "input_lon")) {
      shinyjs::toggleState(id, condition = !ponto_bloqueado() && etapas_concluidas()[1] &&
        wizard_step() == 2 && identical(input$location_method, "coordinates"))
    }
  })

  output$ponto_bloqueado_feedback <- renderUI({
    if (ponto_bloqueado() && wizard_step() == 2) {
      div(class = "alert alert-info", role = "status",
          "Para mudar o ponto, avance até Bacia e selecione “Alterar localização”.")
    }
  })

  output$wizard_step_js <- renderText(as.character(wizard_step()))
  outputOptions(output, "wizard_step_js", suspendWhenHidden = FALSE)

  output$wizard_branch_js <- renderText(if (is.null(wizard_branch())) "" else wizard_branch())
  outputOptions(output, "wizard_branch_js", suspendWhenHidden = FALSE)

  step_labels <- c("1" = "Identificação", "2" = "Localização", "3" = "Bacia",
                   "4" = "Rede", "5" = "Geometria", "6" = "Regionalização", "7" = "Simulação")
  regularized_flows <- reactive({
    if (!all(etapas_concluidas())) return(NULL)
    current <- tryCatch(read_results_snapshot(REDE_RES_TEST), error = function(e) NULL)
    if (is.null(current)) return(NULL)
    reservoir <- current$general[current$general$ID == as.character(codigo_reservatorio()), , drop = FALSE]
    if (nrow(reservoir) != 1L) return(NULL)
    vapply(c("Q90", "Q95", "Q98"), function(q)
      paste0(results_number(reservoir[[q]]), " m³/s"), character(1))
  })
  output$wizard_stage_status <- renderUI({
    concluidas <- etapas_concluidas()
    tags$div(class = "wizard-status", role = "region", `aria-label` = "Andamento das etapas",
      tags$h2(class = "wizard-status-summary", "Progresso",
        tags$span(sprintf("%d de 7", sum(concluidas)), tags$span(class = "visually-hidden", " etapas concluídas"))),
      tags$ol(class = "wizard-status-list", lapply(seq_len(7), function(i) {
        status <- if (concluidas[i]) "Concluída" else "Pendente"
        tags$li(class = paste("wizard-status-item", if (concluidas[i]) "is-complete" else "is-pending",
                             if (wizard_step() == i) "is-current" else ""),
          `aria-current` = if (wizard_step() == i) "step" else NULL,
          tags$span(class = "wizard-status-number", if (concluidas[i]) "✓" else as.character(i), `aria-hidden` = "true"),
          tags$div(class = "wizard-status-content",
            if (concluidas[i]) {
              tags$details(class = "wizard-details", open = if (wizard_step() == i) NA else NULL,
                tags$summary(class = "wizard-status-heading",
                  tags$span(step_labels[[i]]), tags$span(class = "wizard-status-badge", status)),
                if (i == 1) tags$dl(tags$dt("Nome"), tags$dd(input$input_nomeac),
                  tags$dt("Código"), tags$dd(codigo_reservatorio())) else
                if (i == 6) tags$dl(tags$dt("Método"), tags$dd(input$input_mod_reg)) else
                if (i == 7) {
                  flows <- regularized_flows()
                  if (is.null(flows)) tags$p("Consulte os resultados da simulação.") else
                    tags$dl(lapply(names(flows), function(q) tagList(tags$dt(q), tags$dd(flows[[q]]))))
                } else
                if (i == 5) {
                  cav <- confirmed_cav()
                  tagList(tags$dl(
                    tags$dt("Cota do vertedouro"), tags$dd(paste(results_number(cav$cota, 3), "m")),
                    tags$dt("Capacidade"), tags$dd(paste(results_number(cav$capacity_hm3, 3), "hm³")),
                    tags$dt("Área inundada"), tags$dd(paste(results_number(cav$area, 3), "km²"))),
                    tags$button(type = "button", class = "network-link", id = "consult-cav", "Consultar curva CAV"))
                } else
                if (i == 4) network_summary() else
                if (i == 2) tags$dl(
                  tags$dt("Latitude"), tags$dd(paste0(results_number(analysis_results$selected_point$lat, 6), "°")),
                  tags$dt("Longitude"), tags$dd(paste0(results_number(analysis_results$selected_point$lon, 6), "°")),
                  tags$dt("Rio ou curso d’água"), tags$dd(summary_name(analysis_results$drainage_name)),
                  tags$dt("Região hidrográfica"), tags$dd(summary_name(analysis_results$basin_name))
                ) else tags$dl(
                  tags$dt(if (wizard_branch() == "A") "Área importada" else "Área total"),
                  tags$dd(summary_area(analysis_results$containing_sub_basin_area_sq_km)),
                  if (wizard_branch() == "B") tagList(
                    tags$dt("Área incremental",
                      tags$span(class = "mevaz-code-help",
                        tags$button("ⓘ", type = "button", class = "mevaz-info-button",
                          `aria-label` = "O que é área incremental?", `aria-describedby` = "incremental_help"),
                        tags$span(id = "incremental_help", class = "mevaz-help-text", role = "tooltip",
                          "Área que contribui diretamente para o açude, descontadas as bacias dos reservatórios a montante."))),
                    tags$dd(summary_area(analysis_results$intersection_area_sq_km))
                  )
                )
              )
            } else tags$div(class = "wizard-status-heading", tags$span(step_labels[[as.character(i)]]),
                     tags$span(class = "wizard-status-badge", status))
          )
        )
      }))
    )
  })
  output$wizard_progress_label <- renderUI({
    s <- wizard_step()
    tags$div(
      sprintf("Etapa %d/7 — %s", s, step_labels[[as.character(s)]]),
      style = sprintf(
        "text-align:center; font-weight:700; margin-bottom:12px; color:%s; text-transform:uppercase; letter-spacing:0.5px; font-size:13px;",
        FUNCEME_ORANGE
      )
    )
  })

  observe({
    pct <- sum(etapas_concluidas()) / 7 * 100
    shinyjs::runjs(sprintf("document.getElementById('wizard_progress_fill').style.width = '%.1f%%';", pct))
  })

  observe({
    shinyjs::toggleState("basin_method", condition = !ponto_bloqueado())
  })
  observeEvent(input$basin_method, {
    if (!input$basin_method %in% c("A", "B")) return()
    if (ponto_bloqueado()) {
      updateRadioButtons(session, "basin_method", selected = wizard_branch())
      return()
    }
    if (!identical(wizard_branch(), input$basin_method)) {
      marcar_etapas(3:7, FALSE)
      bacia_tracada(FALSE)
      imported_basin(NULL)
      basin_feedback_msg(NULL)
      network_feedback_msg(NULL)
    }
    wizard_branch(input$basin_method)
  })
  observeEvent(input$btn_step2_back, wizard_step(1))
  observeEvent(input$btn_step3_back, wizard_step(2))
  observeEvent(input$btn_step2_next, {
    if (permitir_acao("btn_step2_next")) wizard_step(3)
  })
  observeEvent(input$btn_step3_next, {
    if (!permitir_acao("btn_step3_next")) return()
    wizard_step(4)
    if (wizard_branch() == "B" && !etapas_concluidas()[4]) prepare_automatic_network()
  })
  observeEvent(input$btn_step4_back, wizard_step(3))
  observeEvent(input$btn_step4_next, {
    if (permitir_acao("btn_step4_next")) wizard_step(5)
  })
  observeEvent(input$btn_step5_back, wizard_step(4))
  observeEvent(input$btn_step6_back, wizard_step(5))
  observeEvent(input$btn_step6_next, {
    if (!permitir_acao("btn_step6_next")) return()
    result <- tryCatch(confirm_reservoir_model(
      file.path(REDE_RES_TEST, "input", "Dados_Novos_Reservatorios.xlsx"),
      codigo_reservatorio(), input$input_mod_reg), error = function(e) e)
    if (inherits(result, "error")) {
      marcar_etapas(6:7, FALSE)
      model_feedback_msg(div(class = "alert alert-danger", conditionMessage(result)))
      return()
    }
    model_feedback_msg(NULL)
    marcar_etapas(6, TRUE)
    wizard_step(7)
  })
  observeEvent(input$btn_step7_back, wizard_step(6))

  # =====================================================================
  # Estado de dados do reservatorio (equivalente ao analysis-results-store
  # e as variaveis globais tabela/geo_df do Python)
  # =====================================================================
  analysis_results <- reactiveValues(
    station_code = NULL, basin_name = NULL, drainage_name = NULL,
    selected_point = NULL,  # list(lon=, lat=)
    containing_sub_basin_area_sq_km = NULL, intersection_area_sq_km = NULL
  )
  imported_basin <- reactiveVal(NULL)
  basin_feedback_msg <- reactiveVal(NULL)
  network_feedback_msg <- reactiveVal(NULL)
  model_feedback_msg <- reactiveVal(NULL)
  output$model_feedback <- renderUI(model_feedback_msg())
  output$basin_feedback <- renderUI({
    if (etapas_concluidas()[3]) return(NULL)
    if (wizard_branch() == "A" && !is.null(input$upload_shapefile_a) &&
        !is.null(requisitos_acoes()$import_basin_button)) {
      return(div(class = "alert alert-warning", role = "alert",
                 "Arquivos incompletos ou de bacias diferentes. Confira a seleção."))
    }
    basin_feedback_msg()
  })
  output$basin_action <- renderText({
    if (etapas_concluidas()[3] && bacia_tracada()) "next" else
      if (wizard_branch() == "A") "import" else "trace"
  })
  outputOptions(output, "basin_action", suspendWhenHidden = FALSE)
  output$network_feedback <- renderUI({
    if (!etapas_concluidas()[4]) return(network_feedback_msg())
    if (nrow(req(prepared())$nodes) == 1L) tags$p("O novo açude não possui conexões com a rede consolidada.")
    else tags$p("Confira as conexões no mapa.")
  })
  output$network_action <- renderText({
    if (etapas_concluidas()[4]) "next" else if (wizard_branch() == "A") "prepare" else "retry"
  })
  outputOptions(output, "network_action", suspendWhenHidden = FALSE)
  downstream_id <- reactive({
    value <- input$input_id_jusante
    if (length(value) != 1L || !grepl("^[0-9]+$", value)) return(NA_integer_)
    suppressWarnings(as.integer(value))
  })
  observeEvent(wizard_branch(), {
    if (wizard_branch() != "A") return()
    table <- load_consolidated_reservoirs()
    table <- table[order(table$ACUDE), ]
    choices <- setNames(as.character(table$ID), sprintf("%s (%s)", table$ACUDE, table$ID))
    updateSelectizeInput(session, "input_id_jusante", choices = c("Selecione um reservatório" = "", "Sem reservatório a jusante" = "0", choices),
      selected = "")
  })
  prepared <- reactiveVal(NULL)
  finish_network <- function() {
    view <- tryCatch({
      table <- load_consolidated_reservoirs()
      network <- read_prepared_network(table, file.path(REDE_RES_TEST, "input", "Dados_Novos_Reservatorios.xlsx"))
      network_view(network, codigo_reservatorio(), table, analysis_results$selected_point)
    }, error = identity)
    if (inherits(view, "error")) {
      network_feedback_msg(div(class = "alert alert-danger", conditionMessage(view)))
      return()
    }
    prepared(view)
    network_feedback_msg(NULL)
    marcar_etapas(4, TRUE)

  }
  observeEvent(prepared(), draw_network(leaflet::leafletProxy("map"), prepared()$nodes))
  observeEvent(etapas_concluidas()[4], {
    if (!etapas_concluidas()[4] && !is.null(prepared())) {
      prepared(NULL)
      leaflet::clearGroup(leaflet::leafletProxy("map"), "cascata")
    }
  })
  network_summary <- reactive({
    groups <- req(prepared())$groups
    section <- function(title, reservoirs, collapse = FALSE) {
      label <- sprintf("%s (%d)", title, nrow(reservoirs))
      items <- if (nrow(reservoirs)) tags$ul(class = "mevaz-network-list",
        lapply(seq_len(nrow(reservoirs)), function(i) tags$li(
          tags$button(type = "button", class = "network-link", `data-reservoir` = reservoirs$ID[i],
            sprintf("%s (código %s)", reservoirs$ACUDE[i], reservoirs$ID[i]))))) else tags$p("Nenhum")
      if (collapse) tags$details(tags$summary(label), items) else tagList(tags$strong(label), items)
    }
    div(class = "network-summary",
      section("Montante imediato", groups$immediately_upstream),
      section("Jusante imediato", groups$immediately_downstream),
      if (nrow(groups$all_upstream) > nrow(groups$immediately_upstream))
        section("Todos a montante", groups$all_upstream, TRUE),
      tags$button(type = "button", class = "network-link", `data-network-open` = "true", "Ver esquema"))
  })
  observeEvent(input$show_network, {
    req(etapas_concluidas()[4])
    showModal(modalDialog(title = "Rede de reservatórios", size = "l", easyClose = TRUE,
      tags$p("As setas indicam o sentido do fluxo. Selecione um açude para localizá-lo no mapa."),
      div(class = "network-tools",
        tags$button(type = "button", `data-network-zoom` = "fit", "Rede inteira"),
        tags$button(type = "button", `data-network-zoom` = "center", "Novo açude"),
        tags$button(type = "button", `data-network-zoom` = "out", `aria-label` = "Reduzir", "−"),
        tags$button(type = "button", `data-network-zoom` = "in", `aria-label` = "Ampliar", "+")),
      div(class = "network-scroll", tabindex = "0",
          div(class = "network-frame", network_diagram(prepared()$nodes))),
      footer = modalButton("Fechar")))
  })
  observeEvent(input$network_focus, {
    req(etapas_concluidas()[4])
    nodes <- prepared()$nodes
    i <- match(input$network_focus, nodes$ID)
    req(!is.na(i))
    removeModal()
    if (!is.finite(nodes$lon[i]) || !is.finite(nodes$lat[i])) return(showNotification("Coordenadas indisponíveis."))
    leaflet::leafletProxy("map") |>
      leaflet::setView(nodes$lon[i], nodes$lat[i], 12) |>
      leaflet::addPopups(nodes$lon[i], nodes$lat[i], popup = htmltools::htmlEscape(nodes$ACUDE[i]), group = "cascata")
  })
  output$reservoir_sheet <- renderUI({
    req(wizard_step() %in% 4:7)
    confirmed <- etapas_concluidas()
    rows <- list()
    add_row <- function(label, value) {
      rows[[length(rows) + 1L]] <<- tags$tr(tags$th(label, scope = "row"), tags$td(value))
    }
    if (confirmed[1]) {
      add_row("Nome", input$input_nomeac)
      add_row("Código", as.character(codigo_reservatorio()))
    }
    if (all(confirmed[1:2])) {
      add_row("Rio/curso d’água", summary_name(analysis_results$drainage_name))
      add_row("Região hidrográfica", summary_name(analysis_results$basin_name))
    }
    if (all(confirmed[1:3])) {
      add_row("Área total da bacia", summary_area(analysis_results$containing_sub_basin_area_sq_km))
      add_row("Área incremental", summary_area(analysis_results$intersection_area_sq_km))
    }
    add_row("Rede", if (all(confirmed[1:4])) "Preparada" else "Preparação pendente")
    cav <- confirmed_cav()
    if (all(confirmed[1:5]) && !is.null(cav)) {
      add_row("Cota do vertedouro", paste0(results_number(cav$cota, 3), " m"))
      add_row("Capacidade do açude", paste0(results_number(cav$capacity_hm3, 3), " hm³"))
    }
    if (all(confirmed[1:4]) && confirmed[6]) add_row("Regionalização", input$input_mod_reg)
    if (all(confirmed)) {
      add_row("Simulação", "Concluída")
      flows <- regularized_flows()
      for (q in names(flows)) add_row(q, flows[[q]])
    } else if (wizard_step() == 7) {
      add_row("Simulação", if (all(confirmed[1:6])) "Pronta para executar" else "Aguardando dados confirmados")
    }
    div(class = "mevaz-step-summary mevaz-reservoir-sheet", role = "region", `aria-label` = "Ficha do reservatório",
      tags$p("Ficha do reservatório", class = "mevaz-summary-title"),
      tags$table(tags$tbody(rows))
    )
  })
  session$onSessionEnded(function() {
    for (path in import_directories) unlink(path, recursive = TRUE)
  })
  import_directories <- character()
  tabela_cas_state <- reactiveVal(NULL)  # Tabela_atributos_acudes_Nova (data.frame)
  geo_sf_state <- reactiveVal(NULL)      # new_exut_acudes (sf)
  # TRUE quando o ponto nao esta dentro de nenhuma sub-bacia consolidada, ou
  # seja, o novo reservatorio nao tem jusante (ID_ACJUS = 0). Nesse caso a
  # cascata e legitimamente vazia e o Dados_Novos so tem o novo reservatorio.
  standalone_state <- reactiveVal(FALSE)
  cav_data <- reactiveVal(data.frame(COTA = numeric(0), AREA_KM2 = numeric(0), VOLUME_M3 = numeric(0)))
  selected_cav <- reactiveVal(NULL)
  cav_error <- reactiveVal(NULL)
  cav_file_error <- reactiveVal(NULL)
  clear_cav <- function() {
    marcar_etapas(c(5, 7), FALSE)
    cav_data(data.frame(COTA = numeric(), AREA_KM2 = numeric(), VOLUME_M3 = numeric()))
    selected_cav(NULL)
    confirmed_cav(NULL)
    cav_error(NULL)
    cav_file_error(NULL)
    session$sendCustomMessage("cavValues", list(source = "clear"))
  }
  observeEvent(list(input$input_lat, input$input_lon), {
    if (!ponto_bloqueado() && identical(input$location_method, "coordinates")) marcar_etapas(2:7, FALSE)
  }, ignoreInit = TRUE, priority = 100)

  inteiro_valido <- function(valor) {
    is.numeric(valor) && length(valor) == 1 && is.finite(valor) && abs(valor) <= .Machine$integer.max && valor == trunc(valor)
  }
  coordenadas_validas <- function() {
    lat <- input$input_lat; lon <- input$input_lon
    is.numeric(lat) && length(lat) == 1 && is.finite(lat) && abs(lat) <= 90 &&
      is.numeric(lon) && length(lon) == 1 && is.finite(lon) && abs(lon) <= 180
  }

  # Uma unica regra por acao controla tanto o botao quanto a validacao no servidor.
  requisitos_acoes <- reactive({
    e <- etapas_concluidas()
    localizacao <- if (!e[1]) "Valide a identificação do novo açude na etapa 1." else NULL
    metodo <- if (!is.null(localizacao)) localizacao else
      if (!e[2]) "Escolha o ponto de barramento no mapa ou desenhe o ponto pelas coordenadas." else NULL
    automatico <- if (!is.null(metodo)) metodo else
      if (!identical(wizard_branch(), "B")) "Escolha o traçado automático na etapa 3." else NULL
    importacao <- if (!is.null(metodo)) metodo else
      if (!identical(wizard_branch(), "A")) "Escolha a importação de shapefile na etapa 3." else NULL
    if (is.null(importacao)) {
      upload <- input$upload_shapefile_a
      nomes <- if (is.null(upload)) character() else tolower(upload$name)
      bases <- tools::file_path_sans_ext(nomes[grepl("\\.shp$", nomes)])
      completo <- length(bases) == 1 && all(paste0(bases, c(".shp", ".shx", ".dbf", ".prj")) %in% nomes)
      if (!completo) importacao <- "Selecione os arquivos .shp, .shx, .dbf e .prj de uma única bacia."
    }
    bacia <- if (!is.null(metodo)) metodo else
      if (!e[3] || !bacia_tracada()) "Trace ou importe e confira a bacia na etapa 3." else NULL
    preparacao <- bacia
    cascata <- if (!is.null(preparacao)) preparacao else
      if (!identical(wizard_branch(), "B")) "Escolha o traçado automático na etapa 3." else NULL
    gerar_importacao <- if (!is.null(preparacao)) preparacao else
      if (!identical(wizard_branch(), "A") || is.null(imported_basin())) "Importe e confira a bacia na etapa 3." else
      if (!inteiro_valido(downstream_id()) || !downstream_id() %in% c(0, EXISTING_RESERVOIR_IDS)) {
        "Informe um código a jusante da rede consolidada, ou 0 quando não houver reservatório a jusante."
      } else NULL
    dados <- if (!is.null(preparacao)) preparacao else
      if (!e[4]) "Prepare a rede na etapa 4 antes de continuar." else NULL
    salvar <- if (!is.null(dados)) dados else if (is.null(selected_cav())) "Informe a cota ou a capacidade." else NULL
    cav_pronta <- if (!is.null(dados)) dados else
      if (!e[5]) "Conclua a geometria do reservatório na etapa 5." else NULL
    modelo <- if (!is.null(cav_pronta)) cav_pronta else
      if (is.null(input$input_mod_reg) || !input$input_mod_reg %in% c("KNN", "ML", "Multimodelo")) "Escolha um modelo de regionalização na etapa 6." else NULL
    simulacao <- if (!is.null(modelo)) modelo else
      if (!e[6]) "Confirme o modelo de regionalização na etapa 6 antes de simular." else NULL
    list(submit_button = if (!is.null(localizacao)) localizacao else
           if (wizard_step() != 2 || !identical(input$location_method, "coordinates")) "Escolha ‘Informar coordenadas’ na etapa 2 para localizar o ponto." else
           if (ponto_bloqueado()) "Use o reset para alterar o ponto de barramento." else
             if (!coordenadas_validas()) "Informe latitude e longitude válidas para desenhar o ponto." else NULL,
         btn_step2_next = metodo, btn_step3_next = bacia, import_basin_button = importacao,
         run_r_script = automatico, traca_cascata = cascata, btn_gerar_dados = gerar_importacao,
         btn_step4_next = dados, btn_step5_next = salvar,
         cav_continue = if (!nrow(cav_data())) "Importe uma CAV válida." else dados,
         btn_step6_next = modelo, open_simula_button = simulacao)
  })

  permitir_acao <- function(id) {
    falta <- requisitos_acoes()[[id]]
    if (is.null(falta)) return(TRUE)
    showNotification(falta, type = "warning", duration = 8)
    FALSE
  }
  observe({
    regras <- requisitos_acoes()
    for (id in names(regras)) shinyjs::toggleState(id, condition = is.null(regras[[id]]))
  })
  output$wizard_requirements <- renderUI({
    if (wizard_step() <= 5) return(NULL)
    regras <- requisitos_acoes()
    ids <- switch(as.character(wizard_step()),
      "6" = "btn_step6_next", "7" = "open_simula_button")
    mensagens <- unique(unlist(regras[ids], use.names = FALSE))
    if (length(mensagens)) div(class = "alert alert-info", role = "status",
                              tags$strong("Para continuar:"), tags$ul(lapply(mensagens, tags$li)))
  })
  # Painel de status sempre visivel (equivalente ao 'nearest-point-info' do
  # Python): mostra o ponto usado na selecao e o resultado do ultimo tracado.
  point_feedback_msg <- reactiveVal(NULL)
  output$point_feedback <- renderUI(point_feedback_msg())
  outputOptions(output, "point_feedback", suspendWhenHidden = FALSE)

  status_div <- function(text, color = "#333") {
    div(style = sprintf("text-align:center; font-weight:700; color:%s; margin-top:6px;", color), text)
  }

  reset_reservoir_state <- function() {
    removeNotification("location-distance")
    removeNotification("basin-ready")
    marcar_etapas(2:7, FALSE)
    bacia_tracada(FALSE)
    imported_basin(NULL)
    basin_feedback_msg(NULL)
    network_feedback_msg(NULL)
    ponto_bloqueado(FALSE)
    updateRadioButtons(session, "location_method", selected = "map")
    tabela_cas_state(NULL)
    geo_sf_state(NULL)
    standalone_state(FALSE)
    clear_cav()
    shinyjs::reset("upload_cav_data")
    updateTabsetPanel(session, "cav_tab", selected = "curve")
    analysis_results$station_code <- NULL
    analysis_results$basin_name <- NULL
    analysis_results$drainage_name <- NULL
    analysis_results$selected_point <- NULL
    analysis_results$containing_sub_basin_area_sq_km <- NULL
    analysis_results$intersection_area_sq_km <- NULL
    leaflet::leafletProxy("map") |>
      leaflet::clearGroup("point_markers") |>
      leaflet::clearGroup("bacia") |>
      leaflet::clearGroup("cascata")
  }

  # =====================================================================
  # Etapa 1 — Dados basicos
  # =====================================================================
  output$step1_feedback <- renderUI({
    msg <- erro_identificacao()
    if (!is.null(msg)) div(class = "alert alert-warning", role = "alert", msg)
  })

  observeEvent(input$btn_step1_next, {
    cod <- codigo_reservatorio()
    erro <- if (!nzchar(codigo_digitado())) {
      "Informe o código do reservatório."
    } else if (is.na(cod)) {
      "Código inválido. Digite um número inteiro, sem letras ou casas decimais."
    } else if (cod == 0L) {
      "O código 0 é reservado para indicar ausência de reservatório a jusante."
    } else if (cod %in% EXISTING_RESERVOIR_IDS) {
      sprintf("O código %d já existe. A maioria dos códigos acima de 200 está livre.", cod)
    } else if (is.null(input$input_nomeac) || !nzchar(trimws(input$input_nomeac))) {
      "Informe o nome do reservatório."
    }
    erro_identificacao(erro)
    if (!is.null(erro)) return()
    marcar_etapas(1, TRUE)
    wizard_step(2)
  })

  # =====================================================================
  # Etapa 2 — Localizacao do ponto
  # =====================================================================
  run_point_analysis <- function(lon, lat) {
    res <- comprehensive_point_analysis(lon, lat)
    analysis_results$station_code <- res$station_code
    analysis_results$basin_name <- res$basin_name
    analysis_results$drainage_name <- res$drainage_name
    analysis_results$selected_point <- list(lon = lon, lat = lat)
    marcar_etapas(2, TRUE)
    marcar_etapas(3:7, FALSE)
    bacia_tracada(FALSE)
    res
  }

  # O mapa e a simulação usam o mesmo ponto da drenagem.
  snap_and_show <- function(raw_lon, raw_lat) {
    np <- find_nearest_point(raw_lon, raw_lat)
    snap_lon <- unname(np["lon"]); snap_lat <- unname(np["lat"])
    snap_dist <- unname(np["distance"])
    run_point_analysis(snap_lon, snap_lat)

    leaflet::leafletProxy("map") |>
      leaflet::clearGroup("point_markers") |>
      leaflet::addCircleMarkers(lng = snap_lon, lat = snap_lat, radius = 7, color = "#FF0000",
                                fillColor = "#FF0000", fillOpacity = 1, weight = 1,
                                group = "point_markers") |>
      leaflet::setView(lng = snap_lon, lat = snap_lat, zoom = 13)

    if (snap_dist > 1000) {
      showNotification(sprintf(
        "O curso d’água mais próximo fica a %.0f m do local indicado. Confira o marcador no mapa antes de avançar.",
        snap_dist), id = "location-distance", type = "warning", duration = 9)
    } else {
      removeNotification("location-distance")
    }
    np
  }

  observeEvent(input$submit_button, {
    if (!permitir_acao("submit_button")) return()
    if (ponto_bloqueado()) return()
    lat_v <- input$input_lat; lon_v <- input$input_lon
    if (is.null(lat_v) || is.null(lon_v) || is.na(lat_v) || is.na(lon_v)) {
      showNotification("Favor digitar os valores de latitude e longitude.", type = "warning")
      return()
    }
    withProgress(message = "Selecionando o ponto...", {
      snap_and_show(lon_v, lat_v)
    })
  })

  observeEvent(input$map_click, {
    if (ponto_bloqueado() || !etapas_concluidas()[1] || wizard_step() != 2 ||
        !identical(input$location_method, "map")) return()
    click <- input$map_click
    req(click)
    withProgress(message = "Selecionando o ponto...", {
      # Encaixa (snap) o clique no canal de drenagem mais proximo - o clique
      # bruto quase nunca cai exatamente sobre um canal, e um ponto fora da
      # drenagem gera uma bacia degenerada no tracado. Mesmo encaixe usado
      # em 'Desenhe o Ponto' (find_nearest_point), aplicado tambem ao clique
      # direto no mapa (o Python original nao fazia isso).
      snap_and_show(click$lng, click$lat)
    })
  })

  # =====================================================================
  # Etapas 3 e 4 (B) — tracar bacia, depois preparar a rede
  # =====================================================================
  conferir_bacia <- function(proxy, geometria) {
    limites <- sf::st_bbox(geometria)
    leaflet::fitBounds(proxy, limites[[1]], limites[[2]], limites[[3]], limites[[4]])
    showNotification("Bacia delimitada. Confira o resultado no mapa antes de avançar.",
                     id = "basin-ready", type = "message", duration = 6)
  }

  observeEvent(input$run_r_script, {
    if (!permitir_acao("run_r_script")) return()
    cod_value <- codigo_reservatorio()
    nomeac_value <- input$input_nomeac
    cod_int <- suppressWarnings(as.integer(cod_value))
    if (is.na(cod_int) || cod_int %in% EXISTING_RESERVOIR_IDS) {
      showNotification("Código do reservatório inválido ou já existente. Volte à etapa 1.", type = "error")
      return()
    }

    sel <- analysis_results$selected_point
    if (is.null(sel)) {
      lat_v <- input$input_lat; lon_v <- input$input_lon
      if (is.null(lat_v) || is.null(lon_v) || is.na(lat_v) || is.na(lon_v)) {
        showNotification("Selecione um ponto no mapa (ou informe latitude/longitude) antes de traçar a bacia.",
                         type = "error", duration = 8)
        return()
      }
      sel <- list(lon = lon_v, lat = lat_v)
    }

    withProgress(message = "Traçando a bacia...", {
      result <- tryCatch({
        marcar_etapas(3:7, FALSE)
        bacia_tracada(FALSE)
        basin_feedback_msg(NULL)
        network_feedback_msg(NULL)
        clear_previous_simulation_data()
        bacia_sf <- trace_bacia_direct(sel$lon, sel$lat)
        ov <- select_containing_and_overlay(bacia_sf, sel$lon, sel$lat)
        # ov nunca e NULL: quando nenhuma sub-bacia consolidada contem o ponto,
        # devolve uma estrutura standalone (novo reservatorio sem jusante),
        # em vez de erro - ver bacia_helpers.R.
        pr <- process_bacia_trace(ov, cod_int, nomeac_value, sel$lon, sel$lat,
                                  TABELA_ATRIBUTOS_BASE, EXUT_ACUDES_SF, sf::st_crs(bacia_sf),
                                  regiao_fallback = analysis_results$basin_name,
                                  rio_barrado_fallback = analysis_results$drainage_name)
        list(pr = pr, bacia_sf = bacia_sf, intersection_geom = ov$intersection_geom,
             standalone = isTRUE(ov$standalone))
      }, error = function(e) e)

      if (inherits(result, "error")) {
        showNotification(paste("Erro ao traçar a bacia:", conditionMessage(result)), type = "error", duration = 10)
        point_feedback_msg(tagList(
          status_div(sprintf("Ponto usado: Latitude: %.6f, Longitude: %.6f", sel$lat, sel$lon), "#333"),
          status_div(paste("Erro ao traçar a bacia:", conditionMessage(result)), "#FF0000")
        ))
        return()
      }

      tabela_cas_state(result$pr$tabela)
      geo_sf_state(result$pr$geo_sf)
      standalone_state(isTRUE(result$standalone))
      ponto_bloqueado(TRUE)
      bacia_tracada(TRUE)
      marcar_etapas(3, TRUE)
      analysis_results$containing_sub_basin_area_sq_km <- result$pr$bacia_area
      analysis_results$intersection_area_sq_km <- result$pr$intersection_area

      # Desenha a bacia tracada (verde) e, por cima, a bacia INCREMENTAL em
      # amarelo fluorescente (intersecao da bacia com o sub-bacia que contem o
      # ponto) - identico ao Python: bacia rgba(0,255,0,0.2) + intersecao
      # rgba(255,255,0,0.2). E a area que o novo reservatorio "recorta" do
      # sub-bacia a jusante.
      bacia_ll <- sf::st_transform(result$bacia_sf, 4326)
      proxy <- leaflet::leafletProxy("map") |>
        leaflet::clearGroup("bacia") |>
        leaflet::addPolygons(data = bacia_ll, color = "green", weight = 2,
                             fillOpacity = 0.2, fillColor = "green", group = "bacia")

      # Desenha sempre a bacia incremental em amarelo - tambem no caso
      # standalone, onde ela e a bacia tracada MENOS as sub-bacias dos
      # reservatorios a montante contidas nela (so coincide com o verde
      # quando nao ha nenhum montante dentro da bacia).
      inter_geom <- result$intersection_geom
      inter_ll <- tryCatch({
        if (is.null(inter_geom) ||
            length(inter_geom) == 0 || all(sf::st_is_empty(inter_geom))) {
          NULL
        } else {
          poly <- suppressWarnings(sf::st_collection_extract(inter_geom, "POLYGON"))
          sf::st_transform(poly, 4326)
        }
      }, error = function(e) NULL)

      if (!is.null(inter_ll) && length(inter_ll) > 0) {
        proxy <- proxy |>
          leaflet::addPolygons(data = inter_ll, color = "#CCCC00", weight = 2,
                               fillOpacity = 0.45, fillColor = "#FFFF00", group = "bacia")
      }

      conferir_bacia(proxy, bacia_ll)
    })
  })

  prepare_automatic_network <- function() {
    if (!permitir_acao("traca_cascata")) return()
    cod_value <- suppressWarnings(as.integer(codigo_reservatorio()))
    nomeac_value <- input$input_nomeac
    mod_reg_value <- NA_character_

    tabela_cas <- tabela_cas_state()
    if (is.null(tabela_cas)) {
      showNotification("Trace a Bacia antes de traçar a cascata.", type = "error")
      return()
    }

    withProgress(message = "Preparando a rede...", {
      marcar_etapas(4:7, FALSE)
      network_feedback_msg(NULL)
      result <- tryCatch({
        reservoir_table <- load_consolidated_reservoirs()
        analysis <- list(
          station_code = analysis_results$station_code,
          basin_name = analysis_results$basin_name,
          drainage_name = analysis_results$drainage_name,
          containing_sub_basin_area_sq_km = analysis_results$containing_sub_basin_area_sq_km,
          intersection_area_sq_km = analysis_results$intersection_area_sq_km
        )
        sel <- analysis_results$selected_point
        build_dados_novos(cod_value, nomeac_value, NA, mod_reg_value,
                          sel$lon, sel$lat, tabela_cas, reservoir_table, analysis,
                          standalone = isTRUE(standalone_state()))
      }, error = function(e) e)

      if (inherits(result, "error")) {
        network_feedback_msg(div(class = "alert alert-danger", conditionMessage(result)))
        return()
      }
      finish_network()
    })
  }
  observeEvent(input$traca_cascata, prepare_automatic_network())

  observeEvent(input$reset_input_b, {
    clear_previous_simulation_data()
    reset_reservoir_state()
    wizard_step(2)
    showNotification("Escolha o novo local do barramento.", type = "message")
    point_feedback_msg(status_div("Mapa restaurado e dados de teste (shapefiles e Dados_Novos_Reservatorios) apagados.", "#333"))
  })

  # =====================================================================
  # Etapas 3 e 4 (A) — importar bacia, depois preparar os dados
  # =====================================================================
  observeEvent(input$import_basin_button, {
    if (!permitir_acao("import_basin_button")) return()
    marcar_etapas(3:7, FALSE)
    bacia_tracada(FALSE)
    imported_basin(NULL)
    upload <- input$upload_shapefile_a
    result <- tryCatch({
      imported <- prepare_uploaded_basin(upload)
      import_directories <<- c(import_directories, imported$directory)
      imported
    }, error = function(e) e)
    if (inherits(result, "error")) {
      basin_feedback_msg(div(class = "alert alert-danger", conditionMessage(result)))
      return()
    }
    imported_basin(result)
    analysis_results$containing_sub_basin_area_sq_km <- result$area_km2
    analysis_results$intersection_area_sq_km <- NULL
    bacia_tracada(TRUE)
    marcar_etapas(3, TRUE)
    ponto_bloqueado(TRUE)
    basin_feedback_msg(NULL)
    proxy <- leaflet::leafletProxy("map") |>
      leaflet::clearGroup("bacia") |>
      leaflet::addPolygons(data = result$geometry, color = "green", weight = 2,
        fillOpacity = 0.2, fillColor = "green", group = "bacia")
    conferir_bacia(proxy, result$geometry)
  })

  observeEvent(input$btn_gerar_dados, {
    if (!permitir_acao("btn_gerar_dados")) return()
    imported <- imported_basin()
    analysis <- list(station_code = analysis_results$station_code,
      basin_name = analysis_results$basin_name, drainage_name = analysis_results$drainage_name,
      selected_point = analysis_results$selected_point)
    withProgress(message = "Preparando a rede...", {
      marcar_etapas(4:7, FALSE)
      clear_previous_simulation_data()
      result <- tryCatch(generate_dados_novos_option_a(imported$path,
        codigo_reservatorio(), input$input_nomeac, NA_character_, downstream_id(),
        analysis, input$input_lat, input$input_lon), error = function(e) e)
    })
    if (inherits(result, "error")) {
      network_feedback_msg(div(class = "alert alert-danger", conditionMessage(result)))
      return()
    }
    finish_network()
  })

  # =====================================================================
  # Etapa 5 — CAV
  # =====================================================================
  output$download_cav_model <- downloadHandler(
    filename = function() "Modelo_CAV.xlsx", content = write_cav_template)
  output$cav_ready <- renderText(if (nrow(cav_data())) "yes" else "no")
  outputOptions(output, "cav_ready", suspendWhenHidden = FALSE)
  cav_table_widget <- function(df) {
    DT::datatable(df, rownames = FALSE,
      options = list(dom = "t", paging = FALSE, ordering = FALSE, searching = FALSE),
      colnames = c("Cota (m)" = "COTA", "Área (km²)" = "AREA_KM2", "Volume (m³)" = "VOLUME_M3"))
  }
  output$cav_table <- DT::renderDT({
    req(nrow(cav_data()) > 0)
    cav_table_widget(cav_data())
  }, server = FALSE)
  output$input_feedback <- renderUI(cav_file_error())
  output$save_feedback <- renderUI(cav_error())
  output$cav_metrics <- renderUI({
    cav <- selected_cav()
    metric <- function(title, value, unit) div(tags$span(title),
      tags$strong(if (is.null(value)) "—" else paste(results_number(value, 3), unit)))
    div(class = "cav-metrics", role = "status",
      metric("Cota do vertedouro", cav$cota, "m"),
      metric("Capacidade", cav$capacity_hm3, "hm³"),
      metric("Área inundada", cav$area, "km²"))
  })
  output$cav_graph <- plotly::renderPlotly({
    req(nrow(cav_data()) > 0)
    cav_curve_plot(cav_data(), selected_cav()$cota, "volume")
  })
  output$cav_area_graph <- plotly::renderPlotly({
    req(nrow(cav_data()) > 0)
    cav_curve_plot(cav_data(), selected_cav()$cota, "area")
  })

  observeEvent(input$upload_cav_data, {
    req(wizard_step() == 5, etapas_concluidas()[4])
    f <- input$upload_cav_data
    clear_cav()
    result <- tryCatch({
      ext <- tolower(tools::file_ext(f$name))
      df <- if (ext == "csv") utils::read.csv(f$datapath, stringsAsFactors = FALSE,
          blank.lines.skip = FALSE) else if (ext %in% c("xlsx", "xls"))
        as.data.frame(readxl::read_excel(f$datapath)) else stop("Selecione um arquivo CSV, XLSX ou XLS.")
      validate_cav(df)
    }, error = identity)
    if (inherits(result, "error")) {
      cav_file_error(div(class = "alert alert-danger", role = "alert", conditionMessage(result)))
      return()
    }
    cav_data(result)
  }, priority = 110)

  observeEvent(input$cav_continue, {
    if (nrow(cav_data())) updateTabsetPanel(session, "cav_tab", selected = "capacity")
  })
  observeEvent(input$cav_return, updateTabsetPanel(session, "cav_tab", selected = "curve"))
  observeEvent(input$cav_tab, session$sendCustomMessage("cavTable", input$cav_tab == "curve"))

  observeEvent(input$cav_edit, {
    req(wizard_step() == 5, nrow(cav_data()) > 0)
    edit <- input$cav_edit
    req(edit$field %in% c("level", "capacity", "graph"))
    text <- trimws(as.character(edit$value))
    value <- suppressWarnings(as.numeric(sub(",", ".", text, fixed = TRUE)))
    result <- tryCatch(cav_selection(cav_data(), edit$field, value), error = identity)
    marcar_etapas(c(5, 7), FALSE)
    confirmed_cav(NULL)
    cav_error(NULL)
    if (inherits(result, "error")) {
      if (nzchar(text)) cav_error(div(class = "alert alert-warning", role = "alert", conditionMessage(result)))
      result <- NULL
    }
    selected_cav(result)
    session$sendCustomMessage("cavValues", list(source = edit$field, level = result$cota,
      capacity = result$capacity_hm3, serial = edit$serial))
    if (edit$field == "graph" && !is.null(result)) updateTabsetPanel(session, "cav_tab", selected = "capacity")
  }, priority = 100)

  observeEvent(input$btn_step5_next, {
    req(wizard_step() == 5)
    if (!permitir_acao("btn_step5_next")) return()
    result <- tryCatch(save_cav(codigo_reservatorio(), selected_cav()$cota, cav_data()), error = identity)
    if (inherits(result, "error")) {
      cav_error(div(class = "alert alert-danger", role = "alert", conditionMessage(result)))
      return()
    }
    confirmed_cav(result)
    cav_error(NULL)
    marcar_etapas(5, TRUE)
    wizard_step(6)
  })

  observeEvent(input$consult_cav, {
    req(etapas_concluidas()[5])
    showModal(modalDialog(title = "Curva Cota-Área-Volume", size = "l", easyClose = TRUE,
      div(class = "mevaz-cav-charts", id = "cav_graph_container",
        div(tags$h6("Cota × Área"), downloadable_plot("saved_area", "310px")),
        div(tags$h6("Cota × Volume"), downloadable_plot("saved_volume", "310px"))),
      tags$details(tags$summary("Consultar tabela CAV"), DT::DTOutput("saved_table")),
      footer = modalButton("Fechar")))
  })
  output$saved_area <- plotly::renderPlotly(cav_curve_plot(cav_data(), req(confirmed_cav())$cota, "area"))
  output$saved_volume <- plotly::renderPlotly(cav_curve_plot(cav_data(), req(confirmed_cav())$cota, "volume"))
  output$saved_table <- DT::renderDT({
    req(confirmed_cav())
    cav_table_widget(cav_data())
  }, server = FALSE)

  # =====================================================================
  # Etapa 7 — Executar Simulacao / Resetar tudo
  # =====================================================================
  observeEvent(input$open_simula_button, {
    if (!permitir_acao("open_simula_button")) return()
    marcar_etapas(7, FALSE)
    withProgress(message = "Executando Simulação MEVAZ...",
                 detail = "Aguarde a conclusão. Mantenha esta janela aberta.", {
      result <- tryCatch({
        ok_modreg <- ensure_simulation_modreg_input()
        if (!ok_modreg$ok) stop(ok_modreg$message)
        prune_orphan_test_shapes()
        run_simulation(file.path(BASE_DIR, "dados"))
        "OK"
      }, error = function(e) e)
    })

    if (inherits(result, "error")) {
      showModal(modalDialog(
        title = "Erro na Simulação",
        conditionMessage(result),
        easyClose = TRUE
      ))
    } else {
      sintese_path <- file.path(REDE_RES_TEST, "output", "sintese", "Sintese.xlsx")
      marcar_etapas(7, file.exists(sintese_path))
      showModal(modalDialog(
        title = "Fim da Simulação",
        if (file.exists(sintese_path)) {
          tagList(
            "Simulação concluída com sucesso.",
            tags$br(), tags$br(),
            downloadButton("download_sintese", "Baixar resultados da rede do Ceará"),
            tags$br(), tags$br(),
            downloadButton("download_inclusion_summary", "Baixar síntese do novo reservatório")
          )
        } else {
          "Simulação concluída, mas o relatório da rede não foi encontrado."
        },
        footer = tagList(
          modalButton("Fechar"),
          if (file.exists(sintese_path)) actionButton("open_results_button_modal", "Resultados", class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    }
  })

  open_results <- function() {
    req(etapas_concluidas()[7])
    loaded <- tryCatch({
      after <- read_results_snapshot(REDE_RES_TEST)
      before <- tryCatch(read_results_snapshot(REDE_RES_CONS), error = function(e) NULL)
      series <- tryCatch(read_results_series(REDE_RES_TEST), error = function(e) NULL)
      before_series <- tryCatch(read_results_series(REDE_RES_CONS), error = function(e) NULL)
      list(after = after, before = before, new_id = as.character(codigo_reservatorio()),
        series = series, before_series = before_series)
    }, error = function(e) e)
    if (inherits(loaded, "error")) {
      showModal(modalDialog(title = "Resultados", "Não foi possível carregar os resultados da simulação.",
        tags$p(conditionMessage(loaded)), footer = modalButton("Fechar")))
      return()
    }
    results_snapshot(loaded)
    showModal(modalDialog(title = "Resultados da simulação MEVAZ", size = "l",
      div(class = "mevaz-results-panel",
        tabsetPanel(
          tabPanel("Novo reservatório", uiOutput("results_new_reservoir")),
          tabPanel("Impactos na rede",
            tags$p("Reservatórios existentes com mudança na vazão regularizada em relação à rede consolidada, para a garantia selecionada."),
            selectInput("results_guarantee", "Garantia de atendimento", choices = c("90% — Q90" = "Q90", "95% — Q95" = "Q95", "98% — Q98" = "Q98")),
            tags$p("As vazões usam o método escolhido para cada reservatório. Confira os métodos antes e depois na tabela. Reservatórios sem resultado anterior disponível não entram na comparação; percentuais com vazão anterior zero não são calculados."),
            downloadable_plot("results_impact_plot", height = "360px"),
            DT::DTOutput("results_impact_table"),
            tags$hr(),
            tags$h4("Mapa dos impactos na rede"),
            tags$p("Localização dos reservatórios existentes da tabela acima, para a garantia selecionada. Vermelho indica redução e verde indica aumento da vazão regularizada. O tamanho do círculo representa a magnitude da diferença em m³/s. Clique para consultar os valores."),
            uiOutput("results_impact_map_info"),
            tags$hr(),
            tags$h4("Volume dos reservatórios existentes antes e depois da inclusão do novo açude"),
            tags$p("Comparação para os reservatórios da tabela acima. Cada cenário usa sua própria vazão regularizada e seu método de regionalização; as curvas reúnem esses efeitos."),
            uiOutput("results_storage_controls"),
            uiOutput("results_storage_comparison_info")
          ),
          tabPanel("Séries da simulação",
            tags$p("Resultados mensais do cenário com o novo reservatório, usando o método de regionalização escolhido para cada reservatório."),
            uiOutput("results_series_controls"),
            uiOutput("results_series_description"),
            tags$p("Selecione o período ou use a faixa abaixo dos gráficos para aproximar um intervalo. Passe o mouse para consultar valores; clique na legenda para ocultar ou mostrar curvas."),
            uiOutput("results_series_charts"),
            tags$hr(),
            tags$h4("Calendário de falhas de atendimento"),
            tags$p("Cada célula representa um mês: verde indica atendimento da vazão de referência; vermelho indica retirada inferior à referência; cinza indica ausência de dados ou mês fora do período. Passe o mouse para consultar a retirada, a referência e o déficit percentual."),
            tags$p("A referência é a vazão regularizada da garantia selecionada em cada cenário, que pode ser diferente antes e depois. O calendário mostra falhas mensais; sua frequência pode diferir da garantia quando o cálculo usa critério anual ou quando o período é recortado."),
            uiOutput("results_failure_calendars"),
            tags$hr(),
            tags$h4("Análises complementares"),
            tags$p("Os gráficos abaixo usam o reservatório, a garantia e o período selecionados nesta aba, no cenário com o novo açude. São resumos dos meses disponíveis, não previsões."),
            tabsetPanel(
              tabPanel("Sazonalidade",
                tags$p("Médias de todos os janeiros, fevereiros e demais meses do período selecionado. O volume é apresentado separadamente das vazões. Meses sem dados ficam em branco; passe o mouse para consultar quantos registros compõem cada média."),
                downloadable_plot("results_seasonal_flows", height = "350px"),
                downloadable_plot("results_seasonal_volume", height = "350px")),
              tabPanel("Permanência das afluências",
                tags$p("Afluências mensais ordenadas da maior para a menor. O eixo horizontal estima o percentual de tempo em que cada vazão é igualada ou superada, pela posição m/(n+1). A curva descreve o período selecionado e não representa a vazão regularizada ou sua garantia de atendimento."),
                uiOutput("results_duration_info"),
                downloadable_plot("results_inflow_duration", height = "400px")),
              tabPanel("Distribuição do armazenamento",
                tags$p("Percentual dos meses com volume ao fim do mês em cada faixa de armazenamento. Apenas valores válidos entram no cálculo; os intervalos se ajustam aos dados selecionados."),
                uiOutput("results_distribution_info"),
                downloadable_plot("results_storage_distribution", height = "400px"))
            )
          )
        )
      ),
      footer = tagList(
        downloadButton("download_results_sintese", "Baixar resultados da rede do Ceará"),
        downloadButton("download_results_inclusion_summary", "Baixar síntese do novo reservatório"),
        modalButton("Fechar")),
      easyClose = TRUE
    ))
  }
  observeEvent(input$open_results_button, open_results())
  observeEvent(input$open_results_button_modal, open_results())

  output$results_new_reservoir <- renderUI({
    req(etapas_concluidas()[7])
    result <- results_snapshot()
    req(result)
    row <- result$after$general[result$after$general$ID == result$new_id, , drop = FALSE]
    if (nrow(row) != 1L) return(div(class = "alert alert-warning", "O novo reservatório não foi encontrado na síntese."))
    tagList(
      tags$h4(row$Reservatorio),
      tags$p(sprintf("Código: %s • Método de regionalização: %s", row$ID, row$Metodo)),
      tags$p(sprintf("Capacidade: %s hm³ • Bacia hidrográfica: %s km²",
        results_number(row$Capacidade_hm3, 2), results_number(row$Bacia_Hidrografica_km2, 2))),
      div(class = "mevaz-results-cards", lapply(c("Q90", "Q95", "Q98"), function(q) {
        div(class = "mevaz-result-card", tags$h5(q),
          div(class = "mevaz-result-value", results_number(row[[q]]), tags$small(" m³/s")),
          tags$p(sprintf("Garantia de atendimento de %s%%", substring(q, 2))))
      })),
      tags$p("Vazão regularizada: retirada calculada pelo modelo para o nível de garantia indicado. O novo reservatório não possui resultado anterior para comparação.")
    )
  })

  results_comparison <- reactive({
    req(etapas_concluidas()[7])
    result <- results_snapshot()
    req(result)
    validate(need(!is.null(result$before), "Os resultados da rede consolidada não estão disponíveis para comparação."))
    guarantee <- input$results_guarantee
    if (is.null(guarantee)) guarantee <- "Q90"
    req(guarantee %in% c("Q90", "Q95", "Q98"))
    compare_results(result$after, result$before, result$new_id, guarantee)
  })

  output$results_impact_table <- DT::renderDT({
    df <- results_comparison()
    validate(need(nrow(df) > 0, "Nenhum reservatório apresentou mudança na vazão regularizada para a garantia selecionada."))
    DT::datatable(df, rownames = FALSE,
      colnames = c("Código", "Reservatório", "Método anterior", "Método simulado", "Antes (m³/s)", "Depois (m³/s)", "Diferença (m³/s)", "Diferença (%)"),
      options = list(pageLength = 10, scrollX = TRUE,
        language = list(search = "Buscar:", lengthMenu = "Mostrar _MENU_ reservatórios", info = "_START_ a _END_ de _TOTAL_ reservatórios", infoEmpty = "Sem reservatórios", zeroRecords = "Nenhum reservatório encontrado", paginate = list(previous = "Anterior", "next" = "Próxima")))) |>
      DT::formatRound(c("Antes", "Depois", "Diferenca"), digits = 3, mark = ".", dec.mark = ",") |>
      DT::formatRound("Percentual", digits = 2, mark = ".", dec.mark = ",")
  })

  output$results_impact_plot <- plotly::renderPlotly({
    df <- results_comparison()
    df <- df[is.finite(df$Diferenca), , drop = FALSE]
    validate(need(nrow(df) > 0, "Nenhum reservatório apresentou mudança na vazão regularizada para a garantia selecionada."))
    df <- df[order(abs(df$Diferenca), decreasing = TRUE), , drop = FALSE]
    # Mantem o grafico legivel; a tabela oferece todos os reservatorios.
    df <- head(df, 15)
    labels <- paste0(df$Reservatorio, " (", df$Codigo, ")")
    plotly::plot_ly(x = df$Diferenca, y = labels, type = "bar", orientation = "h",
      marker = list(color = ifelse(df$Diferenca < 0, "#b33a3a", "#00793C")),
      text = paste0(labels, "<br>Antes: ", round(df$Antes, 3), " m³/s<br>Depois: ", round(df$Depois, 3), " m³/s"),
      hoverinfo = "text+x") |>
      plotly::layout(title = "Variação da vazão regularizada — até 15 maiores diferenças",
        xaxis = list(title = "Diferença (m³/s)", zeroline = TRUE),
        yaxis = list(title = "", autorange = "reversed", automargin = TRUE), margin = list(l = 160))
  })

  results_impact_locations <- reactive({
    prepare_impact_locations(results_comparison(), results_snapshot()$after$reservoirs)
  })

  output$results_impact_map_info <- renderUI({
    locations <- results_impact_locations()
    if (!nrow(locations$data)) return(tags$p("Não há reservatórios com alteração e coordenadas válidas para exibir no mapa."))
    tagList(if (locations$missing > 0) tags$p(sprintf("%d reservatórios da tabela estão sem coordenadas válidas e não aparecem no mapa.", locations$missing)),
      leaflet::leafletOutput("results_impact_map", height = "430px"))
  })

  output$results_impact_map <- leaflet::renderLeaflet({
    locations <- results_impact_locations()
    req(nrow(locations$data) > 0)
    results_impact_map(locations$data)
  })

  output$results_series_controls <- renderUI({
    req(etapas_concluidas()[7])
    result <- results_snapshot()
    req(result)
    if (is.null(result$series)) return(div(class = "alert alert-warning", "As séries temporais desta simulação não estão disponíveis."))
    ids <- results_connected_ids(result$after$reservoirs, result$new_id)
    available <- unique(unlist(lapply(result$series, names), use.names = FALSE))
    reservoirs <- result$after$general
    reservoirs <- reservoirs[reservoirs$ID %in% intersect(ids, available), , drop = FALSE]
    if (!nrow(reservoirs)) return(div(class = "alert alert-warning", "Não há séries disponíveis para os reservatórios desta rede."))
    reservoirs <- reservoirs[order(reservoirs$ID != result$new_id, reservoirs$Reservatorio), , drop = FALSE]
    selected <- reservoirs$ID[1]
    dates <- as.Date(unlist(lapply(result$series$Q90[intersect(reservoirs$ID, names(result$series$Q90))], function(df) as.numeric(as.Date(df$Datas)))), origin = "1970-01-01")
    dates <- dates[!is.na(dates)]
    if (!length(dates)) return(div(class = "alert alert-warning", "As séries não possuem datas disponíveis."))
    period <- range(dates)
    choices <- stats::setNames(reservoirs$ID, paste0(reservoirs$Reservatorio, " (", reservoirs$ID, ")", ifelse(reservoirs$ID == result$new_id, " — Novo", "")))
    tagList(
      fluidRow(
        column(8, selectInput("results_series_reservoir", "Reservatório", choices = choices, selected = selected)),
        column(4, selectInput("results_series_guarantee", "Garantia de atendimento", choices = c("90% — Q90" = "Q90", "95% — Q95" = "Q95", "98% — Q98" = "Q98")))
      ),
      dateRangeInput("results_series_period", "Período", start = period[1], end = period[2], min = period[1], max = period[2], language = "pt-BR", format = "dd/mm/yyyy", separator = " até ", width = "100%"),
      checkboxGroupInput("results_series_variables", "Séries exibidas",
        choices = c("Volume armazenado" = "Vol_fimmes_hm3", "Afluência" = "Aflu_m3s", "Retirada atendida" = "Ret_m3s", "Vertimento" = "Ver_m3s"),
        selected = c("Vol_fimmes_hm3", "Aflu_m3s", "Ret_m3s", "Ver_m3s"), inline = TRUE)
    )
  })

  results_series_data <- reactive({
    req(etapas_concluidas()[7])
    result <- results_snapshot()
    req(result)
    validate(need(!is.null(result$series), "As séries temporais desta simulação não estão disponíveis."))
    req(input$results_series_reservoir, input$results_series_guarantee, input$results_series_period)
    df <- tryCatch(prepare_results_series(result$series, input$results_series_reservoir,
      input$results_series_guarantee, input$results_series_period), error = function(e) e)
    validate(need(!inherits(df, "error"), if (inherits(df, "error")) conditionMessage(df) else ""))
    df
  })

  output$results_series_description <- renderUI({
    df <- results_series_data()
    result <- results_snapshot()
    reservoir <- result$after$general[result$after$general$ID == input$results_series_reservoir, , drop = FALSE]
    req(nrow(reservoir) == 1L)
    tags$p(sprintf("Método: %s • %d registros mensais • %s a %s. O volume é o armazenado ao fim do mês; a retirada é a efetivamente atendida na simulação.",
      reservoir$Metodo, nrow(df), format(min(df$Datas), "%m/%Y"), format(max(df$Datas), "%m/%Y")))
  })

  output$results_series_charts <- renderUI({
    req(etapas_concluidas()[7])
    result <- results_snapshot()
    req(result, result$series)
    variables <- input$results_series_variables
    if (!length(variables)) return(div(class = "alert alert-info", "Selecione pelo menos uma série para visualizar."))
    tagList(
      if ("Vol_fimmes_hm3" %in% variables) tagList(tags$h4("Volume armazenado"), downloadable_plot("results_series_volume", height = "350px")),
      if (any(variables %in% c("Aflu_m3s", "Ret_m3s", "Ver_m3s"))) tagList(tags$h4("Vazões mensais"), downloadable_plot("results_series_flows", height = "400px"))
    )
  })

  output$results_series_volume <- plotly::renderPlotly({
    req("Vol_fimmes_hm3" %in% input$results_series_variables)
    results_time_plot(results_series_data(), "Vol_fimmes_hm3", volume = TRUE)
  })
  output$results_series_flows <- plotly::renderPlotly({
    variables <- intersect(input$results_series_variables, c("Aflu_m3s", "Ret_m3s", "Ver_m3s"))
    req(length(variables) > 0)
    results_time_plot(results_series_data(), variables)
  })

  output$results_seasonal_flows <- plotly::renderPlotly({
    df <- results_series_data()
    validate(need(any(vapply(df[c("Aflu_m3s", "Ret_m3s", "Ver_m3s")],
      function(x) any(is.finite(x) & x >= 0), logical(1))), "Não há vazões válidas no período selecionado."))
    results_seasonal_plot(df)
  })
  output$results_seasonal_volume <- plotly::renderPlotly({
    df <- results_series_data()
    validate(need(any(is.finite(df$Vol_fimmes_hm3) & df$Vol_fimmes_hm3 >= 0), "Não há volumes válidos no período selecionado."))
    results_seasonal_plot(df, volume = TRUE)
  })
  output$results_duration_info <- renderUI({
    df <- results_series_data()
    valid <- is.finite(df$Aflu_m3s) & df$Aflu_m3s >= 0
    tags$p(sprintf("%d meses válidos • %d com afluência zero • %d registros sem valor válido.",
      sum(valid), sum(valid & df$Aflu_m3s == 0, na.rm = TRUE), sum(!valid)))
  })
  output$results_inflow_duration <- plotly::renderPlotly({
    df <- results_series_data()
    validate(need(any(is.finite(df$Aflu_m3s) & df$Aflu_m3s >= 0), "Não há afluências válidas no período selecionado."))
    results_inflow_duration_plot(df)
  })
  output$results_distribution_info <- renderUI({
    df <- results_series_data()
    values <- df$Vol_fimmes_hm3
    values <- values[is.finite(values) & values >= 0]
    if (!length(values)) return(tags$p("Não há volumes válidos no período selecionado."))
    quantiles <- stats::quantile(values, c(.1, .5, .9), names = FALSE)
    tags$p(sprintf("%d meses válidos • %d registros sem valor válido • P10: %s hm³ • Mediana: %s hm³ • P90: %s hm³. P10 e P90 delimitam os 80%% centrais dos valores observados.",
      length(values), nrow(df) - length(values), results_number(quantiles[1]),
      results_number(quantiles[2]), results_number(quantiles[3])))
  })
  output$results_storage_distribution <- plotly::renderPlotly({
    df <- results_series_data()
    validate(need(any(is.finite(df$Vol_fimmes_hm3) & df$Vol_fimmes_hm3 >= 0), "Não há volumes válidos no período selecionado."))
    results_storage_distribution_plot(df)
  })

  results_before_series_data <- reactive({
    req(etapas_concluidas()[7], input$results_series_reservoir,
      input$results_series_guarantee, input$results_series_period)
    result <- results_snapshot()
    req(result)
    if (identical(as.character(input$results_series_reservoir), result$new_id)) {
      return(list(message = "O novo açude não possui cenário anterior. Sua curva está no gráfico de volume armazenado acima."))
    }
    if (is.null(result$before_series)) return(list(message = "As séries do cenário anterior não estão disponíveis."))
    df <- tryCatch(prepare_results_series(result$before_series, input$results_series_reservoir,
      input$results_series_guarantee, input$results_series_period), error = function(e) e)
    if (inherits(df, "error")) return(list(message = paste("Cenário anterior:", conditionMessage(df))))
    list(data = df)
  })

  output$results_storage_controls <- renderUI({
    changed <- results_comparison()
    if (!nrow(changed)) return(tags$p("Não há reservatórios existentes com alteração de vazão para esta garantia."))
    result <- results_snapshot()
    choices <- setNames(changed$Codigo, paste0(changed$Reservatorio, " (", changed$Codigo, ")"))
    dates <- unlist(lapply(result$series[[input$results_guarantee]][changed$Codigo],
      function(df) as.numeric(as.Date(df$Datas))), use.names = FALSE)
    dates <- as.Date(dates[is.finite(dates)], origin = "1970-01-01")
    if (!length(dates)) return(tags$p("As séries de volume não estão disponíveis para esta garantia."))
    period <- range(dates)
    tagList(selectInput("results_storage_reservoir", "Reservatório existente", choices = choices),
      dateRangeInput("results_storage_period", "Período da comparação", start = period[1], end = period[2],
        min = period[1], max = period[2], language = "pt-BR", format = "dd/mm/yyyy", separator = " até "))
  })

  results_storage_comparison_data <- reactive({
    result <- results_snapshot()
    req(result, input$results_storage_reservoir, input$results_storage_period, input$results_guarantee)
    req(input$results_storage_reservoir %in% results_comparison()$Codigo)
    if (is.null(result$before_series)) return(list(message = "As séries do cenário anterior não estão disponíveis."))
    df <- tryCatch({
      before <- prepare_results_series(result$before_series, input$results_storage_reservoir,
        input$results_guarantee, input$results_storage_period)
      after <- prepare_results_series(result$series, input$results_storage_reservoir,
        input$results_guarantee, input$results_storage_period)
      compare_storage_series(before, after)
    }, error = function(e) e)
    if (inherits(df, "error")) return(list(message = conditionMessage(df)))
    list(data = df)
  })

  output$results_storage_comparison_info <- renderUI({
    comparison <- results_storage_comparison_data()
    if (!is.null(comparison$message)) return(div(class = "alert alert-info", comparison$message))
    result <- results_snapshot()
    id <- input$results_storage_reservoir
    method <- function(snapshot) {
      value <- snapshot$general$Metodo[match(id, snapshot$general$ID)]
      if (length(value) != 1L || is.na(value)) "Não disponível" else as.character(value)
    }
    tagList(tags$p(sprintf("Método antes: %s • Método depois: %s • %d meses comparáveis.",
      method(result$before), method(result$after), sum(is.finite(comparison$data$Antes)))),
      downloadable_plot("results_storage_comparison", height = "380px"))
  })

  output$results_storage_comparison <- plotly::renderPlotly({
    comparison <- results_storage_comparison_data()
    req(comparison$data)
    results_storage_comparison_plot(comparison$data)
  })

  results_calendar_data <- reactive({
    current <- results_series_data()
    previous <- results_before_series_data()
    result <- results_snapshot()
    prepare <- function(df, snapshot) {
      if (is.null(snapshot)) return(list(message = "Vazão de referência não disponível."))
      row <- match(input$results_series_reservoir, snapshot$general$ID)
      target <- snapshot$general[[input$results_series_guarantee]][row]
      calendar <- tryCatch(prepare_failure_calendar(df, target, input$results_series_period), error = function(e) e)
      if (inherits(calendar, "error")) list(message = conditionMessage(calendar)) else list(data = calendar)
    }
    list(before = if (!is.null(previous$message)) previous else prepare(previous$data, result$before),
      after = prepare(current, result$after))
  })

  output$results_failure_calendars <- renderUI({
    calendars <- results_calendar_data()
    section <- function(calendar, title, output_id) {
      if (!is.null(calendar$message)) return(tagList(tags$h5(title), tags$p(calendar$message)))
      df <- calendar$data
      valid <- sum(df$Estado != 2L)
      failed <- sum(df$Estado == 1L)
      tagList(tags$h5(title), tags$p(sprintf("Referência: %s m³/s • %d meses com falha em %d meses com dados • %d meses sem dados.",
        results_number(df$Referencia[1]), failed, valid, sum(df$Estado == 2L))),
        downloadable_plot(output_id, height = "440px"))
    }
    tagList(section(calendars$before, "Antes da inclusão", "results_calendar_before"),
      section(calendars$after, "Depois da inclusão", "results_calendar_after"))
  })

  output$results_calendar_before <- plotly::renderPlotly({
    df <- results_calendar_data()$before$data
    req(df)
    results_failure_calendar_plot(df)
  })
  output$results_calendar_after <- plotly::renderPlotly({
    df <- results_calendar_data()$after$data
    req(df)
    results_failure_calendar_plot(df)
  })

  inclusion_download <- function() downloadHandler(
    filename = function() paste0("Sintese_Novo_Reservatorio_", codigo_reservatorio(), ".xlsx"),
    content = function(file) {
      req(etapas_concluidas()[7])
      write_inclusion_summary(file, REDE_RES_TEST, REDE_RES_CONS, codigo_reservatorio())
    }
  )
  output$download_inclusion_summary <- inclusion_download()
  output$download_results_inclusion_summary <- inclusion_download()

  output$download_results_sintese <- downloadHandler(
    filename = function() "Resultados_Rede_Ceara.xlsx",
    content = function(file) {
      req(etapas_concluidas()[7])
      file.copy(file.path(REDE_RES_TEST, "output", "sintese", "Sintese.xlsx"), file, overwrite = TRUE)
    }
  )

  output$download_sintese <- downloadHandler(
    filename = function() "Resultados_Rede_Ceara.xlsx",
    content = function(file) {
      req(etapas_concluidas()[7])
      file.copy(file.path(REDE_RES_TEST, "output", "sintese", "Sintese.xlsx"), file, overwrite = TRUE)
    }
  )

  observeEvent(input$reset_button, {
    marcar_etapas(1:7, FALSE)
    wizard_step(1)
    wizard_branch("B")
    updateRadioButtons(session, "basin_method", selected = "B")
    clear_previous_simulation_data()
    reset_reservoir_state()
    point_feedback_msg(NULL)
  })

  # =====================================================================
  # Carta e informacoes gerais
  # =====================================================================
  output$info_reservatorios <- renderText({
    paste0(length(EXISTING_RESERVOIR_IDS), " reservatórios já existem na rede consolidada.")
  })

  output$map <- leaflet::renderLeaflet({
    leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE)) |>
      # OpenStreetMap como unico fundo; o controle abaixo permite alternar
      # apenas as camadas de drenagem e regioes hidrograficas.
      leaflet::addProviderTiles(leaflet::providers$OpenStreetMap, group = "OpenStreetMap") |>
      leaflet::setView(lng = CENTER_LON, lat = CENTER_LAT, zoom = 7) |>
      leaflet::addPolygons(
        data = BASINS_SF,
        weight = 1,
        color = FUNCEME_GREEN,
        fillColor = FUNCEME_GREEN,
        fillOpacity = 0.05,
        group = "Regiões hidrográficas"
      ) |>
      leaflet::addPolylines(
        data = VETOR_RIOS_LL,
        color = "#1E90FF", weight = 1.2, opacity = 0.75,
        group = "Rede de drenagem"
      ) |>
      leaflet::addMapPane("named-rivers", zIndex = 450) |>
      leaflet::addPolylines(
        data = NAMED_DRAINAGE_LL,
        # Camada transparente para consulta dos nomes ao passar o mouse.
        color = "#008a87", weight = 8, opacity = 0,
        options = leaflet::pathOptions(pane = "named-rivers"),
        label = ~as.character(river_name),
        labelOptions = leaflet::labelOptions(direction = "auto"),
        group = "Rios com nome cadastrado"
      ) |>
      leaflet::addMapPane("monitored-reservoirs", zIndex = 460) |>
      leaflet::addPolygons(
        data = MONITORED_RESERVOIRS_SF,
        color = "#1769aa", weight = 1.5,
        fillColor = "#52b5e5", fillOpacity = 0.5,
        options = leaflet::pathOptions(pane = "monitored-reservoirs"),
        label = ~paste0(DESCRICA2, " (", IDENTIFI10, ")"),
        popup = ~paste0(
          "<strong>", htmltools::htmlEscape(as.character(DESCRICA2)), "</strong>",
          "<br>Código: ", htmltools::htmlEscape(as.character(IDENTIFI10)),
          "<br>Rio/curso d’água: ", htmltools::htmlEscape(as.character(RIORIACH1)),
          "<br>Bacia hidrográfica: ", htmltools::htmlEscape(as.character(BACIA8))
        ),
        group = "Reservatórios monitorados"
      ) |>
      leaflet::addLayersControl(
        overlayGroups = c("Rede de drenagem", "Reservatórios monitorados", "Regiões hidrográficas"),
        options = leaflet::layersControlOptions(collapsed = TRUE)
      ) |>
      leaflet::groupOptions("Rede de drenagem", zoomLevels = 9:18) |>
      leaflet::groupOptions("Rios com nome cadastrado", zoomLevels = 9:18) |>
      htmlwidgets::onRender("function(el, x) {
        // Aguarda a primeira pintura das camadas antes de liberar o mapa.
        window.requestAnimationFrame(function() {
          window.requestAnimationFrame(function() {
            var loading = document.getElementById('map-loading');
            if (loading) loading.remove();
          });
        });
      }")
  })
}
