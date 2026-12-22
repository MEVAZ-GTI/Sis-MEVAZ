# =====================================================================
# MEVAZ - versao Shiny
# ui.R  -  Assistente de 7 etapas + tema FUNCEME.
#          O server.R controla validacoes, processamento e navegacao.
#
ui <- bslib::page_fluid(
  theme = bslib::bs_theme(
    version = 5,
    primary = FUNCEME_GREEN,
    danger = "#dc3545",
    "border-radius" = "0.5rem"
  ),
  title = "MEVAZ",
  shinyjs::useShinyjs(),
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "funceme_theme.css?v=20261222-progresso-cav"),
    tags$script(src = "cav.js", defer = NA),
    tags$script(src = "network.js", defer = NA),
    tags$script(src = "simulation_timer.js", defer = NA),
    tags$script(src = "plot_download.js?v=20261210", defer = NA)
  ),

  # ---- Cabecalho institucional FUNCEME ----
  tags$div(
    class = "funceme-header",
    tags$div(class = "funceme-logo-badge",
             tags$img(src = "logo_MEVAZ.png", alt = "MEVAZ"),
             tags$img(src = "logo_funceme.png?v=20261106-2", alt = "FUNCEME"),
             tags$img(src = "logo_cogerh.png", alt = "COGERH — Companhia de Gestão dos Recursos Hídricos"),
             tags$img(src = "logo_ceara.png", alt = "Governo do Estado do Ceará")),
    tags$div(
      class = "funceme-header-text",
      tags$p("MEVAZ", class = "funceme-header-title"),
      tags$p("Metodologia para o Cálculo de Vazões — Secretaria dos Recursos Hídricos",
             class = "funceme-header-subtitle"),
      tags$p("Sis-MEVAZ é um assistente de inclusão de novos reservatórios na rede de açudes do Ceará e simulação de seus impactos hidrológicos",
             class = "funceme-header-objective")
    )
  ),

  # Saidas ocultas usadas so para pilotar os conditionalPanel (sempre ativas).
  tags$div(
    style = "display:none;",
    textOutput("wizard_step_js"),
    textOutput("wizard_branch_js"),
    textOutput("cav_ready"),
    textOutput("network_action"),
    textOutput("basin_action")
  ),

  tags$div(
    class = "mevaz-body",
    tags$div(
      class = "mevaz-sidebar",

      # ---- Barra e rotulo de progresso ----
      div(class = "wizard-progress-bar",
         div(id = "wizard_progress_fill", class = "wizard-progress-fill", style = "width: 0%;")
      ),
      uiOutput("wizard_progress_label"),

      # ===== ETAPA 1: Identificacao =====
      step_box("1", "Etapa 1 — Identificação do novo açude",
        div(class = "mevaz-field",
           div(class = "mevaz-code-label",
             tags$label("Código do Novo Reservatório:", class = "mevaz-label", `for` = "input_cod"),
             tags$span(class = "mevaz-code-help",
               tags$button("ⓘ", type = "button", class = "mevaz-info-button",
                 `aria-label` = "Informação sobre código válido", `aria-describedby` = "codigo_help"),
               tags$span(id = "codigo_help", class = "mevaz-help-text", role = "tooltip",
                 "Código válido é um número inteiro ainda não utilizado na rede consolidada de reservatórios. Não use letras, símbolos ou casas decimais.")
             )
           ),
           textInput("input_cod", NULL, value = "", width = "100%")
        ),
        div(class = "mevaz-field",
           tags$label("Nome do Novo Reservatório:", class = "mevaz-label"),
           textInput("input_nomeac", NULL, value = "", width = "100%")
        ),
        uiOutput("step1_feedback"),
        actionButton("btn_step1_next", "Avançar →", class = "btn-primary rounded-pill w-100")
      ),

      # ===== ETAPA 2: Localizacao do ponto =====
      step_box("2", "Etapa 2 — Localização do novo açude",
        div(class = "mevaz-code-label",
          tags$span(class = "mevaz-label", "Local do barramento"),
          tags$span(class = "mevaz-code-help",
            tags$button("ⓘ", type = "button", class = "mevaz-info-button",
              `aria-label` = "Dicas de localização", `aria-describedby` = "location_help"),
            tags$span(id = "location_help", class = "mevaz-help-text", role = "tooltip",
              conditionalPanel("input.location_method == 'map'",
                "Amplie o mapa e clique sobre a linha azul do curso d’água. Para mudar o local, clique novamente."),
              conditionalPanel("input.location_method == 'coordinates'",
                "Use graus decimais. No Ceará, a latitude e a longitude são negativas.")
            )
          )
        ),
        radioButtons("location_method", NULL,
          choices = c("Selecionar no mapa" = "map", "Informar coordenadas" = "coordinates"),
          selected = "map", width = "100%"),
        conditionalPanel(condition = "input.location_method == 'map'",
          tags$p("Clique no mapa no local do barramento.", class = "mevaz-hint")),
        conditionalPanel(condition = "input.location_method == 'coordinates'",
        div(class = "mevaz-field",
           tags$label("Latitude:", class = "mevaz-label"),
           htmltools::tagQuery(numericInput("input_lat", NULL, value = NA, width = "100%"))$
             find("input")$addAttrs(placeholder = "Ex.: -5.123456", step = "any")$allTags()
        ),
        div(class = "mevaz-field",
           tags$label("Longitude:", class = "mevaz-label"),
           htmltools::tagQuery(numericInput("input_lon", NULL, value = NA, width = "100%"))$
             find("input")$addAttrs(placeholder = "Ex.: -39.123456", step = "any")$allTags()
        ),
        actionButton("submit_button", "Localizar ponto", class = "btn-outline-primary rounded-pill w-100 mb-2")
        ),
        half_button_row("btn_step2_back", "← Voltar", "btn_step2_next", "Avançar →")
      ),

      # ===== ETAPA 3: Obter a bacia =====
      step_box("3", "Etapa 3 — Bacia do novo açude",
        div(class = "mevaz-code-label",
          tags$span(class = "mevaz-label", "Obtenção da bacia"),
          tags$span(class = "mevaz-code-help",
            tags$button("ⓘ", type = "button", class = "mevaz-info-button",
              `aria-label` = "Como obter a bacia", `aria-describedby` = "basin_help"),
            tags$span(id = "basin_help", class = "mevaz-help-text", role = "tooltip",
              "O traçado automático usa o relevo e o ponto de barramento. Se já delimitou a bacia, importe o shapefile.")
          )
        ),
        radioButtons("basin_method", NULL,
          choices = c("Traçar automaticamente" = "B", "Importar shapefile" = "A"), selected = "B"),
        conditionalPanel("input.basin_method == 'A'",
          fileInput("upload_shapefile_a", "Arquivo da bacia",
            multiple = TRUE, accept = c(".shp", ".shx", ".dbf", ".prj", ".cpg"),
            buttonLabel = "Procurar...", placeholder = "Nenhum arquivo selecionado"),
          conditionalPanel("output.basin_action != 'next'",
            tags$p("Selecione juntos os arquivos .shp, .shx, .dbf e .prj da mesma bacia.", class = "mevaz-hint"))
        ),
        uiOutput("basin_feedback"),
        conditionalPanel("output.basin_action == 'next'",
          actionButton("reset_input_b", "Alterar localização", icon = icon("arrow-rotate-left"),
            class = "btn-link basin-change", title = "Limpar a bacia e os resultados, mantendo o código e o nome")
        ),
        div(class = "basin-actions",
          actionButton("btn_step3_back", "← Voltar", class = "btn-outline-primary rounded-pill w-100"),
          conditionalPanel("output.basin_action == 'trace'",
            actionButton("run_r_script", "Traçar bacia →", class = "btn-primary rounded-pill w-100")),
          conditionalPanel("output.basin_action == 'import'",
            actionButton("import_basin_button", "Importar bacia →", class = "btn-primary rounded-pill w-100")),
          conditionalPanel("output.basin_action == 'next'",
            actionButton("btn_step3_next", "Avançar →", class = "btn-primary rounded-pill w-100"))
        )
      ),

      # ===== ETAPA 4: Preparacao da rede =====
      step_box("4", "Etapa 4 — Rede de reservatórios",
        conditionalPanel("output.wizard_branch_js == 'A'",
          selectizeInput("input_id_jusante", "Reservatório imediatamente a jusante",
            choices = NULL, options = list(placeholder = "Pesquise por nome ou código"))
        ),
        div(class = "mevaz-code-label",
          uiOutput("network_feedback"),
          conditionalPanel("output.network_action == 'next'",
            tags$span(class = "mevaz-code-help",
              tags$button("ⓘ", type = "button", class = "mevaz-info-button",
                `aria-label` = "Sobre as conexões", `aria-describedby` = "network_help"),
              tags$span(id = "network_help", class = "mevaz-help-text", role = "tooltip",
                "As setas indicam o sentido do fluxo entre os reservatórios. As linhas são esquemáticas e não acompanham o curso dos rios.")))),
        conditionalPanel("output.network_action == 'next'",
          actionButton("show_network", "Ver esquema", icon = icon("diagram-project"),
            class = "btn-outline-primary rounded-pill w-100 mb-2")
        ),
        div(class = "basin-actions",
          actionButton("btn_step4_back", "← Voltar", class = "btn-outline-primary rounded-pill w-100"),
          conditionalPanel("output.network_action == 'retry'",
            actionButton("traca_cascata", "Tentar novamente", class = "btn-primary rounded-pill w-100")),
          conditionalPanel("output.network_action == 'prepare'",
            actionButton("btn_gerar_dados", "Preparar rede →", class = "btn-primary rounded-pill w-100")),
          conditionalPanel("output.network_action == 'next'",
            actionButton("btn_step4_next", "Avançar →", class = "btn-primary rounded-pill w-100"))
        )
      ),

      # ===== ETAPA 5: CAV =====
      step_box("5", "Etapa 5 — Geometria do reservatório",
        tabsetPanel(id = "cav_tab",
          tabPanel("CAV", value = "curve",
            div(class = "mevaz-code-label",
              tags$span(class = "mevaz-label", "Curva Cota-Área-Volume"),
              tags$span(class = "mevaz-code-help",
                tags$button("ⓘ", type = "button", class = "mevaz-info-button",
                  `aria-label` = "Formato da CAV", `aria-describedby` = "cav_help"),
                tags$span(id = "cav_help", class = "mevaz-help-text", role = "tooltip",
                  "Use XLSX, XLS ou CSV. Informe cotas em m, áreas em km² e volumes em m³. No CSV, separe colunas por vírgula e use ponto decimal."))),
            fileInput("upload_cav_data", NULL, accept = c(".csv", ".xlsx", ".xls"),
              buttonLabel = "Selecionar arquivo", placeholder = "Nenhum arquivo", width = "100%"),
            downloadButton("download_cav_model", "Baixar modelo (.xlsx)", class = "btn-link cav-template"),
            uiOutput("input_feedback"),
            half_button_row("btn_step5_back", "← Voltar", "cav_continue", "Capacidade →")),
          tabPanel("Capacidade", value = "capacity",
            conditionalPanel("output.cav_ready != 'yes'",
              tags$p("Importe a curva na aba CAV para calcular a capacidade.", class = "mevaz-hint")),
            conditionalPanel("output.cav_ready == 'yes'",
              tags$p("Informe a cota ou a capacidade. O outro valor é calculado pela curva.", class = "mevaz-hint"),
              tags$label("Cota do vertedouro (m)", `for` = "cav_level", class = "mevaz-label"),
              tags$input(type = "text", inputmode = "decimal", class = "form-control", id = "cav_level", `data-cav-field` = "level"),
              div(class = "cav-swap", `aria-hidden` = "true", "⇅"),
              tags$label("Capacidade (hm³)", `for` = "cav_capacity", class = "mevaz-label"),
              tags$input(type = "text", inputmode = "decimal", class = "form-control", id = "cav_capacity", `data-cav-field` = "capacity"),
              uiOutput("save_feedback")),
            half_button_row("cav_return", "← CAV", "btn_step5_next", "Avançar →"))
        )
      ),

      # ===== ETAPA 6: Modelo de regionalizacao =====
      step_box("6", "Etapa 6 — Modelo de regionalização",
        tags$p("Escolha como estimar as afluências do novo açude a partir das características da bacia.", class = "mevaz-hint"),
        radioButtons("input_mod_reg", "Modelo de regionalização:",
          choices = c("KNN — Similaridade entre bacias" = "KNN", "ML — Modelo linear" = "ML", "Multimodelo — Combinação de KNN\u00a0e\u00a0ML" = "Multimodelo"), selected = "KNN", width = "100%"),
        div(class = "mevaz-model-explanations",
          tags$p(tags$strong("KNN: "), "Transfere os parâmetros do modelo hidrológico da estação de referência com características fisiográficas mais semelhantes às da bacia."),
          tags$p(tags$strong("ML: "), "Estima os parâmetros do modelo hidrológico por relações lineares com as características da bacia e a precipitação média."),
          tags$p(tags$strong("Multimodelo: "), "Utiliza a média das séries de afluência estimadas por KNN e ML.")
        ),
        uiOutput("model_feedback"),
        half_button_row("btn_step6_back", "← Voltar", "btn_step6_next", "Confirmar e avançar →")
      ),

      # ===== ETAPA 7: Simulacao =====
      step_box("7", "Etapa 7 — Simulação e resultados",
        actionButton("open_simula_button", "Executar Simulação MEVAZ", class = "btn-primary rounded-pill w-100 mb-2"),
        actionButton("open_results_button", "Resultados", class = "btn-outline-primary rounded-pill w-100 mb-2"),
        actionButton("btn_step7_back", "← Voltar", class = "btn-outline-primary rounded-pill w-100")
      ),

      uiOutput("wizard_requirements"),
      conditionalPanel("Number(output.wizard_step_js) >= 6",
        tags$details(class = "network-sheet", tags$summary("Ficha do reservatório"), uiOutput("reservoir_sheet"))),
      uiOutput("ponto_bloqueado_feedback"),
      div(class = "wizard-footer",
        uiOutput("wizard_stage_status"),
        actionButton("reset_button", label = NULL, icon = icon("arrow-rotate-left"),
          class = "wizard-reset", title = "Reiniciar e limpar os dados e resultados da simulação",
          `aria-label` = "Reiniciar e limpar os dados e resultados da simulação")
      )
    ),

    # ---- Carta (leaflet) ----
    tags$div(class = "mevaz-map",
      leaflet::leafletOutput("map", height = "100%"),
      conditionalPanel("output.wizard_step_js == '5'", class = "cav-workspace",
        conditionalPanel("output.cav_ready != 'yes'",
          div(class = "mevaz-cav-example",
            tags$h4("Exemplo de arquivo CAV"),
            tags$p("Substitua os valores do modelo pelos dados do seu açude."),
            tags$table(tags$thead(tags$tr(lapply(names(cav_example_data()), tags$th))),
              tags$tbody(lapply(seq_len(nrow(cav_example_data())), function(i)
                tags$tr(lapply(cav_example_data()[i, ], function(v) tags$td(format(v, scientific = FALSE, trim = TRUE))))))),
            tags$small("Cota em metros · Área em km² · Volume em m³"))),
        conditionalPanel("output.cav_ready == 'yes'",
          uiOutput("cav_metrics"),
          div(class = "mevaz-cav-charts",
            div(tags$h6("Cota × Área"), downloadable_plot("cav_area_graph", height = "315px")),
            div(tags$h6("Cota × Volume"), downloadable_plot("cav_graph", height = "315px"))),
          tags$p("Clique em uma curva para definir a cota do vertedouro.", class = "cav-chart-tip"),
          tags$details(id = "cav_table_panel", open = NA,
            tags$summary("Consultar tabela CAV"), DT::DTOutput("cav_table")))
      ),
      conditionalPanel("output.wizard_step_js == '3' && output.basin_action == 'next' && output.wizard_branch_js == 'B'",
        div(class = "basin-legend", tags$span("Bacia total"), tags$span("Área incremental"))),
      conditionalPanel("output.wizard_step_js == '4' && output.network_action == 'next'",
        div(class = "basin-legend network-legend", tags$span("Montante"), tags$span("Novo açude"), tags$span("Jusante"))),
      tags$div(id = "map-loading", class = "mevaz-map-loading",
        role = "status", `aria-live` = "polite",
        tags$div(class = "mevaz-map-loading-card",
          tags$span(class = "mevaz-map-spinner", `aria-hidden` = "true"),
          tags$span("Carregando o mapa...")
        )
      )
    )
  )
)
