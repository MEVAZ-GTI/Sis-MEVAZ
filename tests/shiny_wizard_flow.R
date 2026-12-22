# Execute na raiz: Rscript tests/shiny_wizard_flow.R
# Dados de teste ficam em tempdir(); nao inicia global.R nem altera dados reais.
suppressPackageStartupMessages({ library(shiny); library(sf); library(leaflet); library(DT); library(plotly) })
sf::sf_use_s2(FALSE)
for (f in list.files('SisMEVAZ/inst/shiny/R', pattern='\\.R$', full.names=TRUE)) source(f)
for (e in parse('SisMEVAZ/inst/shiny/global.R')) {
  if (is.call(e) && identical(e[[1]],as.name('<-')) && as.character(e[[2]])[1] %in% c('step_box','half_button_row')) eval(e)
}
source('SisMEVAZ/inst/shiny/server.R')
run_flow_tests <- function() {
  fixture <- tempfile('mevaz_wizard_test_'); dir.create(fixture)
  on.exit(unlink(fixture,recursive=TRUE))
  options(sass.cache=file.path(fixture,'sass-cache'))
  BASE_DIR <<- fixture
  REDE_RES_TEST <<- file.path(fixture,'test')
  REDE_RES_CONS <<- file.path(fixture,'consolidated')
  WORK_SHAPES_DIR <<- file.path(fixture,'work'); dir.create(WORK_SHAPES_DIR)
  work_shape_path <<- function(filename) file.path(WORK_SHAPES_DIR,filename)
  FUNCEME_ORANGE <<- '#F7941D'
  FUNCEME_GREEN <<- '#00A651'; FUNCEME_TEAL <<- '#12B0A0'; FUNCEME_GREEN_DARK <<- '#00793C'
  CENTER_LON <<- -39; CENTER_LAT <<- -5
  EXISTING_RESERVOIR_IDS <<- 1L
  polygon <- st_sf(BACIA='Teste',geometry=st_sfc(st_polygon(list(matrix(c(-39.1,-5.1,-38.9,-5.1,-38.9,-4.9,-39.1,-4.9,-39.1,-5.1),ncol=2,byrow=TRUE))),crs=4326))
  BASINS_SF <<- polygon; VETOR_RIOS_LL <<- st_cast(st_boundary(polygon),'LINESTRING')
  MONITORED_RESERVOIRS_SF <<- polygon
  MONITORED_RESERVOIRS_SF$DESCRICA2 <<- 'Reservatorio monitorado de teste'
  MONITORED_RESERVOIRS_SF$IDENTIFI10 <<- 1
  MONITORED_RESERVOIRS_SF$RIORIACH1 <<- 'Rio do Teste'
  MONITORED_RESERVOIRS_SF$BACIA8 <<- 'Bacia de teste'
  reference_river <- VETOR_RIOS_LL
  reference_river$TOPONIMIA <- 'Rio do Teste'
  NAMED_DRAINAGE_LL <<- named_river_layer(reference_river)
  unnamed <- reference_river;unnamed$TOPONIMIA <- '0'
  stopifnot(nrow(named_river_layer(rbind(reference_river,unnamed)))==1, summary_name('0')=='Não identificado na base',summary_name('N/A')=='Não identificado na base')
  TABELA_ATRIBUTOS_BASE <<- data.frame(); EXUT_ACUDES_SF <<- polygon
  reservoir <- data.frame(ID=1,ACUDE='Referencia',COTA_VERT_M=20,MODELO_REGIONALIZACAO='KNN',COD_EST_EVAP=1,LONG=-39,LAT=-5,ID_ACJUS=0,REG_HIDRO='Teste',RIO_BARRADO='Teste',AREA_BAC_TOT_KM2=100,AREA_BAC_INC_KM2=100)
  load_consolidated_reservoirs <<- function() reservoir
  write_snapshot <- function(network, include_new=FALSE) {
    out <- file.path(network,'output');dir.create(file.path(out,'sintese'),recursive=TRUE,showWarnings=FALSE)
    rows <- reservoir
    if(include_new) {new <- reservoir;new$ID <- 999;new$ACUDE <- 'Novo';new$ID_ACJUS <- 1;rows <- rbind(rows,new)}
    general <- data.frame(ID=as.character(rows$ID),Reservatorio=rows$ACUDE,Capacidade_hm3=20,Bacia_Hidrografica_km2=100)
    q <- matrix(if(include_new) c(.4,.2,.3,.15,.25,.1) else c(.5,.4,.3),nrow=nrow(rows),dimnames=list(as.character(rows$ID),c('Q90','Q95','Q98')))
    series <- setNames(lapply(colnames(q),function(g) setNames(lapply(rows$ID,function(id) data.frame(Datas=as.Date(c('2020-01-01','2020-02-01')),Aflu_m3s=c(1,2),Ret_m3s=q[as.character(id),g],Ver_m3s=c(0,.1),Vol_fimmes_hm3=c(10,12))),as.character(rows$ID))),colnames(q))
    saveRDS(general,file.path(out,'sintese','DadosGerais.rds'))
    saveRDS(q,file.path(out,'Qgaran_Selec.rds'))
    saveRDS(series,file.path(out,'Resultados_SimulacaoRede_Selec.rds'))
    openxlsx::write.xlsx(rows,file.path(out,'Dados_Reservatorios.xlsx'))
  }
  write_snapshot(REDE_RES_CONS)
  dir.create(file.path(REDE_RES_CONS,'input'),recursive=TRUE)
  openxlsx::write.xlsx(reservoir,file.path(REDE_RES_CONS,'input','Dados_Reservatorios.xlsx'))
  upload_dir <- file.path(fixture,'upload');dir.create(upload_dir)
  shp <- file.path(upload_dir,'basin.shp');st_write(polygon,shp,quiet=TRUE)
  files <- list.files(upload_dir,full.names=TRUE)
  upload <- data.frame(name=basename(files),datapath=files,size=file.info(files)$size,type='application/octet-stream')
  template <- file.path(fixture,'Modelo_CAV.xlsx')
  write_cav_template(template)
  imported_template <- as.data.frame(readxl::read_excel(template))
  stopifnot(identical(names(imported_template),c('COTA','AREA_KM2','VOLUME_M3')),all(vapply(imported_template,is.numeric,logical(1))),isTRUE(all.equal(imported_template,cav_example_data())))
  stopifnot(cav_selection(imported_template,"level",100)$capacity_hm3==.1)
  cav <- data.frame(COTA=c(10,20),AREA_KM2=c(1,2),VOLUME_M3=c(1e6,2e6))
  plot_data <- data.frame(COTA=c(10,20),AREA_KM2=c(.5,.9),VOLUME_M3=c(1e6,2e6))
  for(cota in c(20,10,NA_real_)) {
    volume_plot <- plotly::plotly_build(cav_curve_plot(plot_data,cota,'volume'))
    area_plot <- plotly::plotly_build(cav_curve_plot(plot_data,cota,'area'))
    stopifnot(identical(as.numeric(volume_plot$x$data[[1]]$x),c(1,2)),identical(as.numeric(area_plot$x$data[[1]]$x),c(.5,.9)),area_plot$x$layout$xaxis$title=='Área (km²)')
    for(p in list(volume_plot,area_plot)) {
      stopifnot(identical(as.numeric(p$x$data[[1]]$y),c(10,20)))
      if(is.finite(cota)) stopifnot(p$x$layout$shapes[[1]]$y0==cota) else stopifnot(length(p$x$layout$shapes)==0)
    }
  }
  stopifnot(cav_selection(cav,"level",15)$capacity_hm3==1.5)
  stopifnot(inherits(try(validate_cav(rbind(cav,cav[2,])),silent=TRUE),"try-error"))
  # A importacao valida geometria sem gerar dados ou depender do modelo.
  imported <- prepare_uploaded_basin(upload)
  stopifnot(file.exists(imported$path),!file.exists(file.path(REDE_RES_TEST,'input','Dados_Novos_Reservatorios.xlsx')))
  unlink(imported$directory,recursive=TRUE)
  bad <- upload[!grepl('\\.prj$',upload$name),]
  stopifnot(inherits(tryCatch(prepare_uploaded_basin(bad),error=identity),'error'))
  connections <- data.frame(ID=c('1','2','3','4','5','6'),ACUDE=c('Final','Jusante','Direto A','Direto B','Indireto','Outro ramo'),ID_ACJUS=c('0','1','2','2','3','1'))
  vars <- c('ACUDE','ID_ACJUS')
  path <- file.path(fixture,'prepared-network.xlsx')
  vals <- list('999'=list(ACUDE='Novo',ID_ACJUS='2'),'3'=list(ACUDE='Direto A',ID_ACJUS='999'),'4'=list(ACUDE='Direto B',ID_ACJUS='999'))
  write_dados_novos_transposed(vars,names(vals),function(var,id) vals[[id]][[var]],'ID_ACJUS',path)
  combined <- read_prepared_network(connections,path)
  groups <- network_reservoir_groups(combined,'999')
  stopifnot(setequal(groups$all_upstream$ID,c('3','4','5')),setequal(groups$immediately_upstream$ID,c('3','4')),identical(groups$immediately_downstream$ID,'2'))
  isolated <- data.frame(ID='999',ACUDE='Isolado',ID_ACJUS='0')
  stopifnot(all(vapply(network_reservoir_groups(isolated,'999'),nrow,integer(1))==0))
  cycle <- data.frame(ID=c('999','3','5'),ACUDE=c('Novo','A','B'),ID_ACJUS=c('5','999','3'))
  stopifnot(setequal(network_reservoir_groups(cycle,'999')$all_upstream$ID,c('3','5')))
  state <- new.env();state$fail_trace <- FALSE;state$fail_network <- FALSE;state$models <- character();state$simulations <- 0L
  comprehensive_point_analysis <<- function(...) list(station_code=1,basin_name='Teste',drainage_name='Teste')
  find_nearest_point <<- function(lon,lat) if (lon == -40) c(lon=-39.98,lat=lat,distance=2200) else c(lon=lon,lat=lat,distance=0)
  trace_bacia_direct <<- function(...) {if(state$fail_trace) stop('Falha de teste');polygon}
  select_containing_and_overlay <<- function(...) list(intersection_geom=st_geometry(polygon),standalone=FALSE)
  process_bacia_trace <<- function(...) list(tabela=data.frame(ID=999),geo_sf=polygon,bacia_area=100,intersection_area=40)
  build_dados_novos <<- function(cod_value,nomeac_value,cota_sang_value,mod_reg_value,...) {
    if(state$fail_network) stop('Falha na preparacao')
    state$models <- c(state$models,mod_reg_value)
    vars <- c('ACUDE','COTA_VERT_M','MODELO_REGIONALIZACAO','ID_ACJUS')
    values <- list(ACUDE=nomeac_value,COTA_VERT_M=NA,MODELO_REGIONALIZACAO=mod_reg_value,ID_ACJUS=1)
    write_dados_novos_transposed(vars,as.character(cod_value),function(var,id) values[[var]],c('COTA_VERT_M','ID_ACJUS'),file.path(REDE_RES_TEST,'input','Dados_Novos_Reservatorios.xlsx'))
    list(cascata=data.frame())
  }
  ensure_simulation_modreg_input <<- function() list(ok=TRUE)
  prune_orphan_test_shapes <<- function() invisible()
  run_simulation <<- function(...) {
    state$simulations <- state$simulations+1L
    write_snapshot(REDE_RES_TEST,TRUE)
    d <- file.path(REDE_RES_TEST,'output','sintese');dir.create(d,recursive=TRUE,showWarnings=FALSE)
    full_rows <- data.frame(ID=c(1,999),Nome=c('Referencia','Novo'),Q90=c(.4,.2))
    openxlsx::write.xlsx(setNames(rep(list(full_rows),3),c('KNN','ML','Modelo_Selecionado')),file.path(d,'Sintese.xlsx'))
  }
  cav_file <- file.path(fixture,'cav.csv')
  write.csv(data.frame(COTA=c(10,20),AREA_KM2=c(1,2),VOLUME_M3=c(1e6,2e6)),cav_file,row.names=FALSE)
  network_file <- file.path(REDE_RES_TEST,'input','Dados_Novos_Reservatorios.xlsx')
  cell <- function(variable,id='999') {
    raw <- openxlsx::read.xlsx(network_file,colNames=FALSE,skipEmptyRows=FALSE)
    row <- match(variable,as.character(raw[[1]]))
    header <- match('ID',as.character(raw[[1]]))
    column <- which(vapply(raw,function(x) as.character(x[header]),character(1))==id)
    as.character(raw[[column]][row])
  }
  # Caminho automatico: rede e CAV prontas antes da confirmacao do modelo.
  testServer(server, {
    session$setInputs(input_cod="", input_nomeac="Teste")
    stopifnot(is.null(output$wizard_requirements), is.null(output$step1_feedback))
    session$setInputs(btn_step1_next=1)
    stopifnot(wizard_step()==1, grepl("Informe o código", output$step1_feedback$html))
    session$setInputs(input_cod="abc", btn_step1_next=2)
    stopifnot(wizard_step()==1, grepl("número inteiro", output$step1_feedback$html))
    session$setInputs(input_cod="1.5", btn_step1_next=3)
    stopifnot(wizard_step()==1, grepl("número inteiro", output$step1_feedback$html))
    session$setInputs(input_cod="001", btn_step1_next=4)
    stopifnot(wizard_step()==1, grepl("já existe.*200", output$step1_feedback$html))
    session$setInputs(input_cod="999",input_nomeac=" ")
    stopifnot(is.null(output$step1_feedback))
    session$setInputs(btn_step1_next=5)
    stopifnot(wizard_step()==1, grepl("Informe o nome", output$step1_feedback$html))
    session$setInputs(input_cod="999",input_nomeac='Teste',input_mod_reg='KNN',location_method='map',basin_method='B')
    stopifnot(length(etapas_concluidas())==7,wizard_step()==1)
    stopifnot(grepl('Rio do Teste',output$map,fixed=TRUE),grepl('Reservatorio monitorado de teste',output$map,fixed=TRUE))
    session$setInputs(btn_step1_next=6);stopifnot(wizard_step()==2)
    session$setInputs(map_click=list(lng=-39,lat=-5));stopifnot(etapas_concluidas()[2])
    stopifnot(is.null(output$wizard_requirements), grepl("<details",output$wizard_stage_status$html),
              grepl("Rio ou curso",output$wizard_stage_status$html),grepl("Região hidrográfica",output$wizard_stage_status$html))
    session$setInputs(location_method="coordinates",input_lat=-5,input_lon=-40,submit_button=1)
    open_sections <- function() {
      html <- xml2::read_html(output$wizard_stage_status$html)
      xml2::xml_text(xml2::xml_find_all(html, "//details[@open]/summary/span[1]"))
    }
    stopifnot(analysis_results$selected_point$lon == -39.98,
              identical(open_sections(), "Localização"),
              grepl("-39,980000°",output$wizard_stage_status$html,fixed=TRUE),
              grepl("-5,000000°",output$wizard_stage_status$html,fixed=TRUE))
    session$setInputs(location_method="map",map_click=list(lng=-39,lat=-5))
    stopifnot(analysis_results$selected_point$lon == -39)
    session$setInputs(btn_step2_next=1);stopifnot(wizard_step()==3,!length(open_sections()))
    session$setInputs(traca_cascata=1);stopifnot(length(state$models)==0)
    state$fail_trace <- TRUE;session$setInputs(run_r_script=1)
    stopifnot(!etapas_concluidas()[3],!ponto_bloqueado(),output$basin_action=="trace",is.null(output$wizard_requirements))
    state$fail_trace <- FALSE;session$setInputs(run_r_script=2)
    stopifnot(etapas_concluidas()[3],ponto_bloqueado(),!etapas_concluidas()[4],!file.exists(network_file))
    stopifnot(output$basin_action=="next",grepl('100,00 km²',output$wizard_stage_status$html,fixed=TRUE),grepl('40,00 km²',output$wizard_stage_status$html,fixed=TRUE))
    stopifnot(identical(open_sections(), "Bacia"))
    state$fail_network <- TRUE
    session$setInputs(btn_step3_next=1);stopifnot(wizard_step()==4,output$network_action=="retry")
    session$setInputs(btn_step4_next=1);stopifnot(wizard_step()==4)
    state$fail_network <- TRUE;session$setInputs(traca_cascata=2);stopifnot(!etapas_concluidas()[4])
    state$fail_network <- FALSE
    session$setInputs(btn_step4_back=1)
    session$setInputs(btn_step3_next=2)
    stopifnot(wizard_step()==4,output$network_action=="next")
    stopifnot(etapas_concluidas()[4],is.na(tail(state$models,1)),is.na(cell('MODELO_REGIONALIZACAO')))
    stopifnot(grepl('Jusante imediato (1)',output$wizard_stage_status$html,fixed=TRUE),grepl('Referencia (código 1)',output$wizard_stage_status$html,fixed=TRUE))
    stopifnot(!grepl('Regionalização',output$reservoir_sheet$html),is.null(output$ponto_bloqueado_feedback))
    stopifnot(identical(open_sections(), "Rede"))
    session$setInputs(show_network=1)
    stopifnot(output$network_action=="next",nrow(prepared()$nodes)==2)
    session$setInputs(network_focus="1")
    session$setInputs(btn_step4_next=2);stopifnot(wizard_step()==5)
    session$setInputs(btn_step5_next=1,open_simula_button=1);stopifnot(wizard_step()==5,state$simulations==0)
    session$setInputs(upload_cav_data=list(name='cav.csv',datapath=cav_file))
    session$setInputs(cav_continue=1,cav_tab="capacity")
    session$setInputs(cav_edit=list(field="level",value="21"))
    stopifnot(is.null(selected_cav()),grepl("entre",output$save_feedback$html))
    session$setInputs(cav_edit=list(field="capacity",value="1,5"))
    stopifnot(selected_cav()$cota==15,selected_cav()$area==1.5)
    session$setInputs(btn_step5_next=2)
    stopifnot(wizard_step()==6,as.numeric(cell("COTA_VERT_M"))==15,etapas_concluidas()[5])
    stopifnot(grepl("1,500 hm³",output$wizard_stage_status$html),nchar(output$cav_graph)>0,nchar(output$cav_area_graph)>0)
    session$setInputs(consult_cav=1)
    session$setInputs(btn_step6_back=1)
    session$setInputs(cav_edit=list(field="graph",value=20))
    stopifnot(!etapas_concluidas()[5],selected_cav()$capacity_hm3==2)
    session$setInputs(btn_step5_next=3);stopifnot(wizard_step()==6)
    session$setInputs(input_mod_reg='ML')
    stopifnot(all(etapas_concluidas()[1:5]),!etapas_concluidas()[6],grepl('2,000 hm³',output$reservoir_sheet$html,fixed=TRUE))
    session$setInputs(open_simula_button=2);stopifnot(state$simulations==0)
    # Falha ao gravar o modelo nao libera a simulacao nem invalida rede/CAV.
    stopifnot(file.rename(network_file,paste0(network_file,'.hold')))
    session$setInputs(btn_step6_next=1)
    stopifnot(wizard_step()==6,!etapas_concluidas()[6],all(etapas_concluidas()[1:5]))
    stopifnot(file.rename(paste0(network_file,'.hold'),network_file))
    session$setInputs(btn_step6_next=2)
    stopifnot(wizard_step()==7,all(etapas_concluidas()[1:6]),cell('MODELO_REGIONALIZACAO')=='ML',as.numeric(cell('COTA_VERT_M'))==20)
    session$setInputs(open_simula_button=3);stopifnot(etapas_concluidas()[7],state$simulations==1)
    for (download in c('download_sintese','download_results_sintese',
      'download_inclusion_summary','download_results_inclusion_summary')) {
      downloaded <- output[[download]]
      stopifnot(file.exists(downloaded),file.info(downloaded)$size>1000,
        length(openxlsx::getSheetNames(downloaded))>=3)
      if (download %in% c('download_sintese','download_results_sintese')) stopifnot(
        identical(unname(tools::md5sum(downloaded)),unname(tools::md5sum(
          file.path(REDE_RES_TEST,'output','sintese','Sintese.xlsx')))))
    }
    report <- file.path(fixture, 'inclusao.xlsx')
    write_inclusion_summary(report, REDE_RES_TEST, REDE_RES_CONS, '999')
    stopifnot(identical(openxlsx::getSheetNames(report),c('Resumo','Hidrologia do novo açude',
      'Impactos na rede','Curva CAV')))
    exported_impacts <- openxlsx::read.xlsx(report,sheet='Impactos na rede',startRow=30,check.names=FALSE)
    stopifnot(setequal(exported_impacts$Garantia[1:3],c('Q90','Q95','Q98')),
      all(exported_impacts$Código[1:3]==1))
    archive <- unzip(report,list=TRUE)$Name
    stopifnot(sum(grepl('xl/media/.*png$',archive))==5)
    missing_report <- file.path(fixture,'sem_referencia.xlsx')
    write_inclusion_summary(missing_report,REDE_RES_TEST,file.path(fixture,'ausente'),'999')
    stopifnot(identical(openxlsx::getSheetNames(missing_report),openxlsx::getSheetNames(report)))
    stopifnot(grepl('Q90',output$reservoir_sheet$html,fixed=TRUE),grepl('0,200 m³/s',output$reservoir_sheet$html,fixed=TRUE))
    open_results();session$flushReact()
    stopifnot(grepl('Garantia de atendimento de 90',output$results_new_reservoir$html),nrow(results_comparison())==1)
    session$setInputs(results_series_reservoir='999',results_series_guarantee='Q90',results_series_period=as.Date(c('2020-01-01','2020-02-01')),results_series_variables=c('Vol_fimmes_hm3','Aflu_m3s'))
    stopifnot(nrow(results_series_data())==2,nchar(output$results_series_volume)>0,nchar(output$results_series_flows)>0)
    stopifnot(nchar(output$results_seasonal_flows)>0, nchar(output$results_seasonal_volume)>0,
      nchar(output$results_inflow_duration)>0, nchar(output$results_storage_distribution)>0,
      nchar(output$results_duration_info$html)>0, nchar(output$results_distribution_info$html)>0,
      nrow(results_impact_locations()$data)==1, nchar(output$results_impact_map)>0)
    stopifnot(is.null(results_calendar_data()$before$data), nrow(results_calendar_data()$after$data)==2,
      nchar(output$results_calendar_after)>0)
    session$setInputs(results_guarantee='Q90', results_storage_reservoir='1',
      results_storage_period=as.Date(c('2020-01-01','2020-02-01')))
    stopifnot(nrow(results_storage_comparison_data()$data)==2,
      !grepl('999', output$results_storage_controls$html, fixed=TRUE))
    session$setInputs(results_series_reservoir='1')
    stopifnot(nrow(results_storage_comparison_data()$data)==2,
      nchar(output$results_storage_comparison)>0, nchar(output$results_calendar_before)>0,
      results_calendar_data()$before$data$Referencia[1]==.5,
      results_calendar_data()$after$data$Referencia[1]==.4)
    saved_result <- results_snapshot()
    missing_result <- saved_result; missing_result$before_series <- NULL
    results_snapshot(missing_result); session$flushReact()
    stopifnot(!is.null(results_storage_comparison_data()$message),
      !is.null(results_calendar_data()$before$message), !is.null(results_calendar_data()$after$data),
      nchar(output$results_series_volume)>0)
    results_snapshot(saved_result); session$flushReact()
    stopifnot(identical(open_sections(), "Simulação"),grepl("Q95",output$wizard_stage_status$html))
    stopifnot(grepl('7 de 7',output$wizard_stage_status$html),grepl('Etapa 7/7',output$wizard_progress_label$html))
    session$setInputs(btn_step7_back=1);stopifnot(wizard_step()==6)
    session$setInputs(input_mod_reg='Multimodelo')
    stopifnot(all(etapas_concluidas()[1:5]),!any(etapas_concluidas()[6:7]),!grepl('Q90',output$reservoir_sheet$html),grepl('2,000 hm³',output$reservoir_sheet$html,fixed=TRUE))
    session$setInputs(btn_step6_next=3);stopifnot(cell('MODELO_REGIONALIZACAO')=='Multimodelo')
    session$setInputs(btn_step7_back=2);session$setInputs(btn_step6_back=2);stopifnot(wizard_step()==5)
    session$setInputs(cav_edit=list(field="level",value="10"));stopifnot(!etapas_concluidas()[5],etapas_concluidas()[6])
    session$setInputs(btn_step5_next=4)
    stopifnot(cell('MODELO_REGIONALIZACAO')=='Multimodelo',as.numeric(cell('COTA_VERT_M'))==10)
    session$setInputs(reset_button=1);stopifnot(wizard_step()==1,!any(etapas_concluidas()),!ponto_bloqueado())
    stopifnot(!grepl("<details",output$wizard_stage_status$html),output$basin_action=="trace")
  })
  # Caminho importado: confirmacao tardia muda apenas o modelo do novo acude.
  testServer(server, {
    session$setInputs(input_cod=999,input_nomeac='Importado',input_mod_reg='KNN',location_method='map',basin_method='A')
    session$setInputs(btn_step1_next=1,map_click=list(lng=-39,lat=-5));session$setInputs(btn_step2_next=1)
    session$setInputs(upload_shapefile_a=bad,import_basin_button=1);stopifnot(!etapas_concluidas()[3],output$basin_action=="import")
    session$setInputs(upload_shapefile_a=upload,import_basin_button=2);stopifnot(etapas_concluidas()[3],file.exists(imported_basin()$path))
    stopifnot(output$basin_action=="next",grepl("Área importada",output$wizard_stage_status$html),
              !grepl("Área incremental",output$wizard_stage_status$html))
    session$setInputs(btn_step3_next=1);stopifnot(wizard_step()==4)
    session$setInputs(input_id_jusante=777,btn_gerar_dados=1);stopifnot(!etapas_concluidas()[4])
    session$setInputs(input_id_jusante="1",btn_gerar_dados=2)
    stopifnot(etapas_concluidas()[4],file.exists(imported_basin()$path),is.na(cell('MODELO_REGIONALIZACAO')),cell('MODELO_REGIONALIZACAO','1')=='KNN')
    stopifnot(grepl('Referencia (código 1)',output$wizard_stage_status$html,fixed=TRUE))
    session$setInputs(btn_step4_next=1);stopifnot(wizard_step()==5)
    session$setInputs(upload_cav_data=list(name='cav.csv',datapath=cav_file));session$setInputs(cav_edit=list(field="level",value="20"))
    session$setInputs(btn_step5_next=1);stopifnot(wizard_step()==6)
    before <- openxlsx::read.xlsx(network_file,colNames=FALSE,skipEmptyRows=FALSE)
    cav_hash <- tools::md5sum(file.path(REDE_RES_TEST,'input','CAVs_Novos_Reservatorios.xlsx'))
    session$setInputs(input_mod_reg='ML');session$setInputs(btn_step6_next=1)
    after <- openxlsx::read.xlsx(network_file,colNames=FALSE,skipEmptyRows=FALSE)
    expected <- before;expected[[2]][match('MODELO_REGIONALIZACAO',expected[[1]])] <- 'ML'
    stopifnot(identical(after,expected),cell('MODELO_REGIONALIZACAO','1')=='KNN',identical(cav_hash,tools::md5sum(file.path(REDE_RES_TEST,'input','CAVs_Novos_Reservatorios.xlsx'))))
    stopifnot(wizard_step()==7,all(etapas_concluidas()[1:6]))
    session$setInputs(input_id_jusante="0");stopifnot(etapas_concluidas()[3],!any(etapas_concluidas()[4:7]))
    session$setInputs(btn_gerar_dados=3);stopifnot(etapas_concluidas()[4])
    stopifnot(grepl('Jusante imediato (0)',output$wizard_stage_status$html,fixed=TRUE),is.na(cell('MODELO_REGIONALIZACAO')))
    session$setInputs(reset_input_b=1);stopifnot(wizard_step()==2,etapas_concluidas()[1],codigo_reservatorio()==999,input$input_nomeac=="Importado",!any(etapas_concluidas()[2:7]),is.null(imported_basin()))
  })
  # Verifica as sete caixas e os IDs de entradas no HTML sem iniciar o app.
  ui_env <- new.env(parent=globalenv());sys.source('SisMEVAZ/inst/shiny/ui.R',ui_env)
  html <- as.character(ui_env$ui)
  stopifnot(all(vapply(c("cav_tab","download_cav_model","cav_area_graph","cav_capacity"),grepl,logical(1),x=html)))
  for (i in 1:7) stopifnot(grepl(paste0('Etapa ',i,' —'),html,fixed=TRUE))
  cat('PASS: sete etapas, caminhos automatico/importado, modelo, dependencias, falhas, CAV, simulacao e resets.\n')
}
run_flow_tests()
