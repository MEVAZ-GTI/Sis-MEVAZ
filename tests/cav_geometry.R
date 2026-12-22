# Rscript --vanilla tests/cav_geometry.R
source("SisMEVAZ/inst/shiny/R/cav_helpers.R")
source("SisMEVAZ/inst/shiny/R/io_helpers.R")
REDE_RES_TEST <- tempfile("geometria_")
folder <- file.path(REDE_RES_TEST, "input")
dir.create(folder, recursive = TRUE)
path <- file.path(folder, "Dados_Novos_Reservatorios.xlsx")
openxlsx::write.xlsx(data.frame(key = c("ID","COTA_VERT_M"), new = c(999,NA), other = c(17,80)),
                     path, colNames = FALSE)
curve <- data.frame(COTA = c(103,104,105), AREA_KM2 = c(.72,1.10,1.8), VOLUME_M3 = c(890000,1800000,3300000))
df <- validate_cav(curve[3:1,])
point <- cav_selection(df,"capacity",1.345)
stopifnot(isTRUE(all.equal(point,list(cota=103.5,capacity_hm3=1.345,area=.91))))
stopifnot(isTRUE(all.equal(point,cav_selection(df,"level",103.5))))
fails <- function(expr) inherits(try(expr,silent=TRUE), "try-error")
stopifnot(fails(cav_selection(df,"level",102)),fails(cav_selection(df,"capacity",3.31)),
  fails(validate_cav(transform(curve,AREA_KM2=c(0,2,1)))),
  fails(validate_cav(transform(curve,VOLUME_M3=c(2,1,3)))),
  fails(validate_cav(transform(curve,COTA=c(1,1,3)))),
  fails(validate_cav(transform(curve,COTA=c(1,NA,3)))),
  fails(validate_cav(transform(curve,AREA_KM2=c(-1,1,2)))))
flat <- validate_cav(transform(curve,VOLUME_M3=c(0,0,1e6)))
stopifnot(fails(cav_selection(flat,"capacity",0)),cav_selection(flat,"level",104)$capacity_hm3==0)
saved <- save_cav(999,point$cota,df)
meta <- openxlsx::read.xlsx(path,colNames=FALSE,skipEmptyRows=FALSE)
stored <- openxlsx::read.xlsx(file.path(folder,"CAVs_Novos_Reservatorios.xlsx"))
stopifnot(meta[2,3]==80,meta[2,2]==103.5,isTRUE(all.equal(stored[names(curve)],curve)))
reservoir <- SisMEVAZ::LerAcude(999,data.frame(ACUDE="Teste",ID=999,COTA_VERT_M=meta[2,2]),stored)
stopifnot(isTRUE(all.equal(reservoir$Geometria$Vol_Max,point$capacity_hm3)))
cat("PASS: CAV, interpolação nos dois sentidos, validação e leitura pelo motor.\n")
