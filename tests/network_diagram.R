# Rscript --vanilla tests/network_diagram.R
source("SisMEVAZ/inst/shiny/R/network_summary_helpers.R")
table <- data.frame(ID = as.character(1:8), ACUDE = paste("Açude", 1:8),
                    ID_ACJUS = c("3","3","4","5","6","0","6","0"),
                    LONG = -39 + 1:8 / 100, LAT = -5)
point <- list(lon = -39, lat = -5)
view <- network_view(table, 4, table, point)
nodes <- view$nodes
stopifnot(setequal(nodes$ID, as.character(1:6)), sum(nodes$role == "Montante") == 3,
  all(nodes$ID[nodes$target[!is.na(nodes$target)]] == nodes$ID_ACJUS[!is.na(nodes$target)]))
html <- as.character(network_diagram(nodes))
stopifnot(length(gregexpr("marker-end=", html)[[1]]) == 5,
          length(gregexpr("data-reservoir=", html)[[1]]) == 6)
isolated <- network_view(table, 8, table, point)$nodes
stopifnot(nrow(isolated)==1, !grepl("marker-end=",as.character(network_diagram(isolated))))
table$ID_ACJUS[6] <- "3"
stopifnot(inherits(try(network_view(table,4,table,point),silent=TRUE),"try-error"))
cat("PASS: ramificações, jusante, açude isolado e ciclo.\n")

# Simula uma recarga apenas de server.R com os auxiliares antigos em memória.
app_dir <- normalizePath("SisMEVAZ/inst/shiny")
shiny::shinyAppDir(app_dir) |> invisible()
old <- new.env(parent = globalenv())
old$network_view <- function(...) stop("Versão antiga")
server_env <- new.env(parent = old)
sys.source(file.path(app_dir, "server.R"), envir = server_env)
stopifnot(all(vapply(c("network_view", "network_diagram", "draw_network"),
                     exists, logical(1), envir = server_env, inherits = FALSE)))
stopifnot(identical(server_env$network_view(table, 8, table, point)$nodes, isolated))
cat("PASS: recarga do servidor com auxiliares antigos.\n")
