# Sobrepoe apenas as conexoes atualizadas da rede de teste a rede consolidada.
# A planilha usa variaveis nas linhas e codigos de reservatorios nas colunas.
read_prepared_network <- function(reservoir_table, path) {
  required <- c("ID", "ACUDE", "ID_ACJUS")
  if (!all(required %in% names(reservoir_table))) stop("A rede consolidada não possui as informações de conexão necessárias.")
  network <- reservoir_table[, required, drop = FALSE]
  network$ID <- as.character(network$ID)
  network$ID_ACJUS <- as.character(network$ID_ACJUS)
  network$ACUDE <- as.character(network$ACUDE)
  updates <- openxlsx::read.xlsx(path, colNames = FALSE, skipEmptyRows = FALSE)
  variables <- trimws(as.character(updates[[1]]))
  rows <- match(required, variables)
  if (ncol(updates) < 2L || anyNA(rows)) stop("A rede preparada não possui nomes e conexões disponíveis para consulta.")
  for (column in seq.int(2L, ncol(updates))) {
    values <- vapply(rows, function(row) as.character(updates[[column]][row]), character(1))
    id <- trimws(values[1])
    if (is.na(id) || !nzchar(id)) stop("A rede preparada possui código de reservatório ausente.")
    record <- data.frame(ID = id, ACUDE = values[2], ID_ACJUS = trimws(values[3]), stringsAsFactors = FALSE)
    index <- match(id, network$ID)
    if (is.na(index)) network <- rbind(network, record) else network[index, ] <- record
  }
  if (anyDuplicated(network$ID)) stop("A rede possui códigos de reservatórios repetidos.")
  network
}

network_reservoir_groups <- function(network, new_id) {
  new_id <- as.character(new_id)
  index <- match(new_id, network$ID)
  if (is.na(index) || is.na(network$ID_ACJUS[index])) stop("A conexão do novo açude ainda não está disponível.")
  upstream <- character()
  frontier <- new_id
  visited <- new_id
  repeat {
    next_ids <- network$ID[!is.na(network$ID_ACJUS) & network$ID_ACJUS %in% frontier]
    next_ids <- setdiff(next_ids, visited)
    if (!length(next_ids)) break
    upstream <- c(upstream, next_ids)
    visited <- c(visited, next_ids)
    frontier <- next_ids
  }
  immediately_upstream <- setdiff(network$ID[!is.na(network$ID_ACJUS) & network$ID_ACJUS == new_id], new_id)
  downstream <- network$ID_ACJUS[index]
  if (downstream %in% c("", "0", new_id)) downstream <- character()
  records <- function(ids) {
    indices <- match(ids, network$ID)
    names <- network$ACUDE[indices]
    names[is.na(names) | !nzchar(trimws(names))] <- "Nome não disponível"
    result <- data.frame(ID = ids, ACUDE = names, stringsAsFactors = FALSE)
    result[order(tolower(result$ACUDE), result$ID), , drop = FALSE]
  }
  list(all_upstream = records(upstream), immediately_upstream = records(immediately_upstream),
    immediately_downstream = records(downstream))
}

# Inclui todos os contribuintes e segue apenas a cadeia que recebe o novo açude.
network_view <- function(network, new_id, reservoirs, point) {
  id <- as.character(new_id)
  groups <- network_reservoir_groups(network, id)
  up <- groups$all_upstream$ID
  down <- character()
  next_id <- function(x) network$ID_ACJUS[match(x, network$ID)]
  to <- next_id(id)
  while (!is.na(to) && !to %in% c("", "0")) {
    if (to %in% c(id, up, down)) stop("Há uma conexão circular na rede.")
    if (!to %in% network$ID) stop("Reservatório a jusante ausente da rede: ", to)
    down <- c(down, to)
    to <- next_id(to)
  }
  ids <- c(id, up, down)
  nodes <- network[match(ids, network$ID), , drop = FALSE]
  nodes$role <- c("Novo açude", rep("Montante", length(up)), rep("Jusante", length(down)))
  nodes$color <- c("#c73740", rep("#17669f", length(up)), rep("#b6540c", length(down)))
  rows <- match(ids, reservoirs$ID)
  nodes$lon <- as.numeric(reservoirs$LONG[rows])
  nodes$lat <- as.numeric(reservoirs$LAT[rows])
  nodes$lon[1] <- point$lon
  nodes$lat[1] <- point$lat
  nodes$target <- match(nodes$ID_ACJUS, ids)
  nodes$target[nodes$ID_ACJUS %in% c("0", "")] <- NA_integer_
  list(nodes = nodes, groups = groups)
}

# Cada folha recebe uma coluna. A confluência fica no centro dos afluentes.
network_diagram <- function(nodes) {
  column <- 0L
  x <- y <- numeric(nrow(nodes))
  place <- function(i, depth) {
    children <- which(nodes$target == i)
    y[i] <<- depth
    if (!length(children)) {
      column <<- column + 1L
      x[i] <<- column
    } else {
      for (child in children) place(child, depth + 1L)
      x[i] <<- mean(range(x[children]))
    }
  }
  place(which(is.na(nodes$target)), 0L)
  width <- 196 * column
  height <- 114 * max(y) + 90
  x <- (x - .5) * 196
  y <- (max(y) - y) * 114 + 12
  tags <- htmltools::tags
  links <- lapply(which(!is.na(nodes$target)), function(i) {
    j <- nodes$target[i]
    tags$path(d = sprintf("M %g %g C %g %g %g %g %g %g", x[i], y[i]+64,
      x[i], y[i]+90, x[j], y[j]-24, x[j], y[j]-5),
      fill = "none", stroke = "#66847b", `stroke-width` = 2, `marker-end` = "url(#flow-tip)")
  })
  cards <- lapply(seq_len(nrow(nodes)), function(i) {
    tags$button(type = "button", class = "network-node", `data-reservoir` = nodes$ID[i],
      style = sprintf("left:%gpx;top:%gpx;--node-color:%s", x[i]-90, y[i], nodes$color[i]),
      title = paste("Localizar no mapa", nodes$ACUDE[i]),
      tags$small(paste(nodes$role[i], nodes$ID[i], sep = " · ")), tags$strong(nodes$ACUDE[i]))
  })
  tags$div(class = "network-canvas", style = sprintf("width:%gpx;height:%gpx", width, height),
    tags$svg(width = width, height = height, `aria-hidden` = "true",
      tags$defs(tags$marker(id = "flow-tip", viewBox = "0 0 10 10", refX = 9, refY = 5,
        markerWidth = 5, markerHeight = 5, orient = "auto",
        tags$path(d = "M0 0 L10 5 L0 10 Z", fill = "#66847b"))), links), cards)
}

draw_network <- function(proxy, nodes) {
  proxy <- leaflet::clearGroup(proxy, "cascata")
  ok <- is.finite(nodes$lon) & is.finite(nodes$lat)
  for (i in which(ok & !is.na(nodes$target))) {
    j <- nodes$target[i]
    if (!ok[j]) next
    pair <- c(i, j)
    lon <- nodes$lon[pair]
    lat <- nodes$lat[pair]
    angle <- atan2(diff(lon), diff(lat)) * 180 / pi
    arrow <- leaflet::makeIcon(iconUrl = paste0("data:image/svg+xml,", utils::URLencode(
      sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20"><path transform="rotate(%.2f 10 10)" fill="#254a41" stroke="white" d="M10 1L18 18L10 14L2 18Z"/></svg>', angle), reserved = TRUE)),
      iconWidth = 20, iconHeight = 20, iconAnchorX = 10, iconAnchorY = 10)
    proxy <- proxy |>
      leaflet::addPolylines(lng = lon, lat = lat, color = "#254a41", weight = 2,
        dashArray = "5,4", group = "cascata") |>
      leaflet::addMarkers(lng = mean(lon), lat = mean(lat), icon = arrow,
        options = leaflet::markerOptions(interactive = FALSE), group = "cascata")
  }
  proxy <- leaflet::addCircleMarkers(proxy, lng = nodes$lon[ok], lat = nodes$lat[ok],
    radius = ifelse(nodes$role[ok] == "Novo açude", 9, 6), color = "white", weight = 2,
    fillColor = nodes$color[ok], fillOpacity = 1, group = "cascata",
    label = sprintf("%s · %s (%s)", nodes$role[ok], nodes$ACUDE[ok], nodes$ID[ok]))
  if (sum(ok) > 1 && (diff(range(nodes$lon[ok])) + diff(range(nodes$lat[ok]))) > 0) {
    leaflet::fitBounds(proxy, min(nodes$lon[ok]), min(nodes$lat[ok]), max(nodes$lon[ok]), max(nodes$lat[ok]))
  }
}
