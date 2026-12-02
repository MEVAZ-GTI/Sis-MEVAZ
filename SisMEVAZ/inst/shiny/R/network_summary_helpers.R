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
