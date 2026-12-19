#' Buscar Tabelas no Banco por Regex
#'
#' @details
#' Consulta a lista de tabelas disponiveis na conexao Oracle e filtra os nomes
#' baseando-se em uma expressao regular informada
#'
#' @param nomeTabela String contendo a expressao regular para busca
#'
#' @return Vetor de caracteres com os nomes das tabelas encontradas em UPPER_CASE
#'
#' @examples
#' DbBuscarTabela("FAT_")
#' DbBuscarTabela("CLIENTE|FORNECEDOR")
#' DbBuscarTabela("^ML_")
#'
DbBuscarTabela <- function(nomeTabela){
  
  # Obtencao da lista bruta de tabelas do ROracle
  listaBruta <- str_to_upper(dbListTables(ConexaoDB()))
  
  # Converte o parametro para UPPER_CASE conforme solicitado
  termoBusca <- str_to_upper(nomeTabela)
  
  # Filtra utilizando regular expression no vetor de nomes
  # O ignore_case = TRUE garante robustez extra na busca
  tabelasFiltradas <- str_subset(
    string = listaBruta, 
    pattern = regex(
      pattern = termoBusca, 
      ignore_case = TRUE
    )
  )
  
  # Se nao encontrou tabelas
  if(length(tabelasFiltradas) == 0){
    cli_alert_warning(glue("Nao foram encontradas tabelas no Oracle com {nomeTabela} no nome da tabela"))
  }
  
  # Retorno das tabelas encontradas
  resultadoBusca <- sort(tabelasFiltradas)
  
  # Retorna lista de tabelas
  return(resultadoBusca)
}
####
## Fim
#