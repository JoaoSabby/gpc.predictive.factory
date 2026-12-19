#' @title Consultar os Metadados de uma Tabela
#'
#' @usage
#' Tabela(tabela)
#'
#' @description
#' Retorna o nome físico, os metadados da tabela e o dicionário de campos de uma
#' tabela cadastrada em `metadadosDatabase`.
#'
#' @details
#' O nome é padronizado como nome lógico em minúsculas com o prefixo `big` (ex.:
#' `"CONTA"` ou `"bigconta"` resultam em `"bigconta"`). Quando não há correspondência
#' pelo nome lógico, o argumento é tratado como nome físico, e a busca é refeita a
#' partir do nome lógico associado; nesse caso, `NomeTabela` contém o nome lógico.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Tabela, code = FALSE),
#'   "Tabela_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Tabela, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Tabela_dependencias")`
#'
#' @param tabela Caractere com o nome lógico ou físico da tabela.
#'
#' @returns Lista com:
#' - `NomeTabela`: nome físico (ou lógico, na busca pelo nome físico);
#' - `Tabela`: tibble com os metadados da tabela;
#' - `Campos`: tibble com o dicionário de campos.
#'
#' @seealso \code{\link{Db}}
#'
#' @references
#' Nenhuma referência verificável identificada.
#'
#' @examples
#' \dontrun{
#' Tabela("CONTA")$Campos
#' }
#'
#' @importFrom dplyr arrange filter pull select
#' @importFrom magrittr %<>%
#' @importFrom stringr str_c str_remove str_remove_all
#' @export
Tabela <- function(tabela){
  
  #### Valida parametros ####
  if(missing("tabela")){
    ErroParametroNaoInformado("tabela")
  }
  
  #### Processamento ####

  # Padroniza o nome logico com o prefixo big
  tabela <- str_c(
    "big",
    tabela |> 
      tolower() |> 
      str_remove_all("big") 
  )

  # Extrai dados da tabela
  dados <- list(
    NomeTabela = metadadosDatabase$NomesTabelas |> 
      filter(Tabela %in% tabela) |> 
      select(Nome) |> 
      pull(),
    Tabela = metadadosDatabase$Tabelas |> 
      filter(Tabela %in% tabela) |> 
      arrange(Tabela),
    Campos = metadadosDatabase$Campos |> 
      filter(Tabela %in% tabela) |> 
      arrange(Tabela)
  ) 
  
  # Sem correspondencia pelo nome logico: busca pelo nome fisico
  if(identical(dados$NomeTabela, character(0))){
    
    tabela %<>% 
      str_remove("big") |> 
      toupper()
    
    nomeTabela <- metadadosDatabase$NomesTabelas |> 
      filter(Nome %in% tabela) |> 
      select(Tabela) |> 
      pull()
    
    dados <- list(
      NomeTabela = nomeTabela,
      Tabela = metadadosDatabase$Tabelas |> 
        filter(Tabela %in% nomeTabela) |> 
        arrange(Tabela),
      Campos = metadadosDatabase$Campos |> 
        filter(Tabela %in% nomeTabela) |> 
        arrange(Tabela)
    ) 
  }
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
