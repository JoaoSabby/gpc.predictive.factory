#' Busca endereco por CEP
#'
#' @param cep 
#'
#' @return
#' @export
#'
#' @examples
BuscarEnderecoPorCEP <- function(ceps = NA){
  
  # Se ja carregou o objeto
  if(!exists("enderecosPorCEP")){
    
    # Carrega dados
    enderecosPorCEP <<- read.delim(
      file = str_c(Sys.getenv("DirDados"), "gpc.gerais/Dados/CEP_Endereco.csv"),
      header = FALSE,
      sep = "\t"
    ) |> 
      as_tibble() |> 
      separate(
        col = V2,
        into = c("Cidade", "UF"),
        sep = "\\/"
      ) |> 
      transmute(
        CEP = V1 |> 
          as.integer(),
        Cidade = Cidade  |> 
          PadronizarCharacter(encodingToUTF8 = FALSE) |> 
          factor(),
        UF = UF |> 
          str_sub(
            start = 1L,
            end = 2L
          ) |> 
          factor()
      ) |> 
      distinct(CEP, .keep_all = TRUE) |> 
      arrange(CEP)
  }
  
  # Busca cidade/uf pelo CEP
  enderecos <- tibble(
    CEP = ceps
  ) |> 
    inner_join(
      enderecosPorCEP,
      by = "CEP"
    ) |> 
    distinct(CEP, .keep_all = TRUE) 
  
  # Retorno da funcao
  return(enderecos) 
}
####
## Fim
#
