#' Exibe atribuicoes
#'
#' @return
#' @export
#'
#' @examples
ExibirAtribuicoesCampos <- function(dados){
  
  # Tabela de atribuicoes
  tabAtribuicoes <- tibble()
  
  # Processa campos
  for(campo in colnames(dados)){
    
    # Extrai atributos
    atributos <- dados |> 
      pull(!!campo) |> 
      attributes()
    
    # Se estiver nulo
    if(is.null(atributos)){
      tabAtribuicoes %<>% 
        bind_rows(
          tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = "Nulo"
          )
        ) |> 
        bind_rows(
          tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = "Nulo"
          )
        )
      next()
    }
    
    # Se possui atributo de Tratamento NA
    if(any(names(atributos) == "TratamentoNA")){
      tabAtribuicoes %<>% 
        bind_rows(
          tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = as.character(atributos$TratamentoNA)
          )
        ) 
    } else {
      tabAtribuicoes %<>% 
        bind_rows(
          tibble(
            Campo = campo,
            Atributos = "TratamentoNA",
            Valor = "Nao Definido"
          )
        )  
    }
    
    # Se possui atributo de Sumarizacao
    if(any(names(atributos) == "Sumarizacao")){
      
      tabAtribuicoes %<>% 
        bind_rows(
          tibble(
            Campo = campo,
            Atributos = "Sumarizacao",
            Valor = if(is.function(atributos$Sumarizacao)){
              "function"
            } else {
              atributos$Sumarizacao
            }
          )
        )
    } else {
      tabAtribuicoes %<>% 
        bind_rows(
          tibble(
            Campo = campo,
            Atributos = "Sumarizacao",
            Valor = "Nao Definido"
          )
        )  
    }
  }
  
  # Ordena
  tabAtribuicoes %<>% 
    arrange(Campo, Atributos)
  
  # Retorno da funcao
  return(tabAtribuicoes)
}
####
## Fim
#
