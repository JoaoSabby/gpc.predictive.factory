#' Exibe dados do cliente
#'
#' @param cliente 
#'
#' @return
#' @export
#'
#' @examples
FichaCliente <- function(cliente, dataReferencia = "2019-03-01"){
  
  # Objeto para armazenar resultados
  fichaCliente <- list()
  
  # Busca dados do cliente
  fichaCliente$Dados <- Db("vdy") |> 
    select(SEQUENCIA_CLIENTE, SEXO, DATA_NASC_FUND) |> 
    filter(SEQUENCIA_CLIENTE == cliente) |> 
    left_join(
      Db("ve6") |> 
        select(
          SEQUENCIA_CLIENTE, 
          DATA_REFERENCIA,
          COD_ATIVIDADE_EMPREGO, 
          VALOR_RENDIMENTO,
          COD_RENDA_COMPROVADA,
          DATA_ADMISSAO,
          DATA_DEMISSAO
        ) |> 
        filter(
          SEQUENCIA_CLIENTE == cliente,
          DATA_REFERENCIA == dataReferencia
        ),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    left_join(
      Db("ve8") |> 
        select(COD_ATIVIDADE_EMPREGO, DESC_ATIVIDADE_EMPREGO),
      by = "COD_ATIVIDADE_EMPREGO"
    ) |> 
    left_join(
      Db("ve9") |> 
        select(COD_RENDA_COMPROVADA, DESC_RENDA_COMPROVADA),
      by = "COD_RENDA_COMPROVADA"
    ) |> 
    distinct_all() |> 
    collect() |>  
    mutate(
      IDADE = Idade(DATA_NASC_FUND),
      TEMPO_EMPREGO = Idade(DATA_ADMISSAO),
      DEMITIDO = ifelse(
        test = is.na(DATA_DEMISSAO),
        yes = "N",
        no = "S"
      )
    ) |> 
    select(SEQUENCIA_CLIENTE, SEXO, IDADE, TEMPO_EMPREGO, DEMITIDO, VALOR_RENDIMENTO, DESC_ATIVIDADE_EMPREGO, DESC_RENDA_COMPROVADA)  
  
  # Dados do endividamento
  fichaCliente$Endividamento <- Endividamento(
    cliente = cliente, 
    dataReferencia = dataReferencia |> 
      ymd() %m-% 
      months(1)
  )
  
  # Retorno da funcao
  return(fichaCliente)
}
####
## Fim
#
