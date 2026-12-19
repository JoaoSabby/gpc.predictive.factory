#' Preenche lacunas de dados (Data Densification) usando Partitioned Outer Join
#'
#' @param query O tbl lazy contendo os dados principais (fatos).
#' @param tabela_referencia O tbl lazy contendo a dimensao completa (ex: todas as datas).
#' @param colGrupo A coluna que define o grupo (ex: "SEQUENCIA_CLIENTE").
#' @param colJoin A coluna de ligacao (ex: "Data").
#' @return Um novo tbl lazy com os dados densificados.
#' @export
DbComplete <- function(query, tabelaReferencia, colGrupo, colJoin) {
  
  # Renderiza os SQLs das duas tabelas
  sqlFato <- sql_render(query)
  sqlDimensao <- sql_render(tabelaReferencia)
  
  # Simula o tidyr::complete de forma otimizada para o Oracle. 
  # Ideal para preencher series temporais faltantes por grupo (Ex: Clientes sem saldo em certos meses).
  # PARTITION BY: Para cada 'col_grupo' existente na tabela de fatos...
  # RIGHT OUTER JOIN: ...garanta que exista todas as linhas da 'tabela_referencia'.
  # Isso evita fazer um CROSS JOIN gigante de todos os clientes x todas as datas.
  querySQL <- glue(
    "SELECT 
       F.*, D.{colJoin} as {colJoin}_Ref 
     FROM 
       ({sqlFato}) F
     PARTITION BY ({colGrupo})
     RIGHT OUTER JOIN ({sqlDimensao}) D 
       ON (F.{colJoin} = D.{colJoin})"
  ) |> 
    sql()
  
  # Monta nova query
  novaQuery <- tbl(
    src = ConexaoDB(),
    querySQL
  )
  
  # Retorno da funcao
  return(novaQuery)
}
####
## Fim
#
