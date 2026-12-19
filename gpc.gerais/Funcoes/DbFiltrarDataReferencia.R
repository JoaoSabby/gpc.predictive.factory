#' Filtra data inicial e final
#'
#' @param tbl 
#' @param dataInicial 
#' @param dataFinal 
#'
#' @return
#' @export
#'
#' @examples
DbFiltrarDataReferencia <- function(tbl, dataInicial = parSys$DataMin, dataFinal = parSys$DataMax){
  
  # Se a conexão for Oracle, não percisa tratamentos
  if(parSys$DB == "Oracle"){
    
    dados <- tbl |> 
      filter(
        (DATA_REFERENCIA >= dataInicial),
        (DATA_REFERENCIA <= dataFinal)
      ) 
    
    # Retorno da funcao
    return(dados)
  }
  
  # Converte para data a  data inicial
  dataInicial %<>% 
    ymd()
  
  # Converte para data a  data final
  dataFinal %<>% 
    ymd()
  
  # Forca para o dia ser dia primeiro na data inicia e final
  day(dataInicial) <- 1L
  day(dataFinal) <- 1L
  
  # Extrai a query
  query <- tbl |> 
    sql_render() |> 
    as.character()
  
  # Identifica a tabela
  tabela <- query |> 
    str_extract("GPC_AMOSTRA.*BIG...|BIG...")
  
  # Indica se e amostral
  amostra <- tabela |> 
    str_detect("AMOSTRA")
  
  # Se for amostra
  if(amostra){
    
    # Incorpora filtro na query dbplyr
    dados <- tbl |> 
      filter(
        (DATA_REFERENCIA >= dataInicial),
        (DATA_REFERENCIA <= dataFinal)
      ) 
    
    # Retorno da funcao
    return(dados)
  }
  
  # Indica se possui data de referencia
  possuiDataReferencia <- metadadosDatabase$Campos |> 
    filter(
      (Tabela == str_to_lower(tabela)),
      (Campo == "DATA_REFERENCIA")
    ) |> 
    nrow() |> 
    as.logical()
  
  # Quantidade de linhas
  qtdLinhas <- metadadosDatabase$Tabelas |> 
    filter(
      (Tabela == str_to_lower(tabela))
    ) |> 
    pull(QtdLinhas)
  
  # Se nao for uma tabela para leitura por lotes
  if(!possuiDataReferencia | qtdLinhas < 1e8){
    
    # Incorpora filtro na query dbplyr
    dados <- tbl |>
      filter(
        (DATA_REFERENCIA >= dataInicial),
        (DATA_REFERENCIA <= dataFinal)
      )
    
    # Retorno da funcao
    return(dados)
  }
  
  # Busca quantidade de registros da tabela com aplicacao do filtro de data 
  qtdRegisros <- tbl |>
    filter(
      (DATA_REFERENCIA >= dataInicial),
      (DATA_REFERENCIA <= dataFinal)
    ) |> 
    ungroup() |> 
    count() |> 
    collect() |> 
    pull(n)
  
  # Se possui mais que 2^31-1 (2.147.483.647) registros, retorna erro
  if(qtdRegisros > 2^31-1){
    
    # Descricao do erro
    Msg(
      red(bold("Qtd de registros ")), bold(qtdRegisros), 
      red(bold(" é maior que o suportado: ")), bold(2^31-1), "\n"
    )
    
    # Interrompe processamento
    stop("Processamento interrompido!")
  }
  
  # Se possui menos que 100 milhoes de registros
  if(qtdRegisros < 1e8){
    
    # Incorpora filtro na query dbplyr
    dados <- tbl |>
      filter(
        (DATA_REFERENCIA >= dataInicial),
        (DATA_REFERENCIA <= dataFinal)
      )
    
    # Retorno da funcao
    return(dados)
  }
  
  # Data minima dos dados na tabela
  dbDataMin <- DbDataMin(tabela)
  
  # Ajusta data minima para o minimo na tabela
  if(dataInicial < dbDataMin){
    dataInicial <- dbDataMin
  }
  
  # Data maxima dos dados na tabela
  dbDataMax <- DbDataMax(tabela)
  
  # Ajusta data maxima para o maximo na tabela
  if(dataFinal > dbDataMax){
    dataFinal <- dbDataMax
  }
  
  # Converte para formato de data a data inicial
  dataInicial <- ymd(dataInicial)
  
  # Converte para formato de data a data final
  dataFinal <- ymd(dataFinal)
  
  # Periodos de processsamento
  periodos <- seq.Date(
    from = (dataInicial - months(1)),
    to = dataFinal,
    by = "4 months"
  ) |> 
    append(dataFinal) |> 
    unique() |> 
    ymd()
  
  # Cria lista  com dados
  dados <- list()
  
  # Processa carga dos dados
  for(i in 2L:length(periodos)){
    
    # Data inicial para busca do lote de dados
    dataReferenciaIni <- periodos[i - 1L]
    
    # Data final para busca do lote de dados
    dataReferenciaFim <- periodos[i]
    
    # Exibe processamento
    Msg(
      "Carregando tabela por lotes: ", bold(magenta(tabela)), "\n",
      "Inicial: ", yellow(dataInicial), " Ate: ", yellow(dataFinal), "\n",
      "Carregando lote de: ", bold(yellow(dataReferenciaIni + months(1))), " ate: ", bold(yellow(dataReferenciaFim))
    )
    
    # Indice da lista
    indice <- str_c("De_", (dataReferenciaIni + months(1)), "_Ate_", dataReferenciaFim)
    
    # Processa busca
    dados[[indice]] <- tbl |> 
      filter(
        (DATA_REFERENCIA >  dataReferenciaIni),
        (DATA_REFERENCIA <= dataReferenciaFim)
      ) |> 
      collect()
  }
  
  # Unifica dados 
  dados <- try(
    expr = bind_rows(dados)
  )
  
  # Se deu erro no bind das linhas
  if(TryErro(dados)){
    stop("Erro em bind_rows(dados) da funcao DbFiltrarDataReferencia")
  }
  
  # Se nao retornou a quantidade de registros prevista
  if(nrow(dados) != qtdRegisros){
    
    # Descricao do erro
    Msg(
      red(bold("Erro ao coletar os registros na funcao DbFiltrarDataReferencia\n")),
      red(bold("Qtd registros correta: ")), cyan(bold(qtdRegisros)), "\n",
      red(bold("Qtd registros coletada: ")), yellow(bold(nrow(dados)))
    )
    
    # Interrompe processamento
    stop("Processamento interrompido!")
  }
  
  # Retorna dados
  return(dados) 
}
####
## Fim
#
