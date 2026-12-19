#' Grava tabela GPC no Metadados
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
#' 
#' 
GravarMetadadosTabelaGPC <- function(dados, tabela){

  #### Valida parametros ####
  if(missing("dados")){
    ErroParametroNaoInformado("dados")
  }
  if(missing("tabela")){
    ErroParametroNaoInformado("tabela")
  }
  
  #### Processamento ####
  
  tabela %<>% 
    str_to_lower(tabela)
  
  # Arquivo metadado
  arquivoMetadadoDatabase <- str_c(parSys$DirDados, "gpc.setup.etl/Dados/MetadadosDatabase.Rdata")
  
  # Carrega metadados Database
  load(arquivoMetadadoDatabase)
  
  # Carregar dados
  dados <- CarregarDadosCsvNormal(
    arquivoCsv = arquivoCsv,
    colClassChar = FALSE,
    header = TRUE
  )
  
  # Carrega nome da tabela
  novoArquivoCsv <- str_c(parSys$DirDados, "gpc.setup.etl/Dados/CsvToSql/", tabela, ".csv")

  # Cria arquivo Rdata para armazenar tabela consolidada
  GravarDadosCsvToSql(
    dados = dados,
    arquivo = novoArquivoCsv
  )
  
  # Apura metadados da tabela
  metadadosDatabase$Tabelas %<>% 
    filter(Tabela != tabela) |> 
    bind_rows(
      tibble(
        Tabela = tabela,
        CsvToSql = novoArquivoCsv,
        QtdLinhas = nrow(dados),
        QtdColunas = ncol(dados),
        SizeFileMB = unlist(file.info(novoArquivoCsv)[1] / 1024 / 1024),
        Longitudinal = FALSE,
        SplitCsv = ifelse(nrow(dados) > 10000000, TRUE, FALSE),
        GPC = TRUE
      )
    ) |> 
    arrange(Tabela)
  
  # Apura metadados dos campos da tabela
  metadadosDatabase$Campos %<>% 
    filter(Tabela != tabela) |> 
    bind_rows(
      CriarMetadadoDatabase(
        dados = dados, 
        tabela = tabela
      ) 
    ) |> 
    mutate(Campo = factor(str_to_upper(as.character(Campo)), ordered = TRUE)) |> 
    group_by(Campo) |> 
    mutate(
      Index = if_else(
        condition = 
          (n() > 1) &
          (str_detect(Campo, "COD_") | 
             str_detect(Campo, "SEQUENCIA_CLIENTE") | 
             str_detect(Campo, "DATA_REFERENCIA")),
        true = TRUE,
        false = FALSE
      )
    ) |> 
    ungroup() |> 
    arrange(Tabela)
    
  # Salva metadados
  save(
    object = metadadosDatabase,
    file = arquivoMetadadoDatabase,
    compress = TRUE,
    compression_level = 9L
  )
  
  # Sem retorno
  invisible()
}
####
## Fim
#
