#' Verifica problemas em csv
#'
#' @param arquivo 
#' @param arquivoInconsistencias 
#'
#' @return
#' @export
#'
#' @examples
VerificarArquivoCsv <- function(arquivo, arquivoInconsistencias){

  # Inicializa linha inicial
  linha <- 0L
  
  # Se for a primeira volta
  if(exists("linhasErro")){
    rm(linhasErro)
  }
  
  # Cria um objeto tibble
  dados <- tibble()

  # Leitura csv pulando registros com erro
  repeat{
    
    # Dados csv
    dadosLidos <- tryCatch({
      
      # Buscar dados do arquivo csv
      fread(
        file = arquivo,
        sep = ";",
        dec = ",",
        data.table = FALSE,
        header = FALSE,
        encoding = "UTF-8",
        stringsAsFactors = FALSE,
        blank.lines.skip = TRUE,
        strip.white = TRUE,
        showProgress = FALSE,
        skip = linha,
        nThread = QtdCores() * 0.2
      )
    }, error = function(e) TRUE)

    # Se for campo logico
    if(is.logical(dadosLidos)){
      # Se finalizou 
      if(dadosLidos){
        break()
      }
    }

    # Converte para alfanumerico
    dadosLidos %<>% 
      as_tibble() |> 
      mutate_all(as.character)

    # Adiciona linhas
    dados %<>% 
      bind_rows(dadosLidos)
    
    # Se for a primeira volta
    if(!exists("linhasErro")){

      # Quantidade de linhas com erro
      linhasErro <- 1L
      
      # Numero da proxima linha de leitura
      linha <- nrow(dados) + linhasErro
      
      # Proxima volta
      next()
    }
    
    # Grava log de erro
    GravarDadosCsv(
      dados = tibble(
        Linha = linha,
        Arquivo = arquivo
      ),
      arquivo = arquivoInconsistencias
    )
    
    # Quantidade de linhas com erro
    linhasErro <- linhasErro + 1L
    
    # Proxima linha
    linha <- nrow(dados) + linhasErro
  }
  
  # Grava ultimo erro encontrado
  if(linhaErro > 1){
    # Grava log de erro
    GravarDadosCsv(
      dados = tibble(
        Linha = linha,
        Arquivo = arquivo
      ),
      arquivo = arquivoInconsistencias
    )
  }
  
  # Libera memoria
  rm(dados); LiberarMemoriaSO()
  
  # Retorno da funcao
  return(invisible())
}
####
## Fim
#
