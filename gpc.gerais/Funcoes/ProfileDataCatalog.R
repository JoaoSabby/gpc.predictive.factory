#' @title Cataloga variaveis de uma base tabular com paralelismo aninhado
#'
#' @usage
#' ProfileDataCatalog(
#'   dados,
#'   outerWorkers
#' )
#'
#' @description
#' Constroi um catalogo tecnico com uma linha por coluna de \code{dados},
#' contendo tipagem, completude, cardinalidade, estrutura textual, digitos,
#' estatisticas descritivas, limites de Tukey e sugestao de tipo Oracle.
#'
#' @param dados Data frame, tibble ou data.table a ser perfilado.
#' @param outerWorkers Numero inteiro positivo de processos PSOCK. O valor
#'   efetivo e limitado pela quantidade de colunas de \code{dados}.
#'
#' @details
#' As colunas sao distribuidas em blocos balanceados por tamanho em bytes e cada
#' bloco e processado por um worker PSOCK criado por \code{CreateNestedCluster}.
#' Dentro de cada worker, as rotinas em C do \code{collapse} utilizam
#' \code{innerThreads}, valor calculado pelo cluster para impedir
#' oversubscription. Cada worker recebe somente as colunas do proprio bloco, de
#' modo que a base e transferida uma unica vez no total.
#'
#' As estatisticas descritivas usam \code{fquantile} (tipo 7, o mesmo de
#' \code{quantile}). Os digitos inteiros e decimais sao calculados sobre os
#' valores unicos, sem conversao para texto: a parte inteira por
#' \code{sprintf("\%.0f")} e as casas decimais pela menor escala em que
#' \code{round(x, escala)} reproduz o valor. O progresso e exibido por
#' \code{progressr} com o handler \code{cli}.
#'
#' @returns Tibble com uma linha por coluna de \code{dados}, na ordem original.
#'
#' @examples
#' \dontrun{
#' catalogo <- ProfileDataCatalog(
#'   dados = iris,
#'   outerWorkers = 2L
#' )
#' }
#'
#' @seealso CreateNestedCluster
#'
#' @references
#' Krantz, S. collapse: advanced and fast data transformation in R.
#' \url{https://sebkrantz.github.io/collapse/}
#'
#' Bengtsson, H. progressr: an inclusive, unifying API for progress updates.
#' \url{https://progressr.futureverse.org/}
#'
#' @export
ProfileDataCatalog <- function(dados, outerWorkers){
  
  # Bibliotecas utilizadas
  library(collapse)
  library(data.table)
  library(furrr)
  library(future)
  library(parallel)
  library(progressr)
  library(tibble)
  
  # Se nao recebeu uma estrutura tabular suportada
  if(!is.data.frame(dados)){
    stop("dados deve ser um data.frame, tibble ou data.table!", call. = FALSE)
  }
  
  # Dimensoes da base
  qtdRegistros <- fnrow(dados)
  qtdColunas   <- fncol(dados)
  
  # Limita os workers a quantidade de colunas para nao criar processos ociosos
  outerWorkers <- min(as.integer(outerWorkers), qtdColunas)
  
  # Cria o cluster PSOCK com afinidade exclusiva e registra como backend future
  profileCluster <- CreateNestedCluster(outerWorkers = outerWorkers)
  plan(strategy = future::cluster, workers = profileCluster)
  
  # Restaura o plano, encerra o cluster e devolve a afinidade original do chamador
  on.exit({
    invisible(try(plan(sequential), silent = TRUE))
    invisible(try(stopCluster(profileCluster), silent = TRUE))
    invisible(try(mcaffinity(attr(profileCluster, "originalAffinity")), silent = TRUE))
  }, add = TRUE)
  
  # Threads internas calculadas pelo cluster para as rotinas nativas
  innerThreads <- attr(profileCluster, "innerThreads")
  
  # Distribui as colunas em blocos: maiores primeiro, em rodizio entre os workers,
  # para equilibrar o volume de bytes processado por cada processo
  blockAssignment <- integer(qtdColunas)
  blockAssignment[order(vapply(dados, object.size, numeric(1L)), decreasing = TRUE)] <- rep_len(seq_len(outerWorkers), qtdColunas)
  
  # Cada elemento carrega somente as colunas do proprio bloco e suas posicoes originais
  columnBlocks <- lapply(
    X = seq_len(outerWorkers),
    FUN = function(block){
      list(
        columnPositions = which(blockAssignment == block),
        blockData = get_vars(dados, which(blockAssignment == block))
      )
    }
  )
  
  # Exibe a progressao por coluna com o handler cli
  handlers(handler_cli())
  
  profileBlocks <- with_progress({
    
    # Um passo de progresso por coluna perfilada
    progressStep <- progressor(steps = qtdColunas)
    
    future_map(
      .x = columnBlocks,
      .f = function(columnBlock){
        
        # Aplica o limite de threads do worker aos dois subsistemas OpenMP usados aqui:
        # collapse (fnobs, fmean, fquantile...) e data.table (rbindlist). Cada pacote
        # tem seu proprio controle e nenhum conhece o outro
        collapse::set_collapse(nthreads = innerThreads)
        data.table::setDTthreads(threads = innerThreads)
        cheapr::set_threads(n = innerThreads)
        RcppParallel::setThreadOptions(numThreads = innerThreads)
        
        # Perfila cada coluna do bloco e devolve uma linha por coluna
        blockProfile <- lapply(
          X = seq_along(columnBlock$columnPositions),
          FUN = function(blockIndex){
            
            columnName     <- names(columnBlock$blockData)[blockIndex]
            columnValues   <- columnBlock$blockData[[blockIndex]]
            flagNumerica   <- is.numeric(columnValues)
            qtdPreenchidos <- fnobs(columnValues)
            
            # Valores validos: sem NA e, para numericas, sem Inf (nao cabem em NUMBER)
            validValues <- na_rm(columnValues)
            if(flagNumerica){
              validValues <- validValues[is.finite(validValues)]
            }
            
            # Valores unicos e suas frequencias: todo calculo de estrutura ocorre
            # sobre os unicos e a media de comprimento e ponderada pela frequencia
            uniqueValues <- funique(validValues)
            uniqueCounts <- tabulate(fmatch(validValues, uniqueValues), nbins = length(uniqueValues))
            
            # Quantis P000 a P100 em uma unica passagem (tipo 7)
            quantiles <- if(flagNumerica && length(validValues) > 0L){
              fquantile(validValues, probs = c(0, 0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 0.99, 1), names = FALSE)
            } else {
              rep(NA_real_, 9L)
            }
            
            if(flagNumerica && length(uniqueValues) > 0L){
              
              # Digitos da parte inteira via sprintf, que nunca usa notacao cientifica
              integerDigits <- nchar(sprintf("%.0f", trunc(abs(uniqueValues))))
              
              # Casas decimais: menor escala (0 a 15) em que round reproduz o valor.
              # Percorre de 15 ate 0 sobrescrevendo, logo o valor final e a menor escala
              decimalDigits <- rep(15L, length(uniqueValues))
              for(qtdDecimais in 15L:0L){
                decimalDigits[round(uniqueValues, qtdDecimais) == uniqueValues] <- qtdDecimais
              }
              
              # Comprimento textual: inteiros + ponto (se houver decimais) + decimais + sinal
              valueLength <- integerDigits + (decimalDigits > 0L) + decimalDigits + (uniqueValues < 0)
              
            } else {
              
              # Nao numericas: comprimento em caracteres da representacao textual
              integerDigits <- NA_integer_
              decimalDigits <- NA_integer_
              valueLength   <- nchar(as.character(uniqueValues), type = "chars")
              
            }
            
            # Contagens de zeros e negativos somente para numericas
            qtdZero      <- if(flagNumerica) sum(validValues == 0) else NA_integer_
            qtdNegativos <- if(flagNumerica) sum(validValues <  0) else NA_integer_
            qtdPositivos <- if(flagNumerica) sum(validValues >= 0) else NA_integer_
            
            # Sugestao inicial de tipo Oracle a partir dos valores observados. Coluna
            # numerica sem valores validos recebe NUMBER(1, 0), o menor tipo possivel
            sugestaoTipoOracle <- if(flagNumerica){
              sprintf("NUMBER(%d, %d)", max(c(integerDigits, 1L), na.rm = TRUE) + max(c(decimalDigits, 0L), na.rm = TRUE), max(c(decimalDigits, 0L), na.rm = TRUE))
            } else if(is.character(columnValues) || is.factor(columnValues)){
              sprintf("VARCHAR2(%d BYTE)", max(valueLength, 1L))
            } else if(inherits(columnValues, "POSIXt")){
              "TIMESTAMP"
            } else if(inherits(columnValues, "Date")){
              "DATE"
            } else {
              "VARCHAR2"
            }
            
            # Sinaliza a conclusao da coluna
            progressStep(columnName)
            
            # Resultado 
            result <- list(
              NOME_COLUNA             = columnName,
              POSICAO_COLUNA          = columnBlock$columnPositions[blockIndex],
              TIPO_DADO               = class(columnValues)[1L],
              TIPO_BASE_R             = typeof(columnValues),
              QTD_PREENCHIDOS         = qtdPreenchidos,
              QTD_NULOS               = qtdRegistros - qtdPreenchidos,
              PERC_NULOS              = (qtdRegistros - qtdPreenchidos) / qtdRegistros,
              PERC_PREENCHIDOS        = qtdPreenchidos / qtdRegistros,
              QTD_DISTINTOS           = length(uniqueValues),
              PERC_DISTINTOS          = length(uniqueValues) / qtdRegistros,
              QTD_ZERO                = qtdZero,
              PERC_ZERO               = qtdZero / qtdRegistros,
              QTD_NEGATIVOS           = qtdNegativos,
              PERC_NEGATIVOS          = qtdNegativos / qtdRegistros,
              QTD_POSITIVOS           = qtdPositivos,
              PERC_POSITIVOS          = qtdPositivos / qtdRegistros,
              FLAG_NUMERICA           = flagNumerica,
              FLAG_TEXTO              = is.character(columnValues),
              FLAG_FATOR              = is.factor(columnValues),
              FLAG_DATA               = inherits(columnValues, c("Date", "POSIXt")),
              FLAG_CONSTANTE          = length(uniqueValues) <= 1L,
              FLAG_BINARIA_0_1        = flagNumerica && length(uniqueValues) > 0L && all(uniqueValues %in% c(0, 1)),
              MAX_COMPRIMENTO_VALOR   = if(length(valueLength) > 0L) max(valueLength) else NA_integer_,
              MIN_COMPRIMENTO_VALOR   = if(length(valueLength) > 0L) min(valueLength) else NA_integer_,
              MEDIA_COMPRIMENTO_VALOR = if(length(valueLength) > 0L) fmean(valueLength, w = uniqueCounts) else NA_real_,
              MAX_INTEIROS            = if(flagNumerica && length(uniqueValues) > 0L) max(integerDigits)  else NA_integer_,
              MAX_DECIMAIS            = if(flagNumerica && length(uniqueValues) > 0L) max(decimalDigits)  else NA_integer_,
              MEDIA                   = if(flagNumerica && length(validValues)  > 0L) fmean(validValues)  else NA_real_,
              DESVIO_PADRAO           = if(flagNumerica && length(validValues)  > 1L) fsd(validValues)    else NA_real_,
              P000                    = quantiles[01L],
              P001                    = quantiles[02L],
              P005                    = quantiles[03L],
              P010                    = quantiles[04L],
              P025                    = quantiles[05L],
              P050                    = quantiles[06L],
              P075                    = quantiles[07L],
              P090                    = quantiles[08L],
              P095                    = quantiles[09L],
              P099                    = quantiles[10L],
              P100                    = quantiles[11L],
              OUTLIER_TUKEY_MIN       = quantiles[05L] - 1.5 * (quantiles[07L] - quantiles[5L]),
              OUTLIER_TUKEY_MAX       = quantiles[07L] + 1.5 * (quantiles[07L] - quantiles[5L]),
              SUGESTAO_TIPO_ORACLE    = sugestaoTipoOracle
            )
            
            # Linha do catalogo para a coluna corrente
            return(result)
          }
        )
        
        # Consolida as linhas do bloco
        return(rbindlist(blockProfile, use.names = TRUE, fill = TRUE))
      },
      .options = furrr_options(
        # Streams L'Ecuyer-CMRG independentes por future: o progressor gera
        # identificadores aleatorios dentro do worker
        seed = 42L,
        globals = list(
          innerThreads = innerThreads,
          qtdRegistros = qtdRegistros,
          progressStep = progressStep
        ),
        packages = c("collapse", "data.table", "progressr"),
        # Um bloco por future: cada worker recebe exatamente um conjunto de colunas
        chunk_size = 1L
      )
    )
  })
  
  # Consolida os blocos, restaura a ordem original das colunas e remove a posicao
  profileDataCatalog <- rbindlist(profileBlocks, use.names = TRUE, fill = TRUE) |>
    setorder(POSICAO_COLUNA) |>
    as_tibble()
  
  # Elimina coluna
  profileDataCatalog$POSICAO_COLUNA <- NULL
  
  # Retorna o catalogo com uma linha por coluna
  return(profileDataCatalog)
}
####
## Fim
#
