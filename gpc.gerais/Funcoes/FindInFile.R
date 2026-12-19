#' @title Busca Textual Recursiva em Arquivos via Expressões Regulares
#'
#' @description
#' Realiza a varredura recursiva de arquivos em um diretório raiz especificado,
#' filtrando tanto os nomes dos arquivos quanto o conteúdo interno das linhas por
#' meio de expressões regulares (POSIX 1003.2 / PCRE). Retorna uma estrutura
#' tabular padronizada contendo o caminho completo, o nome do arquivo e o índice
#' numérico das linhas correspondentes.
#'
#' @usage
#' FindInFile(dirRoot = ".", filesFilter = ".*", textFilter = ".*")
#'
#' @details
#' O processo de busca opera em duas fases de filtragem estocástica e determinística
#' baseadas em autômatos finitos não determinísticos (NFA):
#'
#' \enumerate{
#'   \item \bold{Filtragem de Sistema de Arquivos}: Seja \eqn{\mathcal{F}} o conjunto
#'   de todos os arquivos contidos recursivamente na árvore de diretórios enraizada
#'   em \code{dirRoot}. O subconjunto de arquivos candidatos \eqn{\mathcal{F}_c} é
#'   definido por:
#'   \deqn{\mathcal{F}_c = \{f \in \mathcal{F} \mid \text{ basename}(f) \sim R_{\text{file}}\}}
#'   onde \eqn{R_{\text{file}}} representa a expressão regular definida em
#'   \code{filesFilter}.
#'
#'   \item \bold{Varredura Vetorizada de Conteúdo}: Para cada arquivo
#'   \eqn{f_i \in \mathcal{F}_c}, o conteúdo textual é particionado em um vetor de
#'   linhas \eqn{L(f_i) = (l_{i,1}, l_{i,2}, \dots, l_{i,n_i})}. A função avalia a
#'   correspondência do padrão textual \eqn{R_{\text{text}}} (\code{textFilter}),
#'   retornando o conjunto de tuplas de índices:
#'   \deqn{\mathcal{M} = \bigcup_{f_i \in \mathcal{F}_c} \{(f_i, \text{basename}(f_i), j) \mid l_{i,j} \sim R_{\text{text}}, \, \forall j \in \{1, \dots, n_i\}\}}
#' }
#'
#' \bold{Estrutura de Retorno}:
#' \tabular{lll}{
#'   \bold{Coluna} \tab \bold{Tipo} \tab \bold{Descrição Técnica} \cr
#'   \code{dir_file} \tab \code{character} \tab Caminho completo normalizado do arquivo \cr
#'   \code{file} \tab \code{character} \tab Nome base do arquivo com extensão \cr
#'   \code{row} \tab \code{integer} \tab Índice da linha onde ocorreu o padrão \cr
#' }
#'
#' Caso \eqn{\mathcal{M} = \emptyset}, a função assegura estabilidade de tipo
#' (\emph{type stability}) retornando um objeto \code{tibble} com zero linhas e
#' esquema de colunas estritamente preservado.
#'
#' @section Flow Chart:
#' `r flow_embed(flow_view(FindInFile, code = FALSE), "FindInFile")`
#'
#' @section Complexidade Computacional:
#' A complexidade de tempo assintótica no pior caso é dada por
#' \eqn{\mathcal{O}(|\mathcal{F}| + \sum_{f_i \in \mathcal{F}_c} n_i \cdot m_i)},
#' onde \eqn{n_i} é o número de linhas do arquivo \eqn{f_i} e \eqn{m_i} é o
#' comprimento médio das linhas avaliadas pelo motor de expressões regulares. A
#' consolidação tabular utiliza \code{\link[collapse]{rowbind}} para garantir
#' alocação de memória em nível C com sobrecarga mínima.
#'
#' @param dirRoot Vetor de caracteres de comprimento 1 especificando o caminho do
#'   diretório raiz a partir do qual a busca recursiva será executada (padrão:
#'   \code{"."}).
#' @param filesFilter Vetor de caracteres de comprimento 1 contendo a expressão
#'   regular aplicada para filtrar os nomes dos arquivos candidatos (padrão:
#'   \code{".*"}).
#' @param textFilter Vetor de caracteres de comprimento 1 contendo a expressão
#'   regular utilizada para localizar correspondências dentro das linhas de cada
#'   arquivo avaliado (padrão: \code{".*"}).
#'
#' @return Retorna um objeto da classe \code{tbl_df} (\code{tibble}) contendo
#'   estritamente três colunas: \code{dir_file} (\code{character}), \code{file}
#'   (\code{character}) e \code{row} (\code{integer}). Se nenhuma correspondência
#'   for localizada, retorna um \code{tibble} de dimensão \eqn{0 \times 3}.
#'
#' @seealso
#' \code{\link[base]{list.files}},
#' \code{\link[base]{grep}},
#' \code{\link[purrr]{map}},
#' \code{\link[collapse]{rowbind}},
#' \code{\link[tibble]{tibble}}
#'
#' @references
#' Friedl, J. E. F. (2006). \emph{Mastering Regular Expressions} (3rd ed.).
#' O'Reilly Media.
#'
#' Wickham, H. (2019). \emph{Advanced R} (2nd ed.). Chapman and Hall/CRC.
#' \url{https://adv-r.hadley.nz/}
#'
#' R Core Team (2026). \emph{R: A Language and Environment for Statistical
#' Computing}. R Foundation for Statistical Computing, Vienna, Austria.
#' \url{https://www.R-project.org/}
#'
#' @examples
#' # Executa a busca por chamadas de biblioteca em scripts R no diretorio temporario
#' resultado <- FindInFile(
#'   dirRoot = tempdir(),
#'   filesFilter = "\\.[rR]$",
#'   textFilter = "library\\("
#' )
#' print(resultado)
#'
#' @export
FindInFile <- function(dirRoot = ".", filesFilter = "\\.*", textFilter = "\\.*"){
  
  # Valida se os argumentos de entrada sao vetores de caracteres escalares validos
  stopifnot(
    is.character(dirRoot), length(dirRoot) == 1L, !is.na(dirRoot),
    is.character(filesFilter), length(filesFilter) == 1L, !is.na(filesFilter),
    is.character(textFilter), length(textFilter) == 1L, !is.na(textFilter)
  )
  
  # Instancia o tibble padrao vazio para garantir estabilidade de tipo no retorno
  emptyTibble <- tibble::tibble(
    dir_file = character(0L),
    file = character(0L),
    row = integer(0L)
  )
  
  # Verifica a existencia fisica do diretorio raiz informado no sistema de arquivos
  if(!dir.exists(dirRoot)){
    # Interrompe a execucao com mensagem formatada via glue caso o caminho nao exista
    stop(glue::glue("O diretorio especificado nao existe: '{dirRoot}'."))
  }
  
  # Lista todos os arquivos de forma recursiva aplicando o filtro de expressao regular
  candidateFiles <- base::list.files(
    path = dirRoot,
    pattern = filesFilter,
    full.names = TRUE,
    recursive = TRUE,
    include.dirs = FALSE
  )
  
  # Filtra exclusivamente caminhos que apontam para arquivos regulares legiveis
  candidateFiles <- candidateFiles[!base::dir.exists(candidateFiles)]
  
  # Retorna imediatamente o tibble vazio caso nenhum arquivo atenda ao filtro inicial
  if(length(candidateFiles) == 0L){
    # Retorna a estrutura vazia padronizada sem realizar operacoes de leitura em disco
    return(emptyTibble)
  }
  
  # Executa a leitura e busca textual de forma vetorizada sobre a lista de arquivos
  matchedList <- purrr::map(candidateFiles, function(currentFile){
    
    # Realiza a leitura segura das linhas do arquivo suprimindo avisos de EOF incompleto
    fileLines <- tryCatch(
      base::readLines(con = currentFile, warn = FALSE, encoding = "UTF-8"),
      error = function(errCondition){
        # Retorna vetor de caracteres vazio em caso de falha de permissao ou leitura
        return(character(0L))
      }
    )
    
    # Verifica se o arquivo possui conteudo textual valido para ser inspecionado
    if(length(fileLines) == 0L){
      # Retorna nulo para descarte posterior caso o arquivo esteja vazio ou inacessivel
      return(NULL)
    }
    
    # Identifica os indices numericos das linhas que correspondem a expressao regular
    matchedRows <- base::grep(
      pattern = textFilter,
      x = fileLines,
      perl = TRUE
    )
    
    # Verifica se houve ao menos uma correspondencia do padrao textual no arquivo atual
    if(length(matchedRows) == 0L){
      # Retorna nulo caso nenhuma linha do arquivo satisfaca a expressao regular
      return(NULL)
    }
    
    # Constroi e retorna o tibble contendo os metadados das linhas localizadas
    tibble::tibble(
      dir_file = base::rep(currentFile, times = length(matchedRows)),
      file = base::rep(base::basename(currentFile), times = length(matchedRows)),
      row = as.integer(matchedRows)
    )
  })
  
  # Remove os elementos nulos resultantes de arquivos sem correspondencia na busca
  validMatches <- purrr::compact(matchedList)
  
  # Verifica se a lista consolidada de correspondencias encontra-se totalmente vazia
  if(length(validMatches) == 0L){
    # Retorna o tibble vazio pre-alocado mantendo o contrato estrito das colunas
    return(emptyTibble)
  }
  
  # Consolida a lista de tibbles em uma unica estrutura tabular de alta performance
  resultTibble <- collapse::rowbind(validMatches, return = "tibble")
  
  # Retorna o tibble final contendo todas as ocorrencias localizadas na varredura
  return(resultTibble)
}
####
## Fim
# 
