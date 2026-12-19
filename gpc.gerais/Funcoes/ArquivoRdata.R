#' @title Montar o Caminho de Arquivo .Rdata de Cache
#'
#' @usage
#' ArquivoRdata(projeto, arquivo, amostra = FALSE)
#'
#' @description
#' Monta o caminho `<DirDados>/<projeto>/Cache/<arquivo>[_Amostra].Rdata` e cria a pasta
#' `Cache` do projeto, quando ainda não existe.
#'
#' @details
#' A pasta base vem da variável de ambiente `DirDados`. A criação da pasta não é
#' recursiva: a pasta do projeto deve existir. O sufixo `_Amostra` é acrescentado
#' quando `amostra = TRUE`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ArquivoRdata, code = FALSE),
#'   "ArquivoRdata_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ArquivoRdata, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ArquivoRdata_dependencias")`
#'
#' @param projeto Caractere com o nome da pasta do projeto.
#' @param arquivo Caractere com o nome do arquivo, sem extensão.
#' @param amostra Lógico. Indica se o arquivo corresponde a dados de amostra.
#'
#' @returns Caractere com o caminho completo do arquivo `.Rdata`.
#'
#' @seealso \code{\link[base]{save}}, \code{\link[base]{load}}
#'
#' @references
#' R Core Team. The R Base Package: save.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/save.html}
#'
#' @examples
#' \dontrun{
#' save(dados, file = ArquivoRdata("gpc.predictive.factory", "dados"))
#' }
#'
#' @importFrom stringr str_c
#' @export
ArquivoRdata <- function(projeto, arquivo, amostra = FALSE){

  #### Valida parametros ####
  if(missing("projeto")){
    ErroParametroNaoInformado("projeto")
  }
  # Valida o nome do arquivo
  if(missing("arquivo")){
    ErroParametroNaoInformado("arquivo")
  }
  
  #### Processamento ####
  
  # Monta pasta
  pasta <- file.path(Sys.getenv("DirDados"), projeto, "Cache/")
  
  # Se pasta nao existe cria
  if(!dir.exists(pasta)){
    dir.create(pasta)
  }
  
  # Monta endereco do arquivo 
  arquivoRdata <- str_c(
    pasta, 
    arquivo, 
    ifelse(
      test = amostra,
      yes = "_Amostra",
      no = ""
    ),
    ".Rdata"
  )
  
  # Retorno da funcao
  return(arquivoRdata)
}
####
## Fim
#
