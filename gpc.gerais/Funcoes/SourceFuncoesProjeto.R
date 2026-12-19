#' @title Carregar as Funções de um Projeto
#'
#' @usage
#' SourceFuncoesProjeto(projeto, compilar = getOption("LoadCompileFunction", FALSE))
#'
#' @description
#' Carrega no ambiente global todos os arquivos `.R` da pasta `Funcoes` do projeto e,
#' opcionalmente, compila as funções em bytecode.
#'
#' @details
#' A pasta é `<DirProjetos>/<projeto>/Funcoes`, sem recursão. Cada arquivo é carregado
#' com \code{\link[base]{sys.source}}; uma falha interrompe a carga com o nome do
#' arquivo. Com `compilar = TRUE`, a função de mesmo nome do arquivo é compilada por
#' \code{\link[compiler]{cmpfun}} com nível de otimização 3, o que pressupõe a regra de
#' uma função por arquivo, com o nome do arquivo.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(SourceFuncoesProjeto, code = FALSE),
#'   "SourceFuncoesProjeto_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(SourceFuncoesProjeto, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "SourceFuncoesProjeto_dependencias")`
#'
#' @param projeto Caractere com o nome da pasta do projeto.
#' @param compilar Lógico. Compila as funções. Padrão: opção `LoadCompileFunction`
#'   ou `FALSE`.
#'
#' @returns `NULL`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link[base]{sys.source}}, \code{\link[compiler]{cmpfun}}
#'
#' @references
#' Tierney, L. A Byte Code Compiler for R.
#' \url{https://homepage.stat.uiowa.edu/~luke/R/compiler/compiler.pdf}
#'
#' @examples
#' \dontrun{
#' SourceFuncoesProjeto("gpc.predictive.factory")
#' }
#'
#' @importFrom cli cli_alert_info col_silver style_underline
#' @importFrom compiler cmpfun
#' @importFrom glue glue_col
#' @importFrom purrr walk
#' @importFrom stringr str_c
#' @importFrom tools file_path_sans_ext
#' @export
SourceFuncoesProjeto <- function(projeto, compilar = getOption("LoadCompileFunction", FALSE)){
  
  if(missing("projeto")){
    ErroParametroNaoInformado("projeto")
  }
  
  #### Carrega funcoes ####
  purrr::walk(
    .x = list.files(
      path = file.path(Sys.getenv("DirProjetos"), projeto, "Funcoes", fsep ="/"),
      pattern = ".*\\.R$",
      all.files = FALSE,
      full.names = TRUE,
      recursive = FALSE,
      ignore.case = TRUE,
      include.dirs = FALSE
    ),
    .f = \(functionFile){
      
      tryCatch(
        expr = sys.source(
          file = functionFile, 
          envir = .GlobalEnv, 
          chdir = FALSE, 
          keep.source = FALSE, 
          keep.parse.data = FALSE
        ),
        
        error = function(e) stop(glue::glue_col("{red Erro na carga da função do arquivo:\n{bold {functionFile}}}"))
      )
      
      # Se deve compilar as funcoes
      if(compilar){
        
        # Nome da funcao
        functionName <- tools::file_path_sans_ext(basename(functionFile))
        
        # Compila funcao
        assign(
          x     = functionName,
          value = compiler::cmpfun(
            f = get(functionName, envir = .GlobalEnv),
            options = list(
              optimize = 3L,
              suppressAll = TRUE
            )
          ),
          envir = .GlobalEnv
        )
      }
      
      invisible()
    } 
  )
  
  # Mensagem
  textoInterno <- stringr::str_c("Funções do projeto ", cli::style_underline(projeto), " carregadas com sucesso!")
  cli::cli_alert_info("{cli::col_silver(textoInterno)}")
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
