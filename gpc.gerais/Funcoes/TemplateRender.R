#' @title Renderizar um Template com Substituição de Marcadores
#'
#' @usage
#' TemplateRender(fileTemplate, tagsTemplate)
#'
#' @description
#' Lê um template de `gpc.templates` com \code{\link{TemplateRead}} e substitui os
#' marcadores delimitados por chaves duplas, no formato `{{tag}}`, pelos valores de
#' `tagsTemplate`.
#'
#' @details
#' Os pares de `tagsTemplate` são copiados como variáveis para o ambiente da função
#' (\code{\link[base]{list2env}}), e o texto é interpolado por \code{\link[glue]{glue}}
#' com os delimitadores `{{` e `}}`. Cada marcador é, portanto, avaliado como uma
#' expressão R nesse ambiente: um marcador sem tag correspondente gera erro de objeto
#' não encontrado, o que impede o envio ao banco de um SQL com marcadores remanescentes.
#'
#' A substituição equivale à composição
#' \deqn{T_i = \mathrm{sub}(\{\{k_i\}\}, v_i, T_{i-1}), \quad i = 1, \ldots, n,}
#' em que \eqn{(k_i, v_i)} são os pares de `tagsTemplate` e \eqn{T_0} é o template.
#' Chaves simples (`{x}`) não são interpretadas, o que preserva blocos PL/SQL e JSON.
#'
#' @section Fluxo Lógico:
#' 1. Valida que `tagsTemplate` é nomeado e que `R_DIR_TEMPLATE` está definida.
#' 1. Lê o template, sem o cabeçalho de documentação.
#' 1. Substitui os marcadores pelos valores das tags.
#'
#' @section Funções Chamadas:
#' \code{\link{TemplateRead}}, \code{\link[glue]{glue}}.
#'
#' @param fileTemplate Caractere de comprimento 1 com o nome do template, sem a extensão
#'   `.template` (ex.: `"oracle_create_table_inmemory_from_query.sql"`).
#' @param tagsTemplate Lista ou vetor nomeado com os valores dos marcadores; todos os
#'   elementos devem ter nome.
#'
#' @returns Objeto `glue` (caractere de comprimento 1) com o texto renderizado.
#'
#' @seealso \code{\link{TemplateRead}}, \code{\link{DbExecuteTemplate}}
#'
#' @references
#' Hester, J.; Bryan, J. glue: Interpreted String Literals.
#' \url{https://glue.tidyverse.org/reference/glue.html}
#'
#' @examples
#' \dontrun{
#' sqlCtas <- TemplateRender(
#'   fileTemplate = "oracle_create_table_inmemory_from_query.sql",
#'   tagsTemplate = list(tag_table_name = "IM_ML_CLIENTE_TREINO")
#' )
#' }
#'
#' @importFrom glue glue
#' @export
TemplateRender <- function(fileTemplate, tagsTemplate){
  
  # Validacao da estrutura do parametro de pares chave e valor
  if(is.null(names(tagsTemplate)) || any(names(tagsTemplate) == "")){ 
    stop("O parametro tagsTemplate deve ser um vetor ou lista nomeada.")
  }
  
  # Recuperacao do diretorio de templates configurado no ambiente
  dirTemplate <- Sys.getenv("R_DIR_TEMPLATE")
  
  # Validacao do preenchimento da variavel de ambiente do template
  if(dirTemplate == ""){ 
    stop("Variavel de ambiente R_DIR_TEMPLATE nao configurada.")
  }
  
  # Carrega o template
  templateContent <- TemplateRead(fileTemplate)
  
  # Copia cada tag como variavel do ambiente da funcao, para que o glue resolva
  # os marcadores {{tag}} pelos respectivos valores
  list2env(as.list(tagsTemplate), envir = environment())
  
  # Substitui as tags pelos conteudos; apenas chaves duplas sao delimitadores,
  # de modo que chaves simples do SQL ou do PL/SQL permanecem intactas
  templateContent <- glue::glue(
    glue::glue("{templateContent}"),
    .open = "{{", 
    .close = "}}"
  )
  
  # Retorno do texto final com todas as tags substituidas
  return(templateContent)
}
####
## Fim
#
