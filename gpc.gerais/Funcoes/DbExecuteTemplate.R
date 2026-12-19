#' @title Executar um Template SQL e Retornar o Resultado
#'
#' @usage
#' DbExecuteTemplate(fileTemplate, tagsTemplate)
#'
#' @description
#' Renderiza um template SQL com \code{\link{TemplateRender}}, executa a consulta no
#' Oracle e retorna o resultado com as colunas de texto higienizadas.
#'
#' @details
#' O SQL renderizado passa ainda por \code{\link[glue]{glue_sql}}, de modo que trechos
#' entre chaves remanescentes são interpolados. Nas colunas de texto do resultado,
#' quebras de linha e aspas são removidas e os espaços são normalizados
#' (\code{\link[stringr]{str_squish}}).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbExecuteTemplate, code = FALSE),
#'   "DbExecuteTemplate_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbExecuteTemplate, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbExecuteTemplate_dependencias")`
#'
#' @param fileTemplate Caractere com o nome do arquivo de template.
#' @param tagsTemplate Lista nomeada com os valores das tags do template.
#'
#' @returns `data.frame` com o resultado da consulta; para bloco PL/SQL, como o CTAS,
#'   retorna de forma invisível o valor lógico devolvido pelo `ROracle`.
#'
#' @seealso \code{\link{TemplateRender}}, \code{\link{DbExists}}
#'
#' @references
#' Hester, J.; Bryan, J. glue: Interpreted String Literals. glue_sql.
#' \url{https://glue.tidyverse.org/reference/glue_sql.html}
#'
#' @examples
#' \dontrun{
#' DbExecuteTemplate(
#'   fileTemplate = "query_exists_record.sql",
#'   tagsTemplate = list(tag_query_sql = "SELECT 1 FROM DUAL")
#' )
#' }
#'
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr across mutate
#' @importFrom glue glue_sql
#' @importFrom stringr str_remove_all str_squish
#' @importFrom tidyselect where
#' @export
DbExecuteTemplate <- function(fileTemplate, tagsTemplate){
  
  # Monta query script
  queryScript <- TemplateRender(
    fileTemplate = fileTemplate,
    tagsTemplate = tagsTemplate
  )
  
  # Resultado da query
  result <- dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue_sql(queryScript, .con = ConexaoDB())
  )

  # Bloco PL/SQL (como o CTAS) devolve TRUE, sem tabela para tratar
  if(!is.data.frame(result)){
    return(invisible(result))
  }

  # Limpa quebras de linha e aspas das colunas de texto
  result <- result |> 
    mutate(
      across(
        .cols = where(is.character), 
        .fns = \(x) stringr::str_squish(stringr::str_remove_all(x, "[\r\n\"']"))
      )
    )

  # Retorna resultado
  return(result)
}
####
## Fim
# 
