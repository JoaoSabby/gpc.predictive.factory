#' @title Gerar a Conversão de Tipo em SQL do Oracle
#'
#' @usage
#' DbCastSQL(tipo, expressaoAlvo = NULL, tamanho = NULL, decimais = NULL)
#'
#' @description
#' Motor central das funções `DbCastTo*`: gera a instrução SQL de conversão de tipo
#' do Oracle para uma expressão ou, quando a expressão é omitida, a lista de
#' metadados usada por \code{\link{DbCast}}.
#'
#' @details
#' Mapeamento dos tipos:
#'
#' | `tipo`        | SQL gerado                                | Exige                  |
#' |---------------|-------------------------------------------|------------------------|
#' | `"integer"`   | `CAST(x AS NUMBER(tamanho, 0))`           | `tamanho`              |
#' | `"double"`    | `CAST(x AS NUMBER(tamanho, decimais))`    | `tamanho`, `decimais`  |
#' | `"float"`     | `CAST(x AS BINARY_FLOAT)`                 | nada                   |
#' | `"character"` | `CAST(x AS VARCHAR2(tamanho))`            | `tamanho`              |
#' | `"date"`      | `CAST(x AS DATE)`                         | nada                   |
#' | `"logical"`   | `CAST(x AS NUMBER(1, 0))`                 | nada                   |
#'
#' O tipo `"float"` (`BINARY_FLOAT`) usa ponto flutuante binário de precisão simples:
#' é mais rápido que `NUMBER` em cálculos, mas não representa frações decimais
#' exatas e não deve ser usado em valores financeiros, chaves ou identificadores.
#'
#' Em `"date"`, uma coluna que já é `DATE` é mantida sem conversão para texto, o que
#' independe do `NLS_DATE_FORMAT` da sessão. Um texto `'AAAA-MM-DD'` é convertido pelo
#' `NLS_DATE_FORMAT`: o formato `'YYYY-MM-DD HH24:MI:SS'`, definido por
#' `CONFIGURAR_SESSAO_OLAP.sql`, aceita o texto sem a hora.
#' Com `TO_DATE(x, 'YYYY-MM-DD')`, uma coluna `DATE` passaria por texto com a hora e
#' falharia com ORA-01830.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCastSQL, code = FALSE),
#'   "DbCastSQL_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbCastSQL, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbCastSQL_dependencias")`
#'
#' @param tipo Caractere: `"integer"`, `"double"`, `"float"`, `"character"`, `"date"`
#'   ou `"logical"`.
#' @param expressaoAlvo Caractere com a expressão SQL (ex.: `'"Cli"'` ou `"1"`). Se
#'   `NULL`, a função retorna os metadados.
#' @param tamanho Inteiro com a quantidade de dígitos ou de caracteres.
#' @param decimais Inteiro com as casas decimais (somente `"double"`).
#'
#' @returns Lista `list(tipo, tamanho, decimais)`, quando `expressaoAlvo` é `NULL`, ou
#'   objeto `sql` (\pkg{dbplyr}) com a instrução de conversão.
#'
#' @seealso \code{\link{DbCast}}, \code{\link{DbCastToInteger}},
#'   \code{\link{DbCastToDate}}
#'
#' @references
#' Oracle Database SQL Language Reference 19c: CAST.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CAST.html}
#'
#' Oracle Database SQL Language Reference 19c: Data Types.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/Data-Types.html}
#'
#' @examples
#' \dontrun{
#' DbCastSQL(tipo = "integer", tamanho = 9)
#' DbCastSQL(tipo = "integer", expressaoAlvo = '"Cli"', tamanho = 9)
#' }
#'
#' @importFrom dbplyr sql
#' @importFrom glue glue
#' @export
DbCastSQL <- function(tipo, expressaoAlvo = NULL, tamanho = NULL, decimais = NULL){
  
  # Verifica se o tipo exige tamanho e se ele foi omitido
  if(tipo %in% c("integer", "character") && is.null(tamanho)){
    
    # Interrompe a execucao avisando a falta do tamanho
    stop(glue("ERRO: O tipo \"{tipo}\" precisa do \"tamanho\""))
  }
  
  # Verifica se o tipo e double e se falta tamanho ou decimais
  if(tipo == "double" && (is.null(tamanho) || is.null(decimais))){
    
    # Interrompe a execucao avisando a falta de parametros numericos
    stop(glue("ERRO: O tipo \"double\" precisa de \"tamanho\" e \"decimais\""))
  }
  
  # Verifica se a expressao alvo nao foi fornecida (modo de uso dentro do DbCast)
  if(is.null(expressaoAlvo)){
    
    # Cria uma lista de metadados e armazena no objeto "metadadosCast"
    metadadosCast <- list(
      tipo = tipo, 
      tamanho = tamanho, 
      decimais = decimais
    )
    
    # Retorno da funcao no modo metadados
    return(metadadosCast)
  }
  
  # Avalia se o tipo de dado solicitado pelo usuario e um numero inteiro
  if(tipo == "integer"){
    
    # Monta a instrucao SQL para conversao fisica em numero sem casas decimais e guarda na variavel "comandoSQL"
    comandoSQL <- glue("CAST({expressaoAlvo} AS NUMBER({tamanho}, 0))")
    
    # Avalia se o tipo solicitado e um numero decimal de precisao fixa
  } else if(tipo == "double"){
    
    # Monta a instrucao SQL cravando o tamanho total e a quantidade de casas decimais esperadas
    comandoSQL <- glue("CAST({expressaoAlvo} AS NUMBER({tamanho}, {decimais}))")
    
    # Avalia se o tipo solicitado e um numero de ponto flutuante binario
  } else if(tipo == "float"){
    
    # Monta a instrucao SQL convertendo para o tipo nativo de alta performance do Oracle (BINARY_FLOAT)
    comandoSQL <- glue("CAST({expressaoAlvo} AS BINARY_FLOAT)")
    
    # Avalia se o tipo solicitado e uma string ou texto categorico
  } else if(tipo == "character"){
    
    # Monta a instrucao SQL limitando o campo ao tamanho maximo de caracteres estipulado (VARCHAR2)
    comandoSQL <- glue("CAST({expressaoAlvo} AS VARCHAR2({tamanho}))")
    
    # Avalia se o tipo solicitado e estritamente uma data
  } else if(tipo == "date"){
    
    # Monta a instrucao SQL formatando o valor como uma data pura no banco de dados
    # CAST preserva uma coluna DATE sem passar por texto (independe do NLS_DATE_FORMAT)
    comandoSQL <- glue("CAST({expressaoAlvo} AS DATE)")
    
    # Avalia se o tipo solicitado e um valor logico/booleano (TRUE/FALSE)
  } else if(tipo == "logical"){
    
    # Monta a instrucao SQL usando o padrao Oracle de um unico digito numerico para maxima otimizacao de memoria RAM
    comandoSQL <- glue("CAST({expressaoAlvo} AS NUMBER(1, 0))")
    
    # Captura qualquer outro tipo de dado que nao tenha sido explicitamente mapeado nas regras acima
  } else {
    
    # Interrompe a execucao do script imediatamente e exibe no console o erro contendo o tipo nao reconhecido
    stop(glue("ERRO: O tipo \"{tipo}\" nao e reconhecido"))
  }
  
  # Transforma a string de texto puro em um objeto formal reconhecido pelo motor de traducao do banco de dados
  querySQL <- sql(comandoSQL)
  
  # Retorno da funcao no modo instrucao SQL
  return(querySQL)
}
####
## Fim
#
