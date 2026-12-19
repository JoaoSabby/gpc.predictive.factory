#' @title Referenciar Tabela do Oracle Database
#'
#' @usage
#' Db(
#'   tabela,
#'   useDataMax = FALSE,
#'   percAmostra = 100L,
#'   exibirTabela = TRUE
#' )
#'
#' @description
#' Cria uma referência preguiçosa (`tbl` do \pkg{dbplyr}) para uma tabela do Oracle
#' Database 19c. O nome pode ser informado como prefixo, nome lógico ou nome físico
#' cadastrado em `metadadosDatabase$NomesTabelas`. O acesso ao Oracle é feito pelo
#' `ROracle` ou pelo DuckDB, conforme a opção global `oracle_r`.
#'
#' @details
#' A resolução do nome segue a ordem: prefixo (`Prefixo`), nome lógico (`Tabela`) e
#' nome físico (`Nome`). Um nome não cadastrado é usado como recebido, com prefixo
#' exibido como `???`. Com `percAmostra` diferente de 100, a origem passa a ser a
#' tabela de amostra `AMOSTRA_<percAmostra>_<tabela>`.
#'
#' A conexão é escolhida pela opção `getOption("oracle_r", "ROracle")`:
#'
#' | Valor | Conexão | Onde a consulta é processada |
#' |---|---|---|
#' | `"ROracle"` (padrão) | \code{\link{ConexaoDB}} | Oracle Database, em SQL do Oracle |
#' | `"duckdb_oracle"` | \code{\link{DuckdbConnection}} (catálogo `ora`) | DuckDB |
#'
#' No modo DuckDB, o Oracle recebe apenas os filtros e as colunas da consulta.
#'
#' O acesso pelo DuckDB concentra a leitura em um único motor, independente da
#' linguagem de orquestração, o que facilita uma futura migração do R para outra
#' linguagem. Nesse modo, junções e agregações são executadas no DuckDB, e funções que
#' gravam no Oracle por SQL do Oracle, como \code{\link{DbCreateTableMemoryFromQuery}},
#' continuam a exigir o modo `"ROracle"`.
#'
#' Os hints do otimizador não são definidos aqui: são aplicados ao comando completo por
#' \code{\link{DbHints}}. Com `"ROracle"`, se a criação da referência falhar, a conexão
#' global `conexaoDB` é descartada e a operação é repetida com uma nova conexão.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Db, prefix = "##", code = FALSE, narrow = TRUE),
#'   "Db_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função em estágio homologado. Na versão 0.2.0 do projeto, os parâmetros de hint
#' (`exibirHints`, `hintsON`, `hint*` e `hintsAdditional`) foram removidos em favor de
#' \code{\link{DbHints}}, e foi incluída a opção `oracle_r`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Db, max_depth = 2, show_imports = "packages",
#'   lines = FALSE), "Db_dependencias")`
#'
#' @param tabela Caractere. Prefixo, nome lógico ou nome físico da tabela.
#' @param useDataMax Lógico. Reservado; o valor não é utilizado pela implementação atual.
#' @param percAmostra Inteiro entre 1 e 100. Percentual da tabela de amostra a ser
#'   referenciada; com 100, usa a tabela completa.
#' @param exibirTabela Lógico. Exibe no console o nome da tabela, o prefixo e a conexão.
#'
#' @returns Objeto `tbl_lazy` (\pkg{dbplyr}) com a referência preguiçosa à tabela, na
#'   conexão `ROracle` ou na conexão DuckDB (catálogo `ora`).
#'
#' @seealso \code{\link{DbHints}}, \code{\link{ConexaoDB}},
#'   \code{\link{DuckdbConnection}}, \code{\link[dplyr]{tbl}}
#'
#' @references
#' Oracle. Oracle Database 2 Day + Data Warehousing Guide 19c.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/dwhsg/}
#'
#' DuckDB. Oracle community extension.
#' \url{https://duckdb.org/community_extensions/extensions/oracle.html}
#'
#' @examples
#' \dontrun{
#' # Acesso pelo ROracle (padrao)
#' clientes <- Db("CLIENTE")
#'
#' # Acesso pelo DuckDB, com o Oracle anexado como ora
#' options(oracle_r = "duckdb_oracle")
#' clientes <- Db("CLIENTE")
#' }
#'
#' @importFrom cli make_ansi_style style_underline
#' @importFrom dbplyr in_schema
#' @importFrom dplyr filter pull tbl
#' @importFrom glue glue
#' @importFrom stringr str_remove
#' @export
Db <- function(
    tabela,
    useDataMax = FALSE,
    percAmostra = 100L,
    exibirTabela = TRUE
){

  ## Nome da tabela
  # Ajusta padrao
  tabela <- toupper(tabela)
  
  # Filtra e extrai a denominacao oficial da tabela baseada em metadados de prefixo
  if(tolower(tabela) %in% metadadosDatabase$NomesTabelas$Prefixo){
    
    # Guarda o prefixo
    prefixo <- tabela
    
    # Busca o nome
    tabela <- metadadosDatabase$NomesTabelas |>
      dplyr::filter(Prefixo == tolower(tabela)) |>
      dplyr::pull(Nome)
    
    # Filtra a localizacao caso o padrao recebido seja explicitamente o nome da tabela
  } else if(tolower(tabela) %in% metadadosDatabase$NomesTabelas$Tabela){
    
    # Guarda o prefixo
    prefixo <- tolower(str_remove(tabela, "BIG"))
    
    # Busca o nome
    tabela <- metadadosDatabase$NomesTabelas |>
      dplyr::filter(Tabela == tolower(tabela)) |>
      dplyr::pull(Nome)
    
  } else if(tabela %in% metadadosDatabase$NomesTabelas$Nome){

    # Busca o nome
    prefixo <- metadadosDatabase$NomesTabelas |>
      dplyr::filter(Nome == tabela) |>
      dplyr::pull(Prefixo)
  } else {
    prefixo <- "???"
  }   
  
  # Usa a tabela de amostra (AMOSTRA_<perc>_<tabela>) quando o percentual e menor que 100
  if(percAmostra != 100){
    tabela <- glue::glue("AMOSTRA_{percAmostra}_{tabela}")
  }

  ## Conexao
  # Modo de acesso ao Oracle definido pela opcao global oracle_r
  modoOracle <- getOption("oracle_r", "ROracle")
  if(!modoOracle %in% c("ROracle", "duckdb_oracle")){
    stop("A opcao oracle_r deve ser 'ROracle' ou 'duckdb_oracle'.")
  }

  ## Referencia preguicosa
  if(modoOracle == "duckdb_oracle"){
    # Pelo DuckDB: tabela do Oracle no catalogo ora, anexado por DuckdbConnection()
    conexaoTabela <- dplyr::tbl(DuckdbConnection(), dbplyr::in_schema("ora", tabela))
  } else {
    # Pelo ROracle: referencia direta a tabela no Oracle
    conexaoTabela <- try(
      expr = dplyr::tbl(ConexaoDB(), tabela),
      silent = TRUE
    )
    # Em falha, descarta a conexao global e tenta novamente com uma nova conexao
    if(inherits(conexaoTabela, "try-error")){
      suppressWarnings(rm(conexaoDB, envir = .GlobalEnv))
      conexaoTabela <- dplyr::tbl(ConexaoDB(), tabela)
    }
  }

  ## Console e log
  # Exibe no console o nome da tabela, o prefixo e a conexao, quando solicitado
  if(exibirTabela){
    corTabela <- cli::make_ansi_style("#3ba1f5")
    nomeExibido <- cli::style_underline(tabela)
    textoTabela <- glue::glue("  \u2570\u2500 {nomeExibido} [{prefixo}] ({modoOracle})")
    cat(corTabela(textoTabela), "\n", sep = "")
  }
  # Registra no log a tabela consultada, quando o log estiver ativo
  if(parSys$DbLog){
    Log("Tabela consultada: ", tabela)
  }

  ## Retorno
  # Referencia preguicosa da tabela
  return(conexaoTabela)
}
####
## Fim
#
