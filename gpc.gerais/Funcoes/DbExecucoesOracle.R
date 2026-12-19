#' Consultar queries em execução no Oracle
#'
#' @return
#' @export
#'
#' @examples
DbExecucoesOracle <- function(machine = "ludu"){
  
  execucoesOracle <- dbGetQuery(
    conn = ConexaoDB(),
    statement = str_c(
      "SELECT ",
      "  A.SID, ",
      "  A.SERIAL#, ",
      "  A.CLIENT_IDENTIFIER, ",
      "  A.MODULE, ",
      "  A.ACTION, ",
      "  A.CLIENT_INFO, ",
      "  A.PROGRAM, ",
      "  A.USERNAME, ",
      "  A.MACHINE, ",
      "  B.SQL_FULLTEXT, ",
      "  TO_CHAR(L.START_TIME, 'DD/MM HH24:MI') AS INICIO, ",
      "  DECODE(L.OPNAME, 'Hash Join', 'Hash Join', 'Index Fast Full Scan', 'Index Scan', 'Sort Output', 'Sort Output', 'Sort/Merge', 'Sort Merge', 'Table Scan', L.TARGET) AS OBJETO, ",
      "  L.SOFAR AS EXECUTADO, ",
      "  L.TOTALWORK AS TOTAL, ",
      "  TRUNC((L.SOFAR / NULLIF(L.TOTALWORK, 0)) * 100, 2) || '%' AS ANDAMENTO, ",
      "  TRUNC(L.ELAPSED_SECONDS / 86400) || ':' || TO_CHAR(TO_DATE(MOD(L.ELAPSED_SECONDS, 86400), 'SSSSS'), 'HH24:MI:SS') AS DECORRIDO, ",
      "  TRUNC(L.TIME_REMAINING / 86400) || ':' || TO_CHAR(TO_DATE(MOD(L.TIME_REMAINING, 86400), 'SSSSS'), 'HH24:MI:SS') AS RESTANTE, ",
      "  DECODE(L.UNITS, 'Blocks', 'Blk', '-') AS UNIDADE ",
      "FROM V$SESSION A ",
      "JOIN V$SQLAREA B ",
      "  ON A.SQL_ADDRESS = B.ADDRESS ",
      "LEFT JOIN GV$SESSION_LONGOPS L ",
      "  ON A.SID = L.SID ",
      " AND A.SERIAL# = L.SERIAL# ",
      " AND L.TIME_REMAINING > 0 ",
      "WHERE A.USERNAME = 'BDQ'",
      ifelse(is.character(machine), glue::glue("AND A.MACHINE = '{machine}' "), " "),
      "ORDER BY B.FIRST_LOAD_TIME DESC"
    )
  ) |> 
    as_tibble() |> 
    filter(
      !str_detect(SQL_FULLTEXT, "A.SID, B.SQL_FULLTEXT")
    )
  
  return(execucoesOracle)
}
####
## Fim
#