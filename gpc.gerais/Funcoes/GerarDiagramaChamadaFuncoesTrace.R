#' Gera grafico de chamadas de funcoes
#'
#' @return
#' @export
#'
#' @examples
GerarDiagramaChamadaFuncoesTrace <- function(){
  
  p_load(DiagrammeR)
  
  dados <- HierarquiaChamadaFuncoesTrace()
  
  dados %<>% 
    as_tibble |> 
    rowid_to_column(var = "SequenciaExecucao") |> 
    rename(
      Chamada = Linha
    ) |> 
    mutate(
      Nivel = str_count(Chamada, " ")
    ) 
  
  texto <- dados |>
    GerarDadosDiagramaChamadaFuncoesTrace() 
  
  entradaDiagrama <- "digraph trace_funcoes {\n node [shape = box,\n fontname = Helvetica]\n"
  entradaDiagrama %<>% 
    str_c(texto, "}") 
  
  return(grViz(entradaDiagrama))
}
