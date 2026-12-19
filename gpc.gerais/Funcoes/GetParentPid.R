#' Obtem o PID do processo pai no sistema operacional
#'
#' Funcao utilitaria para consultar, via comando `ps`, qual e o PID do processo
#' pai de um determinado processo no sistema operacional.
#'
#' Essa funcao e util em cenarios com `future::multicore`, `crew`, `targets`
#' ou qualquer outro mecanismo que crie processos filhos, porque permite
#' identificar a relacao pai-filho entre os PIDs observados no Linux.
#'
#' @param pid Inteiro positivo. PID do processo cujo pai sera consultado.
#'   O default e `Sys.getpid()`, isto e, o processo R atual.
#'
#' @return Um inteiro com o PID do processo pai.
#'
#' @details
#' A funcao executa o comando do sistema:
#'
#' `ps -o ppid= -p <pid>`
#'
#' O resultado e convertido para inteiro e retornado ao usuario.
#'
#' Essa abordagem depende da disponibilidade do comando `ps` no sistema
#' operacional, sendo apropriada para ambientes Linux e Unix-like.
#'
#' @keywords internal
GetParentPid <- function(pid = Sys.getpid()) {
  
  # Executa o comando do sistema para consultar o PID pai do processo informado
  resultado <- tibble(
    PID = as.integer(pid),
    PPID = system2(
      "ps",
      args = c("-o", "ppid=", "-p", as.character(pid)),
      stdout = TRUE
    ) |> 
      str_squish() |> 
      as.integer()
  ) 
  
  # Remove espacos em branco e converte o resultado para inteiro
  as.integer(resultado)
}
####
## Fim
# 