#' Finalizacao da Captura e Extracao de Pacotes
#' 
#' @description Encerra o Rprof, processa a arvore de execucao e mapeia a origem dos pacotes utilizados.
#' 
#' @param removerLog Valor logico que determina se o arquivo temporario deve ser deletado (padrao TRUE).
#' 
#' @return Retorna invisivelmente um vetor de texto com os pacotes externos identificados.
#' 
#' @examples
#' GetPackagesUsedIni()
#' FuncaoEspecifica
#' GetPackagesUsedFim()
GetPackagesUsedFim <- function(removerLog = TRUE) {
  
  # Desliga o motor do profiler imediatamente
  Rprof(NULL)
  
  # Recupera o mesmo caminho de log estabelecido pelo Ini()
  arquivoLog <- stringr::str_c(tempdir(), "/profiler_execucao.out")
  
  # Le a estrutura de execucao capturada
  dadosPerfil <- summaryRprof(filename = arquivoLog)
  nomesFuncoes <- rownames(dadosPerfil$by.total)
  
  # Inicializa o vetor de resultados
  listaPacotes <- character(0)
  
  # Inspeciona cada funcao capturada no motor
  for(nomeAtual in nomesFuncoes){
    
    nomeLimpo <- stringr::str_remove_all(nomeAtual, "\"")
    locaisEncontrados <- find(nomeLimpo)
    
    if(length(locaisEncontrados) > 0){
      
      localPrincipal <- locaisEncontrados[1]
      
      if(stringr::str_detect(localPrincipal, "^package:")){
        nomePacote <- stringr::str_remove(localPrincipal, "^package:")
        listaPacotes <- c(listaPacotes, nomePacote)
      }
    }
  }
  
  # Filtra valores unicos e remove pacotes estruturais nativos do R
  pacotesUnicos <- unique(listaPacotes)
  pacotesBase <- c("base", "methods", "stats", "graphics", "grDevices", "utils", "datasets")
  pacotesFinais <- pacotesUnicos[!pacotesUnicos %in% pacotesBase]
  
  # Realiza a limpeza do disco
  if(removerLog){
    unlink(arquivoLog)
  }
  
  # Retorna pacotes utilizados
  return(pacotesFinais)
}
####
## Fim
#