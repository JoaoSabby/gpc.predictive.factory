#' Cria projeto
#'
#' @param nomeProjeto Nome do projeto
#'
#' @returns
#' @export
#'
#' @examples
CriarProjeto <- function(nomeProjeto){
  
  # Trata a string para garantir que o prefixo "gpc." seja unico
  if(str_detect(nomeProjeto, "^gpc.")){
    nomePastaNova <- str_c(parSys$DirProjetos, nomeProjeto)
  } else {
    nomePastaNova <- str_c(parSys$DirProjetos, "gpc.", nomeProjeto)
  }
  
  # Pasta com template
  pastaTemplate <- str_c(parSys$DirProjetos, "gpc.templates")
  
  # Travas de seguranca da infraestrutura
  if(!dir.exists(pastaTemplate)){
    stop(str_c("Erro: A pasta", pastaTemplate, "nao foi encontrada no diretorio atual."))
  }
  
  # Se o projeto ja existe
  if(dir.exists(nomePastaNova)) {
    return(invisible(TRUE))
  }
  
  # Cria a nova pasta
  dir.create(nomePastaNova)
  
  # Copiar arquivos modelo de projeot
  arquivosTemplate <- str_c(
    parSys$DirProjetos, "gpc.templates/", c("_Main.R", "gpc.templates.Rproj")
  )
  
  # Copia arquivos
  file.copy(
    from = arquivosTemplate, 
    to = nomePastaNova, 
    recursive = TRUE
  )
  
  # Renomeia
  file.rename(
    from = file.path(nomePastaNova, "gpc.template.Rproj"), 
    to = file.path(nomePastaNova, str_c(nomeProjeto, ".Rproj"))
  )
  
  # 6. Feedback de sucesso no console
  message(paste("Sucesso! O projeto", nomePastaNova, "foi instanciado perfeitamente"))
  
  # Retorno invisivel
  return(invisible(TRUE))
}
####
## Fim
#
