#' Verifica funcoes que estao sendo utilizadas
#'
#' @param projeto 
#'
#' @return
#' @export
#'
#' @examples
VerificarFuncoesUtilizadas <- function(projeto){
  
  # Lista de funcoes do projeto
  funcoes <- dir(
    path = str_c(parSys$DirProjetos, projeto, "/Funcoes"),
    pattern = "\\.R$"
  ) |> 
    str_remove("\\.R$")
  
  # Scripts
  arquivosScripts <- dir(
    path = str_c(parSys$DirProjetos, projeto),
    pattern = "\\.R$",
    full.names = TRUE,
    recursive = TRUE
  ) 
  
  # Resultados
  resultado <- tibble(
    ArquivoScript = character(),
    Funcao = character(),
    Utiliza = logical()
  )
  
  # Busca arquivos de scripts do projeto
  for(arquivoScript in arquivosScripts){
    
    script <- read_file(
      file = arquivoScript
    ) 
    
    # Busca uso das funcoes
    for(funcao in funcoes){
      
      resultado %<>% 
        add_row(
          ArquivoScript = arquivoScript,
          Funcao = funcao,
          Utiliza = script |> 
            str_detect(
              pattern = funcao
            )
        )
    }
  }
  
  # Remove funcoes chamadas em Backup e Sandbox
  resultado %<>% 
    filter(
      !str_detect(
        string = ArquivoScript,
        pattern = "Backup|SandBox"
      )
    )
  
  # Sumariza frequencia de uso das funcoes
  resultado %<>% 
    group_by(Funcao) |> 
    summarise(
      FrequenciaUso = sum(Utiliza)
    ) |> 
    ungroup() |> 
    mutate(
      FrequenciaUso = (FrequenciaUso - 1L) |> 
        as.integer()
    ) |> 
    arrange(FrequenciaUso, Funcao)
  
  # Retorno da funcao
  return(resultado) 
}
####
## Fim
#
