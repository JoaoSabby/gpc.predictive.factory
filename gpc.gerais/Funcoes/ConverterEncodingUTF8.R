#' Converter vetor para encoding UTF-8
#'
#' @param vetorCharacter 
#'
#' @return
#' @export
#'
#' @examples
ConverterEncodingUTF8 <- function(vetorCharacter){
  
  #### Validacao dos parametros ####
  if(missing("vetorCharacter")){
    ErroParametroNaoInformado("vetorCharacter")
  }
  
  #### Processamento ####
  
  # Se possui mais que 1000 elementos
  if(length(vetorCharacter) > 1e4){
    encodingAtual <- DetectarEncoding(vetorCharacter[1:1e4])
  } else {
    encodingAtual <- DetectarEncoding(vetorCharacter)
  }
  
  # Se nao for UTF-8
  if(encodingAtual != "UTF-8"){
    vetorCharacter <- iconv(
      x = vetorCharacter, 
      from = encodingAtual, 
      to = "UTF-8",
      sub = ""
    )
  }
  
  # Retorno da funcao
  return(vetorCharacter)
}
####
## Fim
#