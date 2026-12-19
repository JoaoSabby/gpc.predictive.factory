#' Padronizar character
#'
#' @param vetorCharacter Um vetor de character
#' @param espaco 
#'
#' @return
#' @export
#'
#' @examples
PadronizarCharacter <- function(vetorCharacter, espaco = TRUE, encodingToUTF8 = TRUE){
  
  # Se for NA em todo vetor
  if(all(is.na(vetorCharacter))){
    # Retorna todo vetor
    return(vetorCharacter)
  }
  
  # Converter para texto
  vetorCharacter <- as.character(vetorCharacter)
  
  # Conversao "NA" para NA
  vetorCharacter <- na_if(vetorCharacter, "NA")
  
  # Conversao '' para NA
  vetorCharacter <- na_if(vetorCharacter, "''")
  
  # Conversao '""' para NA
  vetorCharacter <- na_if(vetorCharacter, '""')
  
  # Se for NA em todo vetor
  if(all(is.na(vetorCharacter))){
    # Retorna todo vetor
    return(vetorCharacter)
  }
  
  # Se deve converter o encoding para UTF-8
  if(encodingToUTF8){
    # Converte encoding para UTF-8
    vetorCharacter <- ConverterEncodingUTF8(vetorCharacter)
  }
  
  # Converte para maiusculo
  vetorCharacter <- toupper(vetorCharacter)
  
  # Elimina acentos
  vetorCharacter <- chartr(
    old = "ÁÉÍÓÚÀÈÌÒÙÂÊÎÔÛÃÕÑÄËÏÖÜŸÇ¹²³´`^~¨*¢£¬§°ºª@#�",
    new = "AEIOUAEIOUAEIOUAONAEIOUYC123                  ",
    x = vetorCharacter
  )
  
  # Elimina espacos excedentes no inicio, no meio e no fim
  vetorCharacter <- str_squish(vetorCharacter)
  
  # Conversao " " para NA
  vetorCharacter <- na_if(vetorCharacter, " ")
  
  # Conversao "" para NA
  vetorCharacter <- na_if(vetorCharacter, "")
  
  # Se nao permite espaco entre textos
  if(!espaco){
    # Substitui espacos por "_"
    vetorCharacter <- str_replace_all(
      string = vetorCharacter,
      pattern = " ",
      replacement = "_"
    )
  }
  
  # Retorno da funcao
  return(vetorCharacter)
}
####
## Fim
#