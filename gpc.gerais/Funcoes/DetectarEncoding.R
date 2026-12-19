#' Detectar encoding com maior probabilidade
#'
#' @param vetorCharacter 
#'
#' @return
#' @export
#'
#' @examples
DetectarEncoding <- function(vetorCharacter){
  
  #### Valida parametros ####
  if(missing("vetorCharacter")){
    ErroParametroNaoInformado("vetorCharacter")
  }
  if(!(is.character(vetorCharacter) | is.factor(vetorCharacter))){
    # Retorno assumindo UTF-8
    return("UTF-8")
  }
  
  # Busca o encoding com maior probabilidade
  encodingDetectado <- try(
    expr = {
      stri_enc_detect(vetorCharacter[1:1e4]) |> 
        bind_rows() |> 
        as_tibble() |> 
        select(-Language) |> 
        group_by(Encoding) |> 
        summarise(MediaConfidence = mean(Confidence, na.rm = FALSE)) |> 
        ungroup() |> 
        arrange(desc(MediaConfidence)) |> 
        filter(!grepl("^IBM", Encoding)) |> # Remove encodings que começam com "IBM" alterado em 26/06/25
        select(Encoding) |> 
        slice(1) |> 
        pull()
    },
    silent = TRUE
  )
  
  # Se variavei foi rejeitada
  if(is.na(encodingDetectado) | class(encodingDetectado) == "try-error"){
    # Retorno assumindo UTF-8
    return("UTF-8")
  }
  
  # Retorno da funcao
  return(encodingDetectado)
}
####
## Fim
#
