#' Carregar coordenadas geograficas por CEP
#'
#' @return
#' @export
#'
#' @examples
CarregarCEP_Endereco <- function(){
  
  # Arquivo cache
  arquivoCache <- ArquivoCache(
    projeto = "gpc.gerais",
    arquivo = "CEP_Endereco",
    amostra = FALSE
  )
  
  # Carrega cache
  if(file.exists(arquivoCache)){
    
    dados <- CarregarCache(
      arquivoCache = arquivoCache
    )
    
    return(dados)
  }
  
  # Carrega endereco
  dados <- fread(
    file = str_c(
      Sys.getenv("DirDados"), "gpc.gerais/Dados/CEP_Endereco.csv"
    ),
    sep = ";",
    header = FALSE
  ) |> 
    as_tibble() |> 
    separate(
      col = V1,
      into = str_c("V", 1:6),
      sep = "\t"
    ) |> 
    transmute(
      CEP = as.integer(V1),
      Cidade = as.character(V2),
      Bairro = as.character(V3),
      Logradouro = as.character(V4)
    ) |> 
    separate(
      col = Cidade,
      into = c("Cidade", "UF"),
      sep = "/"
    ) |> 
    mutate(
      Cidade = PadronizarCharacter(
        vetorCharacter = Cidade,
        encodingToUTF8 = FALSE
      ) |> 
        factor(),
      UF = PadronizarCharacter(
        vetorCharacter = UF,
        encodingToUTF8 = FALSE
      ) |> 
        factor(),
      Bairro = PadronizarCharacter(
        vetorCharacter = Bairro,
        encodingToUTF8 = FALSE
      ) |> 
        factor(),
      Logradouro = PadronizarCharacter(
        vetorCharacter = Logradouro,
        encodingToUTF8 = FALSE
      )
    ) |> 
    arrange(CEP, Logradouro)
  
  # Salva cache
  SalvarCache(
    dados = dados,
    arquivoCache = arquivoCache
  )
  
  # Retorno da funcao
  return(dados) 
}
####
## Fim
#
