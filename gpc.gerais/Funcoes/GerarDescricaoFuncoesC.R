#' Gerar descricao das funcoes C
#'
#' @param projeto 
#'
#' @return
#' @export
#'
#' @examples
GerarDescricaoFuncoesC <- function(projeto){
  
  # Funcoes em C do projeto
  funcoesC <- dir(
    path = str_c(
      parSys$DirProjetos,
      projeto,
      "/Funcoes"
    ),  
    pattern = ".*\\.cpp$",
    full.names = TRUE
  )
  
  # Retorno sem funcoes C
  if(length(funcoesC) == 0){
    return(tibble())
  }
  
  # Gerar descricao das funcoes C
  resultado <- tibble(
    Projeto = projeto,
    Arquivo = dir(
      path = str_c(
        parSys$DirProjetos,
        projeto,
        "/Funcoes"
      ),  
      pattern = ".*\\.cpp$",
      full.names = TRUE
    ),
    Funcao = str_extract(
      string = Arquivo,
      pattern = "Funcoes/.*"
    ) |> 
      str_remove_all("Funcoes/|\\.cpp") 
  ) |> 
    split(.$Funcao) |> 
    lapply(
      FUN = function(funcao){
        
        print(funcao$Arquivo)
        
        dados <- read.csv2(
          file = funcao$Arquivo,
          sep = "#",
          header = FALSE
        ) |> 
          as_tibble()
        
        tibble(
          Projeto = projeto,
          Arquivo = funcao$Arquivo,
          Funcao = funcao$Funcao,
          Descricao = "Descricao",
          Texto = dados |> 
            slice(1) |> 
            pull(V1) |> 
            str_remove_all("//' ")
        ) |> 
          bind_rows(
            dados |> 
              filter(
                str_detect(
                  string = V1,
                  pattern = "@param"
                )
              ) |> 
              transmute(
                Projeto = projeto,
                Arquivo = funcao$Arquivo,
                Funcao = funcao$Funcao,
                Descricao = "Parametro",
                Texto = str_remove(
                  string = V1,
                  pattern = "//' @param "
                ) |> 
                  str_squish()
              )
          ) |> 
          bind_rows(
            dados |> 
              filter(
                str_detect(
                  string = V1,
                  pattern = "@return"
                )
              ) |> 
              transmute(
                Projeto = projeto,
                Arquivo = funcao$Arquivo,
                Funcao = funcao$Funcao,
                Descricao = "Retorno",
                Texto = str_remove(
                  string = V1,
                  pattern = "//' @return "
                ) |> 
                  str_squish()
              )
          )
      }
    ) |> 
    bind_rows() |> 
    group_by(Projeto, Arquivo, Funcao, Descricao) |> 
    mutate(
      Seq = ifelse(
        test = str_detect(Descricao, "Parametro|Retorno"),
        yes = as.character(row_number()),
        no = ""
      )
    ) |> 
    group_by(Projeto, Arquivo, Funcao) |> 
    mutate(
      Descricao = str_c(Descricao, Seq),
      Seq = NULL
    ) |> 
    ungroup() |> 
    pivot_wider(
      names_from = Descricao,
      values_from = Texto
    ) |> 
    unnest() |> 
    filter(
      !str_detect(
        string = Descricao,
        pattern = "examples"
      )
    ) |> 
    mutate(
      Linguagem = "C"
    ) |> 
    select(Linguagem, everything())
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
