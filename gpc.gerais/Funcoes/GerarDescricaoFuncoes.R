#' Gerar descricao das funcoes R
#'
#' @param projeto Nome da pasta do projeto  
#'
#' @return Lista com descricoes das funcoes em R
#' @export
#'
#' @examples
GerarDescricaoFuncoes <- function(projeto){
  
  # Relacao de funcoes
  dados <- tibble(
    Projeto = projeto,
    Arquivo = dir(
      path = str_c(
        parSys$DirProjetos,
        projeto,
        "/Funcoes"
      ),  
      pattern = ".*\\.R$",
      full.names = TRUE
    ),
    Funcao = str_extract(
      string = Arquivo,
      pattern = "Funcoes/.*"
    ) |> 
      str_remove_all("Funcoes/|\\.R") 
  ) |> 
    split(.$Funcao) |> 
    lapply(
      FUN = function(funcao){
        print(funcao$Arquivo)
        
        funcao |> 
          left_join(
            read.csv2(
              file = funcao$Arquivo,
              sep = "#",
              header = FALSE
            ) |> 
              as_tibble() |> 
              transmute(
                Texto = V2 |> 
                  str_squish() |> 
                  na_if("")
              ) |> 
              filter(
                !is.na(Texto),
                (nchar(Texto) > 3),
                str_detect(
                  string = Texto,
                  pattern = "^'.*"
                ),
                !str_detect(
                  string = Texto,
                  pattern = "@export|@exemples"
                )
              ) |> 
              transmute(
                Funcao = funcao$Funcao,
                Descricao = case_when(
                  str_detect(Texto, "param")  ~ "Parametro",
                  str_detect(Texto, "return") ~ "Retorno",
                  TRUE                        ~ "Descricao"
                ) |> 
                  str_squish() |> 
                  na_if(""),
                Texto = Texto |> 
                  str_remove_all(
                    pattern = "@param|@return|' "
                  ) |> 
                  str_squish() |> 
                  na_if("")
              ),
            by = "Funcao"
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
      Linguagem = "R"
    ) |> 
    select(Linguagem, everything()) |> 
    bind_rows(
      GerarDescricaoFuncoesC(
        projeto = projeto
      )
    ) |> 
    rename(
      Retorno = Retorno1
    ) |> 
    select(Linguagem, Projeto, Arquivo, Funcao, Descricao, Retorno, everything())
  
  # Destino do resultado
  arquivoResultado <- file.path(parSys$DirProjetos, "/Shared/", projeto, glue("/DescricaoFuncoes_{projeto}.xlsx")) 
  
  # Cria pasta destino
  dir.create(
    path = dirname(arquivoResultado),
    recursive = TRUE, 
    showWarnings = FALSE
  )
  
  # Grava resultado
  openxlsx::write.xlsx(
    x = dados,
    file = arquivoResultado
  )

  # Informa onde foram salvas as funcoes
  cli_alert_success(
    "A descricao das funções geradas:\n
    Caminho
    {.path {str_c('Shared/', projeto, '/')}}\n
    {symbol$file}
    Arquivo Excel
    {.path {basename(arquivoResultado)}}\n\n"
  )
  
  # Retorno da funcao
  return(invisible(dados))
}
#### 
## Fim
#

