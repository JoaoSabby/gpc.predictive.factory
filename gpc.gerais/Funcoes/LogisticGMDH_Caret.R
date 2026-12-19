#' Gera modelo Logistic Group Method of Data Handing (GMDH) Type Neural Network 
#'
#' @param yClass Vetor com variavel dependente (classe)
#' @param xTrain Dados para treino
#'
#' @return modelo
#' @export
#'
#' @examples
LogisticGMDH_Caret <- function(dadosTreino, alpha){
  
  # Logistic Group Method of Data Handing Type Neural Network 
  p_load(GMDH2)
  
  # Ajusta classe
  dadosTreino %<>% 
    mutate(
      Classe = factor(
        x = Classe,
        levels = c(
          "Sim", "Nao"
        )
      )
    )
  
  # Dados treino e validacao
  dadosTrainValid <- initial_split(
    data = dadosTreino,
    prop = 0.90,
    strata = "Classe"
  )
  
  # Dados de treino
  dadosTrain <- dadosTrainValid |> 
    training()
  
  # Dados de validacao
  dadosValid <- dadosTrainValid |> 
    testing()
  
  # Cria modelo
  modelo <- try(
    expr = GMDH(
      x.train = dadosTrain |> 
        select(-Classe) |> 
        as.matrix(),
      y.train = dadosTrain$Classe,
      x.valid = dadosValid |> 
        select(-Classe) |> 
        as.matrix(),
      y.valid = dadosValid$Classe,
      verbose = FALSE,
      alpha = alpha,
      maxlayers = 100L,
      maxneurons = 100L
    ),
    silent = TRUE
  )
  
  # Retorno da funcao
  return(modelo) 
}
####
## Fim
#
