#' Criar Modelo tidymodel XGBoost Regression
#'
#' @param dados Dados para modelagem
#' @param formula Formula do modelo
#' @param hiperparametros Hiperparamentros
#'
#' @return Modelo preditivo
#' @export
#'
#' @examples
CriarModeloTidymodelXGBoostRegression <- function(dados, formula, hiperparametros = NA){
  
  # Mensagem
  MsgTime("Inicio criacao modelo tidymodel XGBoost Regression...")
  library(tidymodels)
  
  # Monta workflow
  modelWorkflow <- workflow() |> 
    add_recipe(
      recipe = recipe(
        formula = formula,
        data = dados
      ) |> 
        step_corr(
          threshold = 0.9,
          use = "pairwise.complete.obs",
          method = "pearson"
        )
    ) |> 
    add_model(
      spec = boost_tree(
        mode = "regression",
        trees = tune(),
        min_n = tune(),
        tree_depth = tune(),
        learn_rate = tune(),
        loss_reduction = tune()
      ) |> 
        set_engine(
          engine = "xgboost",
          objective = "reg:squarederror",
          eval_metric = "rmse",
          nthread = QtdCores()
        )
    )
  
  # Se nao passou hiperparametros
  if(is.na(hiperparametros)){
    
    # Otimizacao hiperparametros
    hiperparametros <- modelWorkflow |> 
      tune_bayes(
        resamples = vfold_cv(
          data = dados,
          v = 5L
        ),
        initial = modelWorkflow |> 
          parameters() |> 
          nrow() * 2L,
        iter = 5L,
        param_info = modelWorkflow |> 
          parameters(),
        metrics = metric_set(
          rmse
        ),
        control = control_bayes(
          verbose = TRUE,
          parallel_over = "everything"
        )
      ) |> 
      select_best("rmse")
  }
  
  # Cria modelo final
  modelo <- modelWorkflow |> 
    finalize_workflow(
      parameters = hiperparametros 
    ) |> 
    fit(
      data = dados
    )
  
  # Hiperparametros
  modelo$Hiperparametros <- hiperparametros
  
  MsgTime("Fim criacao modelo tidymodel XGBoost Regression")
  
  # Retorno da funcao
  return(modelo)
}
####
## Fim
#
