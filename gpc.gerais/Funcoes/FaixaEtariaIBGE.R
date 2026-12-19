#' Faixa etaria conforem IBGE
#'
#'
#' @param idade 
#'
#' @return
#' @export
#'
#' @examples
FaixaEtariaIBGE <- function(idade){
  
  # Faixa etaria conforem IBGE
  faixaEtaria <- case_when(
    idade <   05 ~ "De__0_ate__4_anos",
    idade <   10 ~ "De__5_ate__9_anos",
    idade <   15 ~ "De_10_ate_14_anos",
    idade <   20 ~ "De_15_ate_19_anos",
    idade <   25 ~ "De_20_ate_24_anos",
    idade <   30 ~ "De_25_ate_29_anos",
    idade <   35 ~ "De_30_ate_34_anos",
    idade <   40 ~ "De_35_ate_39_anos",
    idade <   45 ~ "De_40_ate_44_anos",
    idade <   50 ~ "De_45_ate_49_anos",
    idade <   55 ~ "De_50_ate_54_anos",
    idade <   60 ~ "De_55_ate_59_anos",
    idade <   65 ~ "De_60_ate_64_anos",
    idade <   70 ~ "De_65_ate_69_anos",
    idade <   75 ~ "De_70_ate_74_anos",
    idade <   80 ~ "De_75_ate_79_anos",
    idade <   85 ~ "De_80_ate_84_anos",
    idade <   90 ~ "De_85_ate_89_anos",
    idade <   95 ~ "De_90_ate_95_anos",
    idade <  100 ~ "De_95_ate_99_anos",
    idade >= 100 ~ "A_partir_100_anos",
    TRUE         ~ "Missing"
  ) |> 
    factor(
      levels = c(
        "De__0_ate__4_anos",
        "De__5_ate__9_anos",
        "De_10_ate_14_anos",
        "De_15_ate_19_anos",
        "De_20_ate_24_anos",
        "De_25_ate_29_anos",
        "De_30_ate_34_anos",
        "De_35_ate_39_anos",
        "De_40_ate_44_anos",
        "De_45_ate_49_anos",
        "De_50_ate_54_anos",
        "De_55_ate_59_anos",
        "De_60_ate_64_anos",
        "De_65_ate_69_anos",
        "De_70_ate_74_anos",
        "De_75_ate_79_anos",
        "De_80_ate_84_anos",
        "De_85_ate_89_anos",
        "De_90_ate_95_anos",
        "De_95_ate_99_anos",
        "A_partir_100_anos",
        "Missing"
      )
    )
  
  # Retorno da funcao
  return(faixaEtaria) 
}
####
## Fim
#
