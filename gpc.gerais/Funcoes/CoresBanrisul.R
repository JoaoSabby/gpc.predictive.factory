#' Cores da identidade visual do Banrisul
#'
#' @return
#' @export
#'
#' @examples
CoresBanrisul <- function(){
  
  # Dados das cores
  dados <- tibble(
    NomeCor = c(
      "Azul mais claro",
      "Azul claro",
      "Azul medio",
      "Azul escuro",
      "Azul mais escuro",
      "Roxo mais claro",
      "Roxo claro",
      "Roxo medio",
      "Roxo escuro",
      "Roxo mais escuro",
      "Verde mais claro",
      "Verde claro",
      "Verde medio",
      "Verde escuro",
      "Verde mais escuro",
      "Azul Escuro Banrisul",
      "Azul Banrisul",
      "Verde Banrisul",
      "Roxo Banrisul",
      "Verde Agro Banrisul",
      "Cinza Banrisul"
    ),
    CorHexa = c(
      "#e4ecff", # AFI Neutro (azul mais claro) 
      "#aac7ff", # AFI Investidor (azul claro)
      "#4cb0ff", # AFI Ambos (azul medio)
      "#0094ff", # AFI Tomador (azul escuro)
      "#004A80", # AFI Tomador Superior (azul mais escuro)
      "#e5d6ff", # PER Neutro (roxo mais claro)
      "#c9aefe", # PER Investidor (roxo claro)
      "#a986fc", # PER Ambos (roxo medio)
      "#936ffa", # PER Tomador (roxo escuro)
      "#614a9f", # PER Tomador Superior (roxo mais escuro)
      "#e4f9f6", # VAR Investidor (verde mais claro)
      "#88e6db", # VAR Neutro (verde claro)
      "#1cd8ca", # VAR Ambos (verde medio)
      "#258a82", # VAR Tomador (verde escuro)
      "#006652", # VAR Tomador Superior (verde mais escuro)
      "#004a80", # Azul Escuro Banrisul
      "#0094ff", # Azul Banrisul
      "#1cd8ca", # Verde Banrisul
      "#936ffa", # Roxo Banrisul
      "#006652", # Verde Agro Banrisul
      "#e1e1e3" # Cinza Banrisul
    ) 
  ) |> 
    mutate(
      NomeCor = str_c(rev(row_number()), "-", NomeCor, "  (", CorHexa, ")"),
      NomeCor = factor(
        x = NomeCor,
        levels = NomeCor
      ),
      Valor = 1
    )
  
  # Cores
  grafico <- dados |> 
    ggplot() +
    geom_bar(
      aes(
        x = Valor,
        y = NomeCor,
        fill = NomeCor
      ),
      stat = "Identity"
    ) +
    scale_fill_manual(
      values = dados$CorHexa
    )  +
    theme(
      legend.position = "none",
      axis.text.x = element_blank(),
      axis.title.x =  element_blank(),
      axis.title.y = element_blank()
    ) +
    ggtitle(
      label = "Paleta de cores Banrisul"
    )
    
  # Retorno da funcao
  return(grafico) 
}
####
## Fim
#
