#' Carrega taxonomia das modalidades do BACEN
#'
#' @returns
#' @export
#'
#' @examples
LoadAppendix_bacen_taxonomia_modalidade <- function(){
  
  # Endereco do arquivo
  arquivo <- "/soft/bdq/data/oracle.external.tables/appendix/bacen_taxonomia_modalidade.csv"
  
  # Se nao encontrou o arquivo bacen_taxonomia_modalidade.csv
  if(!file.exists(arquivo)){
    stop(glue::glue("Não foi encontrado o arquivo:\n{arquivo}"))
  }
  
  # Carrega dados
  data.table::fread(
    file = arquivo,
    sep = ";",
    header = TRUE,
    verbose = FALSE,
    data.table = FALSE,
    encoding = "UTF-8"
  ) %>% 
    as_tibble() %>% 
    transmute( 
      COD_MODALIDADE = as.integer(CodModalidade),
      DESC_GRUPO = PadronizarCharacter(utf8::as_utf8(Agrupamento)),
      DOMINIO = as.integer(Dominio),
      DESC_DOMINIO = PadronizarCharacter(utf8::as_utf8(DescricaoDominio)),
      SUB_DOMINIO = as.integer(SubDominio),
      DESC_SUB_DOMINIO = PadronizarCharacter(utf8::as_utf8(DescricaoSubDominio))
    ) |> 
    arrange(COD_MODALIDADE) |> 
    DbWriteTable(
      nomeTabela = "STG_BACEN_TAXONOMIA_MODALIDADE",
      overwrite = TRUE,
      append = FALSE
    )
  
  return(Db("STG_BACEN_TAXONOMIA_MODALIDADE"))
}
####
## Fim
# 