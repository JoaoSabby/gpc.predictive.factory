
#' Title
#'
#' @param database 
#'
#' @returns
#' @export
#'
#' @examples
UnderSampling <- function(database, colNameTarget = "TARGET", underRate = 1L, seed = sample.int(1e6L, 1L)){
  
  if(!is.numeric(underRate) || (underRate < 1L)){
    underRate <- 1L
  }

  # Se o objeto for um tibble
  if("tbl_df" %in% class(as_tibble(database))){
    databaseTibble <- TRUE
  }
  
  # Ajusta nome do target
  colnames(database) <- stringi::stri_replace_all_fixed(
    str = colnames(database), 
    pattern = colNameTarget,
    replacement = "TARGET"
  )
  
  database        <- data.table::setDT(database)
  tableClassCount <- collapse::fcount(database, TARGET, sort = TRUE)
  majorityClass   <- tableClassCount$TARGET[2L]
  majoritySize    <- tableClassCount$N[2L]
  minorityClass   <- tableClassCount$TARGET[1L]
  minoritySize    <- collapse::fmin((tableClassCount$N[1L] * underRate), majoritySize)
  
  set.seed(seed)
  majoritySampleRows <- sample.int(majoritySize, minoritySize, replace = FALSE)
  
  databaseBalanced <- rowbind(database[database$TARGET == minorityClass], database[database$TARGET == majorityClass][majoritySampleRows])
  
  if(databaseTibble){
    databaseBalanced <- as_tibble(databaseBalanced)
  }
  
  # Volta para nome padrao
  colnames(databaseBalanced) <- stringi::stri_replace_all_fixed(
    str = colnames(databaseBalanced), 
    pattern = "TARGET",
    replacement = colNameTarget
  )
  
  return(databaseBalanced)
}
####
## Fim
# 