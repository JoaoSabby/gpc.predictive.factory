#' Cluster-based under-sampling approaches for imbalanced dados distributions
#' Yen, S.-J. and Y.-S. Lee (2009), Expert Systems with Applications 36(3): 5718-5727#'
#'
#' @param qtdClusters Number of clusters
#' @param m Imbalanced ratio in output dadosset
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
BalanceadorCLUS <- function(dados, qtdClusters = 5L, m = 1L){
  
  classTable <- table(dados$Classe)
  
  numRow <- dim(dados)[1]
  
  # find the minirty and majority
  minCl    <- names(which.min(classTable))
  indexMin <- which(dados[, "Classe"] == minCl)
  numMin   <- length(indexMin)
  majCl    <- names(which.max(classTable))
  
  #indexMaj <- which(dados[, "Classe"] == majCl)
  numMajFinal <- m * numMin
  
  mebership <- AutoKmeans(
    dados = dados |> 
      select(-Classe),
    minCluster = 3L,
    qtdClusters = qtdClusters
  )
  
  indexGrouping    <- split(1:numRow, mebership)
  ratio         <- rep(0, qtdClusters)
  MajCluster   <- list()
  numMajcluster <- rep(0, qtdClusters)
  
  for (i in 1:qtdClusters){
    indexMajLocal    <- which(dados[indexGrouping[[i]], "Classe"] == majCl) 
    indexMajGlobal   <- indexGrouping[[i]][indexMajLocal]
    numMincluster    <- sum(dados[indexGrouping[[i]], "Classe"] == minCl)
    MajCluster[[i]]  <- indexMajGlobal
    numMajcluster[i] <- length(indexMajGlobal)
    if (numMincluster == 0){
      numMincluster <- 1
    }
    ratio[i] <- numMajcluster[i]/numMincluster
  }
  
  #control the imbalance ratio in the output dadossets
  ratio <- ratio/sum(ratio)
  indexMajFinal <- c()
  
  for(i in 1:qtdClusters){
    if(ratio[i]!=0){
      numMajUnder   <- round(numMajFinal*ratio[i])
      indexSelection    <- sample(1:numMajcluster[i], numMajUnder, replace = TRUE)
      indexMajSelection <- MajCluster[[i]][indexSelection]
      indexMajFinal     <- c(indexMajFinal, indexMajSelection)
    }
  }
  
  newdados   <- rbind(dados[indexMin, ], dados[indexMajFinal, ])
  
  # Retorno da funcao
  return(newdados)
}
####
## Fim
#
