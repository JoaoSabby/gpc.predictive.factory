#' Transfere arquivos entre servidores via PXU de comunicacao
#'
#' @param pathArquivoOrigem 
#' @param servidorDestino 
#' @param pathArquivoDestino 
#'
#' @return
#' @export
#'
#' @examples
TransferirArquivoEntreServidoresViaPXU <- function(
  pathArquivoOrigem,
  servidorDestino,
  pathArquivoDestino
){
  
  saida <- tryCatch(
    expr = {
      ExecutarShellLinux(
        comando = paste0("/soft/pxu/link/pxuptrxx -p 01 -s bdq -al ", pathArquivoOrigem, " -ar ", pathArquivoDestino, " -h ", servidorDestino)
      )
    }, 
    error = function(e)
    {
      return(e$message)
    }
  )
  
  if (is.null(saida)) {
    
    return("OK")
    
  } else {
    
    return(saida[1])
  }
}

# resposta <- TransferirArquivoEntreServidoresViaPXU(
#   pathArquivoOrigem = str_c(Sys.getenv("DirProjetos"), "gpc.sandbox/TransferenciaArquivos/testetransferenciaarquivo.xlsx"),
#   servidorDestino = "lup7",
#   pathArquivoDestino =  "/soft/bdq/data/testetransferenciaarquivo.xlsx"
# )
# 
# if(resposta != "OK"){
#   
#   # deu erro
#   Msg(resposta)
# } else {
#   
#   # deu certo
#   Msg("Sucesso")
# }