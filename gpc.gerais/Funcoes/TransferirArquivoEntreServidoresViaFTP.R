#' Transfere arquivos entre servidores via FTP
#'
#' @param pathArquivoOrigem 
#' @param servidorDestino 
#' @param pathArquivoDestino 
#' @param usuario 
#' @param senha 
#'
#' @return
#' @export
#'
#' @examples
TransferirArquivoEntreServidoresViaFTP <- function(
  pathArquivoOrigem,
  servidorDestino,
  pathArquivoDestino,
  usuario,
  senha
){
  
  saida <- tryCatch(
    expr = {
      RCurl::ftpUpload(
        what = pathArquivoOrigem,
        to = paste0("sftp://", servidorDestino, pathArquivoDestino),
        asText = FALSE,
        port = 22,
        userpwd =  paste0(usuario, ":", senha)
      )
    }, 
    error = function(e)
    {
      return(e$message)
    }
  )
  
  if (saida == 0) {
    
    return("OK")
    
  } else {
    
    return(saida)
  }
}

# resposta2 <- TransferirArquivoEntreServidoresViaFTP(
#   pathArquivoOrigem = str_c(Sys.getenv("DirProjetos"), "gpc.sandbox/TransferenciaArquivos/testetransferenciaarquivo1.xlsx"),
#   servidorDestino = "lup7",
#   pathArquivoDestino =  "/soft/bdq/data/testetransferenciaarquivo.xlsx",
#   usuario = "bdq999",
#   senha = ""
# )
# 
# if (resposta2 != "OK") {
#   
#   # deu erro
#   Msg(resposta2)
# } else {
#   
#   # deu certo
#   Msg("Sucesso")
# }
