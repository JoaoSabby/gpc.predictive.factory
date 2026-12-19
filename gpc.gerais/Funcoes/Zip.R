#' @title Compactar Arquivos em ZIP com o 7-Zip
#'
#' @usage
#' Zip(zipFile, files)
#'
#' @description
#' Compacta arquivos e pastas em um arquivo ZIP com o executável `7zz` do ambiente HPC,
#' exibe uma barra de progresso e retorna o caminho, o tamanho e a quantidade de
#' arquivos do resultado.
#'
#' @details
#' Somente os caminhos de `files` que existem são incluídos; se nenhum existir, a
#' execução é interrompida. A lista de caminhos é gravada em um arquivo temporário e
#' passada ao `7zz` como `@lista`. O arquivo ZIP existente é atualizado (comando `a`).
#'
#' Parâmetros do `7zz`, compatíveis com o formato PKWARE ZIP (método Deflate):
#'
#' | Parâmetro | Efeito |
#' |---|---|
#' | `-tzip` | formato ZIP |
#' | `-mx=9` | nível máximo de compressão |
#' | `-mfb=258` | maior comprimento de correspondência do Deflate |
#' | `-mpass=15` | número máximo de passagens de compressão |
#' | `-mmt=on` | uso de todas as threads disponíveis |
#' | `-spf2` | preserva os caminhos informados, sem a letra de unidade |
#' | `-bsp1`, `-bse2` | progresso na saída padrão e erros na saída de erro |
#'
#' O processo é executado em segundo plano com \pkg{processx}; a saída é lida a cada
#' 50 ms, e o último percentual informado pelo `7zz` atualiza a barra do \pkg{progress}.
#' Ao final, o conteúdo é listado (`7zz l -slt`) para contar os arquivos, sem as
#' pastas.
#'
#' @section Fluxo Lógico:
#' 1. Valida o executável `/opt/hpc/devtools/7z/latest/7zz` e os caminhos de entrada.
#' 1. Executa a compactação com acompanhamento do progresso.
#' 1. Verifica o status de saída e interrompe com a saída de erro em caso de falha.
#' 1. Conta os arquivos do ZIP e obtém o tamanho do arquivo gerado.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Zip, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Zip_dependencias")`
#'
#' @param zipFile Caractere com o caminho do arquivo ZIP de saída.
#' @param files Vetor de caracteres com os caminhos de arquivos e pastas a incluir.
#'
#' @returns Lista com `full_path` (caminho normalizado do ZIP), `size_mb` (tamanho em
#'   MiB) e `zipped_files` (quantidade de arquivos compactados, sem pastas).
#'
#' @seealso \code{\link{Unzip}}, \code{\link{Backup}},
#'   \code{\link[processx]{process}}, \code{\link[progress]{progress_bar}}
#'
#' @references
#' Pavlov, I. 7-Zip: Command Line Version User's Guide.
#' \url{https://7-zip.opensource.jp/chm/cmdline/}
#'
#' PKWARE. APPNOTE.TXT: .ZIP File Format Specification.
#' \url{https://pkware.cachefly.net/webdocs/casestudies/APPNOTE.TXT}
#'
#' @examples
#' \dontrun{
#' infoZip <- Zip("/tmp/modelo.zip", c("/dados/features.parquet", "/dados/modelos"))
#' }
#'
#' @importFrom glue glue
#' @importFrom pacman p_load
#' @importFrom processx process
#' @importFrom progress progress_bar
#' @export
Zip <- function(zipFile, files){
  
  # Garante o pacote da barra de progresso
  pacman::p_load(progress)
  
  # Validacao da existencia do binario 7-Zip otimizado
  bin7z <- "/opt/hpc/devtools/7z/latest/7zz"
  if(!file.exists(bin7z)){
    # Interrupcao imediata se o binario nao estiver acessivel
    stop(glue::glue("Executavel 7zz nao encontrado no caminho: {bin7z}"))
  }
  
  # Normalizacao canonica do caminho de destino
  outArchive <- normalizePath(zipFile, mustWork = FALSE)
  
  # Filtragem vetorizada de caminhos validos no sistema de arquivos
  validFiles <- files[file.exists(files)]
  if(length(validFiles) == 0){
    # Interrupcao caso o vetor de arquivos seja nulo ou inacessivel
    stop("Nenhum dos arquivos ou diretorios fornecidos foi encontrado.")
  }
  
  # Criacao de manifesto temporario de arquivos para execucao no 7zz
  listFile <- tempfile(pattern = "7z_progress_list_", fileext = ".txt")
  # Gravacao vetorial direta sem loops no sistema de arquivos
  writeLines(validFiles, con = listFile, useBytes = TRUE)
  
  # Limite de threads do projeto; o 7zz usa -mmt=on, que ocupa todas as threads
  # disponiveis, de modo que este valor nao e repassado ao executavel
  nThreads <- getOption("threads_limit", default = 4L)
  
  # Argumentos compativeis com container PKWARE ZIP:
  # -mx=9: nivel maximo de compressao Deflate
  # -mfb=258: maximo de correspondencia de bytes no algoritmo Deflate
  # -mpass=15: esforco de compressao maximo
  # -mmt=on: saturacao de threads de CPU
  # -spf2: preservacao dos caminhos informados, sem a letra de unidade
  # -y: confirmacao automatica; -bsp1/-bse2: progresso em stdout e erros em stderr
  cmdArgs <- c(
    "a",
    "-tzip",
    "-mx=9",
    "-mfb=258",
    "-mpass=15",
    "-mmt=on",
    "-spf2",
    "-y",
    "-bsp1",
    "-bse2",
    outArchive,
    glue::glue("@{listFile}")
  )
  
  # Instanciacao da barra de progresso via progress
  pb <- progress::progress_bar$new(
    format = "Compactando [:bar] :percent | ETA: :eta",
    total = 100,
    clear = FALSE,
    width = 80
  )
  
  # Inicializacao do processo filho assincrono via processx
  proc <- processx::process$new(
    command = bin7z,
    args = cmdArgs,
    stdout = "|",
    stderr = "|"
  )
  
  # Rastreamento dinamico da porcentagem atual do 7zz
  currentPct <- 0L
  
  # Laco assincrono nao bloqueante de polling do processo em execucao
  while(proc$is_alive()){ 
    # Leitura nao bloqueante do fluxo stdout gerado pela flag -bsp1
    stdChunk <- proc$read_output(n = 2048)
    if(nzchar(stdChunk)){
      # Extracao de padroes percentuais gerados pelo 7zz (ex: ' 45%')
      pctMatches <- regmatches(stdChunk, gregexpr("[0-9]{1,3}(?=%)", stdChunk, perl = TRUE))[[1]]
      if(length(pctMatches) > 0){
        # Captura do valor percentual mais recente emitido no buffer
        lastPct <- as.integer(pctMatches[length(pctMatches)])
        if(lastPct > currentPct && lastPct <= 100L){
          # Incremento diferencial na barra do progress
          pb$tick(lastPct - currentPct)
          currentPct <- lastPct
        }
      }
    }
    # Pausa de ciclo para desonerar uso desnecessario de ciclo de CPU na thread do R
    Sys.sleep(0.05)
  }
  
  # Aguarda sincronizacao final e captura do status de saida do processo
  proc$wait()
  execStatus <- proc$get_exit_status()
  stdErrors <- proc$read_error()
  
  # Conclusao forcada da barra de progresso caso ainda falte atualizar
  if(currentPct < 100L && execStatus == 0L){
    pb$tick(100L - currentPct)
  }
  
  # Remocao do arquivo de controle temporario
  unlink(listFile)
  
  # Validacao de encerramento sem falhas
  if(execStatus != 0L){
    # Notificacao de erro com captura da saida de erro gerada
    stop(glue::glue("Falha na compactacao via 7zz (status {execStatus}):\n{stdErrors}"))
  }
  
  # Contagem estruturada de arquivos compactados via 7zz (listagem tecnica)
  listArgs <- c("l", "-slt", "-ba", outArchive)
  listRes <- system2(
    command = bin7z,
    args = listArgs,
    stdout = TRUE,
    stderr = FALSE
  )
  
  # Filtragem vetorizada das entradas que representam arquivos (excluindo pastas)
  attrLines <- listRes[grepl("^Attributes = ", listRes)]
  filesCount <- sum(!grepl("^Attributes = [A-Za-z0-9_]*D", attrLines))
  
  # Coleta de metadados padrao via file.info
  fileMetadata <- file.info(outArchive)
  
  # Ajusta o retorno
  result <- list(
    # Enriquecimento com caminho canonico completo
    full_path = outArchive,
    
    # Conversao da dimensao em bytes para Megabytes
    size_mb = fileMetadata$size / (1024L^2L),
    
    # Atribuicao da contagem de arquivos compactados
    zipped_files = as.integer(filesCount)
  )
  
  # Retorno da lista com caminho, tamanho e quantidade de arquivos
  return(result)
}
####
## Fim
# 
