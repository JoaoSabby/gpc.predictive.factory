#' @title Descompactar um Arquivo ZIP com o 7-Zip
#'
#' @usage
#' Unzip(zipFile, exDir, files = NULL)
#'
#' @description
#' Extrai o conteúdo, ou parte dele, de um arquivo ZIP com o executável `7zz` do
#' ambiente HPC, exibe uma barra de progresso e retorna os caminhos, o tamanho do
#' arquivo e a quantidade de arquivos extraídos.
#'
#' @details
#' A extração usa o comando `x`, que recria a hierarquia de pastas armazenada no ZIP
#' (operação inversa de `-spf2` em \code{\link{Zip}}). A pasta de destino é criada,
#' com as pastas intermediárias, quando não existe.
#'
#' Parâmetros do `7zz`:
#'
#' | Parâmetro | Efeito |
#' |---|---|
#' | `-aoa` | sobrescreve, sem perguntar, os arquivos existentes no destino |
#' | `-mmt=on` | uso de todas as threads disponíveis |
#' | `-y` | confirma automaticamente as perguntas do executável |
#' | `-bsp1`, `-bse2` | progresso na saída padrão e erros na saída de erro |
#' | `-o<destino>` | pasta de destino |
#'
#' Com `files` informado, os caminhos internos são gravados em um arquivo temporário
#' (`@lista`), e somente eles são extraídos e contados. O processo é executado em
#' segundo plano com \pkg{processx}; a saída é lida a cada 50 ms para atualizar a barra
#' do \pkg{progress}. Ao final, o conteúdo é listado (`7zz l -slt`) para contar os
#' arquivos, sem as pastas.
#'
#' @section Fluxo Lógico:
#' 1. Valida `exDir`, o executável `/opt/hpc/devtools/7z/latest/7zz` e o arquivo ZIP.
#' 1. Cria a pasta de destino, quando necessário.
#' 1. Executa a extração com acompanhamento do progresso.
#' 1. Verifica o status de saída e interrompe com a saída de erro em caso de falha.
#' 1. Conta os arquivos extraídos.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Unzip, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Unzip_dependencias")`
#'
#' @param zipFile Caractere com o caminho do arquivo ZIP de origem.
#' @param exDir Caractere com a pasta de destino; obrigatório.
#' @param files Vetor de caracteres com os caminhos internos a extrair. Com `NULL`
#'   (padrão), extrai todo o conteúdo.
#'
#' @returns Lista com `full_path` (caminho normalizado do ZIP), `extract_dir` (pasta de
#'   destino normalizada), `size_mb` (tamanho do ZIP em MiB) e `extracted_files`
#'   (quantidade de arquivos extraídos, sem pastas).
#'
#' @seealso \code{\link{Zip}}, \code{\link{Recovery}},
#'   \code{\link[processx]{process}}, \code{\link[progress]{progress_bar}}
#'
#' @references
#' Pavlov, I. 7-Zip: Command Line Version User's Guide.
#' \url{https://7-zip.opensource.jp/chm/cmdline/}
#'
#' @examples
#' \dontrun{
#' infoUnzip <- Unzip("/tmp/modelo.zip", "/dados/extraidos")
#' }
#'
#' @importFrom glue glue
#' @importFrom pacman p_load
#' @importFrom processx process
#' @importFrom progress progress_bar
#' @export
Unzip <- function(zipFile, exDir, files = NULL){
  
  # Garante o pacote da barra de progresso
  pacman::p_load(progress)
  
  # Validacao obrigatoria da passagem do diretorio de destino
  if(missing(exDir) || is.null(exDir) || !nzchar(trimws(exDir))){
    # Interrupcao imediata caso o diretorio de destino nao seja informado
    stop("O parametro 'exDir' (diretorio de destino) e obrigatorio.")
  }
  
  # Validacao da existencia do binario 7-Zip otimizado
  bin7z <- "/opt/hpc/devtools/7z/latest/7zz"
  if(!file.exists(bin7z)){
    # Interrupcao imediata se o binario nao estiver acessivel
    stop(glue::glue("Executavel 7zz nao encontrado no caminho: {bin7z}"))
  }
  
  # Validacao da existencia do arquivo compactado de origem
  if(!file.exists(zipFile)){
    # Interrupcao caso o arquivo ZIP informado nao exista
    stop(glue::glue("Arquivo compactado nao encontrado: {zipFile}"))
  }
  
  # Normalizacao canonica dos caminhos de origem e destino
  inArchive <- normalizePath(zipFile, mustWork = TRUE)
  if(!dir.exists(exDir)){
    # Criacao recursiva do diretorio de destino caso nao exista
    dir.create(exDir, recursive = TRUE, showWarnings = FALSE)
  }
  # Caminho normalizado da pasta de destino
  outDir <- normalizePath(exDir, mustWork = TRUE)
  
  # Montagem base dos argumentos para extracao completa com sobrescrita forcada
  cmdArgs <- c(
    "x",
    "-aoa",
    "-mmt=on",
    "-y",
    "-bsp1",
    "-bse2",
    glue::glue("-o{outDir}"),
    inArchive
  )
  
  # Controle de manifesto temporario caso haja filtragem de arquivos especificos
  useManifest <- !is.null(files) && length(files) > 0L
  listFile <- NULL
  if(useManifest){
    # Criacao de manifesto temporario para extracao seletiva no 7zz
    listFile <- tempfile(pattern = "7z_unzip_list_", fileext = ".txt")
    # Gravacao vetorial direta sem loops no sistema de arquivos
    writeLines(files, con = listFile, useBytes = TRUE)
    # Anexacao da referencia de lista ao vetor de argumentos
    cmdArgs <- c(cmdArgs, glue::glue("@{listFile}"))
  }
  
  # Instanciacao da barra de progresso via progress
  pb <- progress::progress_bar$new(
    format = "Descompactando [:bar] :percent | ETA: :eta",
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
          # Incremento diferencial na barra de progresso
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
  
  # Remocao do arquivo de controle temporario caso tenha sido criado
  if(useManifest && file.exists(listFile)){
    unlink(listFile)
  }
  
  # Validacao de encerramento sem falhas
  if(execStatus != 0L){
    # Notificacao de erro com captura da saida de erro gerada
    stop(glue::glue("Falha na descompactacao via 7zz (status {execStatus}):\n{stdErrors}"))
  }
  
  # Contagem estruturada de arquivos processados via 7zz (listagem tecnica)
  listArgs <- c("l", "-slt", "-ba", inArchive)
  if(useManifest){
    # Contagem restrita aos alvos extraidos caso seja extracao seletiva
    listArgs <- c(listArgs, files)
  }
  # Lista o conteudo do ZIP em formato tecnico (uma propriedade por linha)
  listRes <- system2(
    command = bin7z,
    args = listArgs,
    stdout = TRUE,
    stderr = FALSE
  )
  
  # Filtragem vetorizada das entradas que representam arquivos (excluindo pastas)
  attrLines <- listRes[grepl("^Attributes = ", listRes)]
  filesCount <- sum(!grepl("^Attributes = [A-Za-z0-9_]*D", attrLines))
  
  # Coleta de metadados do arquivo ZIP via file.info
  fileMetadata <- file.info(inArchive)
  
  # Ajusta o retorno
  result <- list(
     
    # Enriquecimento com caminho canonico completo do arquivo
    full_path = inArchive,
    
    # Enriquecimento com caminho canonico completo do diretorio de extracao
    extract_dir = outDir,
    
    # Conversao da dimensao em bytes para Megabytes
    size_mb = fileMetadata$size / (1024L^2L),
    
    # Atribuicao da contagem de arquivos extraidos
    extracted_files = as.integer(filesCount)
  )
  
  # Retorno da lista de metadados
  return(result)
}
####
## Fim
# 
