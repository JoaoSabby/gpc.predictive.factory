#' @title Cria cluster PSOCK com dimensionamento interno e afinidade NUMA
#'
#' @usage
#' CreateNestedCluster(
#'   outerWorkers
#' )
#'
#' @description
#' Cria um cluster PSOCK local com a quantidade de processos definida por
#' \code{outerWorkers}. A função reserva uma CPU para o processo R chamador,
#' calcula dinamicamente a quantidade de threads internas de cada worker e
#' atribui máscaras de afinidade exclusivas com preferência por recursos do
#' mesmo nó NUMA.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CreateNestedCluster, code = FALSE),
#'   "CreateNestedCluster_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CreateNestedCluster, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "CreateNestedCluster_dependencias")`
#'
#' @param outerWorkers Número inteiro positivo que define exatamente quantos
#'   processos PSOCK devem ser criados. Esse é o único argumento da função.
#'
#' @details
#' O chamador informa somente \code{outerWorkers}. A quantidade de threads
#' internas não é recebida como argumento. O valor é calculado integralmente
#' dentro da função a partir das CPUs autorizadas pelo launcher do R.
#'
#' @section Origem das CPUs autorizadas:
#' O launcher do R deve exportar \code{R_HPC_CPUSET} utilizando identificadores
#' Linux zero-based. São aceitos valores individuais separados por vírgula,
#' intervalos inclusivos ou a combinação dos dois formatos. Por exemplo,
#' \code{"2-47"}, \code{"0,2,4,6"} e \code{"0-7,16,18-23"} são representações
#' válidas.
#'
#' O conjunto deve conter somente um hardware thread de cada núcleo físico e já
#' deve excluir as CPUs reservadas ao sistema operacional.
#'
#' \code{R_HPC_CPUSET} constitui a fonte autoritativa da capacidade disponível.
#' A função não utiliza \code{THREADS_LIMIT}, não remove novamente CPUs do
#' sistema operacional e não amplia a lista com recursos apenas visíveis no
#' equipamento.
#'
#' O comando \code{lscpu -p=CPU,NODE,CORE,ONLINE} é utilizado para validar a
#' existência, o estado online, o núcleo físico e o nó NUMA de cada identificador
#' recebido. As linhas de metadados iniciadas por \code{#} são descartadas pelo
#' argumento \code{comment.char} de \code{read.csv}.
#'
#' A variável \code{R_HPC_NUMA} não participa da seleção das CPUs. Seu valor é
#' armazenado apenas no atributo \code{numaMode} para diagnóstico da execução.
#'
#' @section Cálculo das threads internas:
#' A afinidade original do processo R é preservada para posterior restauração.
#' Uma CPU pertencente a \code{R_HPC_CPUSET} é reservada ao processo chamador e
#' removida do conjunto destinado aos workers. A quantidade uniforme de threads
#' internas é calculada por:
#'
#' \deqn{innerThreads = floor((authorizedCores - 1) / outerWorkers)}
#'
#' Se o resultado for inferior a um, a criação é interrompida porque não existe
#' capacidade para fornecer uma CPU exclusiva a cada processo PSOCK. As CPUs que
#' não completam outro grupo de \code{innerThreads} permanecem sem atribuição e
#' são registradas no atributo \code{unusedAffinity}.
#'
#' @section Distribuição das máscaras de afinidade:
#' Os identificadores zero-based do Linux são convertidos para a convenção
#' one-based requerida por \code{mcaffinity}. As CPUs destinadas aos workers são
#' agrupadas por nó NUMA e mantidas em ordem determinística de núcleo físico.
#'
#' Para cada worker, seleciona-se o nó NUMA com maior capacidade residual. O
#' worker permanece integralmente nesse nó quando existem pelo menos
#' \code{innerThreads} CPUs livres. Quando nenhum nó possui capacidade local
#' suficiente, a máscara do worker corrente é completada com CPUs retiradas dos
#' nós que ainda apresentam maior capacidade residual.
#'
#' O procedimento produz máscaras disjuntas com o mesmo tamanho. Nenhuma CPU é
#' atribuída a mais de um worker e nenhuma CPU reservada ao chamador participa de
#' uma máscara de worker.
#'
#' @section Criação e configuração do cluster:
#' Antes da criação do cluster, a afinidade do processo chamador é ampliada para
#' incluir todas as CPUs que serão utilizadas. Os processos PSOCK herdam essa
#' máscara durante a inicialização.
#'
#' Os limites de OpenMP, oneMKL, TBB e RcppParallel são definidos com o valor de
#' \code{innerThreads}. O OpenBLAS permanece limitado a uma thread para evitar
#' uma camada adicional de paralelismo. Variáveis herdadas que podem substituir
#' as máscaras ou os limites calculados são removidas do ambiente dos workers.
#'
#' Depois da criação, cada processo PSOCK recebe sua máscara exclusiva por
#' \code{mcaffinity}. A função valida a igualdade entre a máscara calculada e a
#' máscara efetivamente aplicada pelo kernel. Somente depois dessas validações o
#' processo chamador é restringido à CPU reservada.
#'
#' @section Tratamento de falhas e ciclo de vida:
#' Durante a inicialização, a função mantém a propriedade do cluster. Qualquer
#' erro encerra os processos parcialmente criados e restaura a afinidade original
#' do processo R antes da propagação da condição.
#'
#' Quando todas as validações terminam com sucesso, a propriedade do cluster é
#' transferida ao chamador. O chamador passa a ser responsável por executar
#' \code{stopCluster} e restaurar a afinidade armazenada em
#' \code{originalAffinity}.
#'
#' @return Objeto das classes \code{SOCKcluster} e \code{cluster} com os
#'   seguintes atributos operacionais:
#' \describe{
#'   \item{\code{cpuAffinity}}{Lista das máscaras one-based confirmadas em cada
#'   processo PSOCK.}
#'   \item{\code{callerAffinity}}{CPU one-based reservada ao processo R
#'   chamador.}
#'   \item{\code{originalAffinity}}{Afinidade do processo R antes da criação do
#'   cluster.}
#'   \item{\code{innerThreads}}{Quantidade calculada de threads internas por
#'   worker.}
#'   \item{\code{outerWorkers}}{Quantidade de processos PSOCK criados.}
#'   \item{\code{unusedAffinity}}{CPUs remanescentes do pool destinado aos
#'   workers que não completaram outro grupo uniforme.}
#'   \item{\code{numaMode}}{Valor de \code{R_HPC_NUMA} registrado para
#'   diagnóstico.}
#' }
#'
#' @examples
#' \dontrun{
#' nestedCluster <- CreateNestedCluster(
#'   outerWorkers = 5L
#' )
#'
#' attr(nestedCluster, "innerThreads")
#' attr(nestedCluster, "cpuAffinity")
#'
#' stopCluster(nestedCluster)
#' mcaffinity(attr(nestedCluster, "originalAffinity"))
#' }
#'
#' @seealso
#' \code{mcaffinity}, \code{makeClusterPSOCK}, \code{stopCluster}
#'
#' @references
#' R Core Team. Package parallel: support for parallel computation in R.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/parallel/html/parallel-package.html}
#'
#' Bengtsson, H. parallelly: enhancing the parallel package.
#' \url{https://parallelly.futureverse.org/reference/makeClusterPSOCK.html}
#'
#' Intel Corporation. Thread affinity interface for the Intel OpenMP runtime.
#' \url{https://www.intel.com/content/www/us/en/docs/dpcpp-cpp-compiler/developer-guide-reference/2023-0/thread-affinity-interface.html}
#'
#' @importFrom parallel clusterApply clusterEvalQ mcaffinity stopCluster
#' @importFrom parallelly makeClusterPSOCK
#' @importFrom stringr str_c
#' @importFrom utils read.csv
#'
#' @export
CreateNestedCluster <- function(outerWorkers){
  
  # Converte o argumento recebido para o tipo inteiro utilizado nas operacoes de
  # dimensionamento e impede configuracoes nulas ou negativas
  outerWorkers <- as.integer(outerWorkers)
  
  # Se nao informou quantidade valida de workers
  if(!(is.numeric(outerWorkers) && (outerWorkers > 1L))){
    stop("outerWorkers deve ser um número inteiro positivo!", call. = FALSE)
  }
  
  # Recupera a lista autoritativa de CPUs definida antes da inicializacao do R.
  # A ausencia dessa variavel impediria diferenciar recursos autorizados de CPUs
  # apenas visiveis globalmente pelo sistema operacional
  cpuSetText <- Sys.getenv("R_HPC_CPUSET", unset = "")
  
  # Se nao tem a variavel de ambiente R_HPC_CPUSET definida
  if(cpuSetText == ""){
    stop("R_HPC_CPUSET deve ser definida pelo launcher do R!", call. = FALSE)
  }
  
  # Separa a especificacao em segmentos delimitados por virgula. Cada segmento
  # pode representar uma CPU individual ou um intervalo inclusivo no formato
  # inicio-fim, conforme a notacao utilizada pelo parametro physcpubind.
  cpuSetParts <- trimws(
    strsplit(cpuSetText, ",", fixed = TRUE)[[1L]]
  )
  
  # Expande cada segmento para identificadores inteiros antes da validacao da
  # topologia. A implementacao aceita listas, intervalos ou ambos sem depender
  # de comandos externos adicionais durante a inicializacao do cluster.
  linuxCpuSet <- unique(unlist(lapply(cpuSetParts, function(cpuSetPart){
    
    # CPU individual
    if(grepl("^[0-9]+$", cpuSetPart)){
      return(as.integer(cpuSetPart))
    }
    
    # Intervalo inclusivo inicio-fim
    if(grepl("^[0-9]+-[0-9]+$", cpuSetPart)){
      
      # Extrai o range de cpu
      cpuRange <- as.integer(
        strsplit(cpuSetPart, "-", fixed = TRUE)[[1L]]
      )
      
      # Range de cpus definido no R_HPC_CPUSET de forma incorreta
      if(cpuRange[[1L]] > cpuRange[[2L]]){
        stop(glue("O intervalo {cpuSetPart} de R_HPC_CPUSET possui ordem decrescente!"), call. = FALSE)
      }
      
      # Expande cpus validos
      return(seq.int(cpuRange[[1L]], cpuRange[[2L]]))
    }
    
    # Segmento fora dos formatos aceitos
    stop(glue("O segmento '{cpuSetPart}' de R_HPC_CPUSET possui formato inválido!"), call. = FALSE)
  })))
  
  # Rejeita conjuntos com menos de duas CPUs distintas. Valores repetidos e
  # intervalos sobrepostos ja foram unificados na expansao, de modo que nenhuma
  # CPU e compartilhada entre processos distintos.
  if(length(linuxCpuSet) < 2L){
    stop("R_HPC_CPUSET deve representar pelo menos duas CPUs Linux distintas!", call. = FALSE)
  }
  
  # Solicita o formato parseable do lscpu. As linhas iniciadas por cerquilha
  # constituem metadados do utilitario e serao ignoradas pelo parser CSV
  cpuTopologyText <- try(
    system2(
      command = "lscpu",
      args = "-p=CPU,NODE,CORE,ONLINE",
      stdout = TRUE,
      stderr = FALSE
    ),
    silent = TRUE
  )
  
  # Interrompe a criacao quando o comando nao existe, nao produz registros ou
  # retorna status diferente de zero. Sem a topologia nao seria possivel garantir
  # exclusividade por nucleo fisico e localidade NUMA
  if(inherits(cpuTopologyText, "try-error") || length(cpuTopologyText) == 0L || !is.null(attr(cpuTopologyText, "status"))){
    stop("Não foi possível consultar a topologia da CPU com lscpu.", call. = FALSE)
  }
  
  # Utiliza comment.char para descartar todos os cabecalhos iniciados por
  # cerquilha sem depender da quantidade ou do texto das linhas de metadados
  cpuTopology <- read.csv(
    text = str_c(cpuTopologyText, collapse = "\n"),
    header = FALSE,
    comment.char = "#",
    col.names = c("cpu", "node", "core", "online"),
    colClasses = c("integer", "integer", "integer", "character"),
    strip.white = TRUE,
    stringsAsFactors = FALSE
  ) |> 
    as_tibble()
  
  # Normaliza a coluna ONLINE porque diferentes versoes do util-linux podem
  # representar o mesmo estado por Y ou YES no formato parseable
  cpuTopology <- cpuTopology[
    toupper(trimws(cpuTopology$online)) %in% c("Y", "YES"), , drop = FALSE
  ]
  
  # Restringe a topologia ao conjunto exportado pelo wrapper. Essa interseccao
  # impede que a funcao amplie a alocacao apenas porque outras CPUs aparecem no
  # inventario global do equipamento
  cpuTopology <- cpuTopology[
    cpuTopology$cpu %in% linuxCpuSet, , drop = FALSE
  ]
  
  # Confirma que todos os identificadores autorizados foram encontrados online.
  # Uma diferenca indicaria CPU offline, erro no wrapper ou alteracao da
  # enumeracao de hardware depois da definicao dos perfis
  if(!setequal(cpuTopology$cpu, linuxCpuSet)){
    stop("R_HPC_CPUSET contém CPUs ausentes ou offline!", call. = FALSE)
  }
  
  # Ordena os registros por node, nucleo fisico e CPU logica para tornar a
  # distribuicao deterministica e independente da ordem produzida pelo lscpu
  cpuTopology <- cpuTopology[
    order(cpuTopology$node, cpuTopology$core, cpuTopology$cpu), , drop = FALSE
  ]
  
  # Verifica se o wrapper selecionou mais de um hardware thread pertencente ao
  # mesmo nucleo fisico. Essa condicao caracterizaria uso de Hyper-Threading e
  # invalidaria a interpretacao de innerThreads como nucleos fisicos exclusivos
  if (anyDuplicated(cpuTopology[c("node", "core")])){
    stop("R_HPC_CPUSET contém hardware threads pertencentes ao mesmo núcleo físico!", call. = FALSE)
  }
  
  # Converte os identificadores Linux zero-based para a convencao one-based
  # exigida por mcaffinity e preserva a mascara original para rollback e cleanup
  cpuAffinity <- linuxCpuSet + 1L
  
  # Cpu atual em utilizacao no processo
  originalAffinity <- mcaffinity()
  
  # Se nao consegui identificar a afinidade de cpu do processo
  if(is.null(originalAffinity) || length(originalAffinity) == 0L){
    stop("Não foi possível determinar a afinidade atual do processo R!", call. = FALSE)
  }
  
  # Prioriza a CPU em que a thread principal ja se encontra. Essa decisao reduz
  # migracao do processo coordenador e preserva o pinning previamente aplicado
  # pelo runtime Intel quando a CPU pertence ao conjunto autorizado
  callerCandidates <- intersect(originalAffinity, cpuAffinity)
  
  # Defini a affinidade
  if(length(callerCandidates) == 0L){
    callerAffinity <- cpuAffinity[[1L]]
  } else {
    callerAffinity <- callerCandidates[[1L]]
  }
  
  # Remove a CPU do chamador antes do calculo de capacidade. A reserva ocorre
  # antes da divisao para impedir que o mesmo nucleo seja contabilizado no time
  # OpenMP de qualquer worker
  cpuTopology <- cpuTopology[
    cpuTopology$cpu + 1L != callerAffinity, , drop = FALSE
  ]
  
  # Quantidade de workers (processamento externo)
  availableWorkerCores <- nrow(cpuTopology)
  
  # Define a quantidade de threads para processo interno
  innerThreads <- availableWorkerCores %/% outerWorkers
  
  # Exige pelo menos um nucleo fisico por worker. Uma configuracao superior a
  # capacidade disponivel criaria processos sem recurso computacional exclusivo
  if (innerThreads < 1L){
    stop(glue(
     "O conjunto disponibiliza {availableWorkerCores} CPUs para os workers após a reserva da CPU do chamador, mas 
      {outerWorkers} workers foram solicitados."), call. = FALSE
    )
  }
  
  # Agrupa as CPUs one-based por node NUMA. Cada elemento da lista funciona como
  # uma fila ordenada de nucleos ainda elegiveis para alocacao
  cpuByNuma <- split(
    cpuTopology$cpu + 1L,
    cpuTopology$node
  )
  
  # Estado do algoritmo guloso: a proxima posicao livre de cada fila NUMA
  # (cpuPosition) e a mascara de cada worker (cpuSets). O estado e atualizado a
  # cada worker, em ordem estavel, o que assegura que cada passo considere somente
  # CPUs ainda nao atribuidas e preserve a exclusividade entre os processos PSOCK
  estadoAlocacao <- Reduce(
    f = function(estado, worker){
      
      # Calcula a capacidade residual de cada node considerando o comprimento da
      # fila e a primeira posicao ainda nao consumida por workers anteriores
      availableByNuma <- lengths(cpuByNuma) - estado$cpuPosition + 1L
      
      # Seleciona o node com maior capacidade residual. Em caso de empate,
      # which.max preserva a ordem deterministica definida pelo identificador NUMA
      targetNuma <- which.max(availableByNuma)
      
      # Mantem todo o time interno no mesmo node quando a capacidade residual
      # comporta innerThreads. Essa condicao evita acessos remotos durante as
      # regioes paralelas executadas por OpenMP, oneMKL e TBB
      if(availableByNuma[targetNuma] >= innerThreads){
        
        # Registra o intervalo contiguo da fila NUMA como mascara exclusiva do
        # worker e avanca o cursor pelo tamanho integral do time atribuido
        cpuIndex <- seq.int(
          from = estado$cpuPosition[targetNuma],
          length.out = innerThreads
        )
        estado$cpuSets[[worker]] <- cpuByNuma[[targetNuma]][cpuIndex]
        estado$cpuPosition[targetNuma] <- estado$cpuPosition[targetNuma] + innerThreads
        
      } else {
        
        # Sem node com capacidade para todo o time interno, a mascara e completada
        # uma CPU por vez (innerThreads passos), sempre no node de maior capacidade
        # residual, recalculada depois de cada CPU atribuida
        alocacaoParcial <- Reduce(
          f = function(parcial, thread){
            disponivel <- lengths(cpuByNuma) - parcial$cpuPosition + 1L
            alvo <- which.max(disponivel)
            parcial$cpus <- c(parcial$cpus, cpuByNuma[[alvo]][parcial$cpuPosition[alvo]])
            parcial$cpuPosition[alvo] <- parcial$cpuPosition[alvo] + 1L
            parcial
          },
          x = seq_len(innerThreads),
          init = list(cpuPosition = estado$cpuPosition, cpus = integer())
        )
        estado$cpuSets[[worker]] <- alocacaoParcial$cpus
        estado$cpuPosition <- alocacaoParcial$cpuPosition
      }
      
      # Estado atualizado para o proximo worker
      estado
    },
    x = seq_len(outerWorkers),
    init = list(
      cpuPosition = rep(1L, length(cpuByNuma)),
      cpuSets = vector("list", outerWorkers)
    )
  )
  # Mascaras de CPU definidas para cada worker
  cpuSets <- estadoAlocacao$cpuSets
  
  # Identifica nucleos residuais que nao formaram um grupo completo. Esses
  # nucleos permanecem intencionalmente fora das mascaras para manter todos os
  # workers com o mesmo limite de threads internas
  assignedAffinity <- unlist(cpuSets, use.names = FALSE)
  workerCpuPool <- cpuTopology$cpu + 1L
  unusedAffinity <- setdiff(workerCpuPool, assignedAffinity)
  
  nestedCluster <- NULL
  clusterReady <- FALSE
  
  # Mantem a propriedade do cluster na funcao ate que todas as validacoes sejam
  # concluidas. Antes desse ponto, qualquer erro encerra processos parciais e
  # restaura a afinidade original do chamador
  on.exit({
    if(!clusterReady){
      if (!is.null(nestedCluster)){
        invisible(try(stopCluster(nestedCluster), silent = TRUE))
      }
      
      invisible(try(mcaffinity(originalAffinity), silent = TRUE))
    }
  }, add = TRUE)
  
  # Amplia temporariamente a mascara do chamador para que os processos PSOCK
  # herdem todas as CPUs posteriormente distribuidas entre os workers
  launchAffinity <- sort(
    unique(c(callerAffinity, assignedAffinity))
  )
  # Aplica ao processo chamador a uniao das CPUs, para que os workers herdem uma
  # afinidade que contenha a respectiva mascara exclusiva
  mcaffinity(launchAffinity)
  
  # Confirma a aplicacao efetiva da mascara antes de iniciar novos processos.
  # Falhas nesse ponto normalmente indicam restricoes impostas por cgroup,
  # cpuset ou scheduler externo ao processo R
  if (!all(launchAffinity %in% mcaffinity())){
    stop("O processo R não pode utilizar todas as CPUs exportadas pelo launcher. Verifique as restrições de cgroup, cpuset e scheduler.",
      call. = FALSE
    )
  }
  
  # Inicia sessoes R independentes e define os limites antes do carregamento das
  # bibliotecas nativas. NA_character_ instrui parallelly a executar
  # Sys.unsetenv no startup do worker, evitando configuracoes conflitantes
  nestedCluster <- makeClusterPSOCK(
    workers = outerWorkers,
    rscript_libs = .libPaths()[1L],
    rscript_envs = c(
      OMP_NUM_THREADS = as.character(innerThreads),
      OMP_THREAD_LIMIT = as.character(innerThreads),
      OMP_DYNAMIC = "false",
      OMP_MAX_ACTIVE_LEVELS = "1",
      OMP_PROC_BIND = NA_character_,
      OMP_PLACES = NA_character_,
      MKL_NUM_THREADS = as.character(innerThreads),
      MKL_DOMAIN_NUM_THREADS = NA_character_,
      MKL_DYNAMIC = "false",
      KMP_AFFINITY = "respect,granularity=fine,compact,1,0",
      KMP_HW_SUBSET = NA_character_,
      KMP_INIT_AT_FORK = NA_character_,
      GOMP_CPU_AFFINITY = NA_character_,
      RCPP_PARALLEL_NUM_THREADS = as.character(innerThreads),
      TBB_NUM_THREADS = as.character(innerThreads),
      TBB_MAX_NUM_THREADS = as.character(innerThreads),
      OPENBLAS_NUM_THREADS = "1"
    ),
    autoStop = FALSE
  )
  
  # Carrega parallel no worker antes de enviar a rotina de afinidade. Essa etapa
  # garante que mcaffinity seja resolvida no processo remoto sem serializar o
  # namespace completo do pacote
  invisible(clusterEvalQ(nestedCluster, library(parallel)))
  
  # Executa uma chamada estatica com um conjunto por worker. Como o comprimento
  # de cpuSets coincide com o tamanho do cluster, cada processo recebe exatamente
  # a mascara calculada para sua posicao
  workerAffinity <- clusterApply(
    cl = nestedCluster,
    x = cpuSets,
    fun = function(cpuSet){
      mcaffinity(cpuSet)
      return(mcaffinity())
    }
  )
  
  # Compara conjuntos sem depender da ordem retornada pelo kernel. A validacao
  # exige igualdade integral e rejeita mascaras parciais ou ampliadas
  affinityApplied <- unlist(
    Map(setequal, workerAffinity, cpuSets),
    use.names = FALSE
  )
  
  # Interrompe quando algum worker nao recebeu a mascara exclusiva
  if (!all(affinityApplied)){
    stop("Não foi possível aplicar a máscara exclusiva em todos os workers.", call. = FALSE
    )
  }
  
  # Restringe o processo coordenador ao nucleo excluido das mascaras dos workers.
  # Essa separacao impede competicao durante serializacao, polling e coleta de
  # resultados do future backend
  mcaffinity(callerAffinity)
  
  if (!setequal(mcaffinity(), callerAffinity)){
    stop("Não foi possível aplicar a afinidade reservada ao processo chamador.", call. = FALSE)
  }
  
  # Registra metadados operacionais no proprio objeto para permitir auditoria,
  # diagnostico e restauracao da afinidade sem criar estruturas auxiliares
  attr(nestedCluster, "cpuAffinity")      <- workerAffinity
  attr(nestedCluster, "callerAffinity")   <- callerAffinity
  attr(nestedCluster, "originalAffinity") <- originalAffinity
  attr(nestedCluster, "innerThreads")     <- innerThreads
  attr(nestedCluster, "outerWorkers")     <- outerWorkers
  attr(nestedCluster, "unusedAffinity")   <- unusedAffinity
  attr(nestedCluster, "numaMode")         <- Sys.getenv("R_HPC_NUMA", unset = "numa_all")
  
  # Transfere a responsabilidade pelo cluster validado ao chamador. A alteracao
  # do estado impede que on.exit encerre um cluster retornado com sucesso
  clusterReady <- TRUE
  
  # Retorna cluster para processamento aninhado
  return(nestedCluster)
}
####
## Fim
# 
