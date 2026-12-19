#' @title Geracao Local de Badge SVG para Ambiente Isolado
#'
#' @usage GerarBadgeSvg(rotulo, valor, corFundo = "#2ea44f", caminhoArquivo = NULL)
#'
#' @description Cria um arquivo de imagem vetorial SVG com formatacao padrao
#' de badge sem depender de conexao externa ou servicos de terceiros.
#'
#' @param rotulo Texto descritivo da secao esquerda do badge.
#' @param valor Texto da secao direita indicando status ou medicao.
#' @param corFundo Cor em formato hexadecimal aplicada ao bloco da direita.
#' @param caminhoArquivo Caminho completo para persistencia do arquivo .svg gerado.
#'
#' @return String com a estrutura xml do svg vetorial.
#' @export
GerarShild <- function(rotulo, valor, corFundo = "#2ea44f"){
  
  # Calculo do dimensionamento horizontal com base no comprimento dos textos
  larguraRotulo <- (nchar(rotulo) * 7L) + 12L
  
  larguraValor <- (nchar(valor) * 7L) + 12L
  
  larguraTotal <- larguraRotulo + larguraValor
  
  # Posicionamento central dos textos em cada bloco
  posicaoTexto1 <- larguraRotulo / 2
  
  posicaoTexto2 <- larguraRotulo + (larguraValor / 2)
  
  # Montagem do xml vetorial padronizado do badge
  svgConteudo <- sprintf(
    '<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="20">
  <linearGradient id="b" x2="0" y2="100%%">
    <stop offset="0" stop-color="#bbb" stop-opacity=".1"/>
    <stop offset="1" stop-opacity=".1"/>
  </linearGradient>
  <mask id="a">
    <rect width="%d" height="20" rx="3" fill="#fff"/>
  </mask>
  <g mask="url(#a)">
    <path fill="#555" d="M0 0h%dv20H0z"/>
    <path fill="%s" d="M%d 0h%dv20H%dz"/>
    <path fill="url(#b)" d="M0 0h%dv20H0z"/>
  </g>
  <g fill="#fff" text-anchor="middle" font-family="DejaVu Sans,Verdana,Geneva,sans-serif" font-size="11">
    <text x="%.1f" y="15" fill="#010101" fill-opacity=".3">%s</text>
    <text x="%.1f" y="14">%s</text>
    <text x="%.1f" y="15" fill="#010101" fill-opacity=".3">%s</text>
    <text x="%.1f" y="14">%s</text>
  </g>
</svg>',
    larguraTotal,
    larguraTotal,
    larguraRotulo,
    corFundo,
    larguraRotulo,
    larguraValor,
    larguraRotulo,
    larguraTotal,
    posicaoTexto1,
    rotulo,
    posicaoTexto1,
    rotulo,
    posicaoTexto2,
    valor,
    posicaoTexto2,
    valor
  )
  
  # Gravacao em disco caso o caminho do arquivo de destino tenha sido fornecido
  if(!is.null(caminhoArquivo)){
    writeLines(svgConteudo, con = caminhoArquivo, useBytes = TRUE)
  }
  
  # Retorno do texto estruturado com a marcacao svg
  return(invisible(svgConteudo))
}