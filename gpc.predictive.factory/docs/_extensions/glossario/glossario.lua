--[[
glossario.lua: glossário a partir de um único arquivo YAML

Cadastro (glossario.yaml, na raiz do projeto): mapeamento simples termo -> definição.

  "feature store": >-
    Repositório organizado de variáveis preparadas para uso por modelos.

Marcação nos capítulos (qualquer pasta, sem caminho nem âncora):

  O [feature store]{.gl} armazena as variáveis.
  As [feature stores]{.gl key="feature store"} ...   (forma flexionada do termo)

Apêndice: a página do glossário contém uma div vazia, preenchida com todos os
verbetes do YAML em ordem alfabética:

  ::: {#glossario-verbetes}
  :::

Saída:
  - HTML: link para o verbete, com a definição em uma dica (glossario.js) e
    sublinhado pontilhado (glossario.css); cada verbete tem "Voltar à leitura".
  - PDF e demais formatos: link interno para o verbete (#gl-<termo>).
Avisos na renderização: termo marcado sem cadastro e âncoras repetidas.

Termo marcado sem cadastro: aparece em vermelho no texto (classe gl-pendente no HTML,
\textcolor{red} no PDF) e é listado em glossario.log, na raiz do projeto, com o
documento de origem. A renderização HTML de cada documento atualiza somente as linhas
desse documento; as demais são preservadas.

Configuração opcional no _quarto.yml (valores padrão abaixo):

  glossario:
    arquivo: glossario.yaml
    pagina: apendices/glossario.qmd
]]

-- Configuração padrão: arquivo de cadastro e página do apêndice
local arquivoYaml = "glossario.yaml"
local paginaGlossario = "apendices/glossario.qmd"

-- Arquivo de registro dos termos marcados sem cadastro
local arquivoLog = "glossario.log"

-- Texto da dica: a definicao sem citacoes nem referencias cruzadas, que na dica
-- apareceriam como texto cru (ex.: [@openlineage] ou @sec-...); a definicao completa,
-- com as citacoes, permanece no glossario. Remove tambem o "Ver" que ficaria sem destino
local function textoDica(definicao)
  local semCitacao = pandoc.Blocks(definicao):walk({ Cite = function() return {} end })
  local texto = pandoc.utils.stringify(semCitacao)
  texto = texto:gsub("%s*%(?%s*Ver%s*%)?%s*%.", ".")
  texto = texto:gsub("%s*%[%s*;?%s*%]", "")
  texto = texto:gsub("%s+([%.,;:])", "%1")
  texto = texto:gsub("%.%.", ".")
  texto = texto:gsub("%s%s+", " ")
  return texto
end

-- Verbetes lidos do YAML: chave em minúsculas -> {termo, ancora, definicao, dica}
local verbetes = {}

-- Termos sem cadastro encontrados no documento atual (sem repetição)
local pendentes = {}
local pendentesVistos = {}
local ordemTermos = {}
local carregado = false

-- Converte o termo em âncora previsível: "Feature store" -> "gl-feature-store"
local acentos = {
  ["á"]="a", ["à"]="a", ["â"]="a", ["ã"]="a", ["ä"]="a",
  ["é"]="e", ["ê"]="e", ["è"]="e", ["ë"]="e",
  ["í"]="i", ["î"]="i", ["ì"]="i", ["ï"]="i",
  ["ó"]="o", ["ô"]="o", ["õ"]="o", ["ò"]="o", ["ö"]="o",
  ["ú"]="u", ["û"]="u", ["ù"]="u", ["ü"]="u", ["ç"]="c", ["ñ"]="n"
}
local function ancora(termo)
  local texto = pandoc.text.lower(termo)
  for comAcento, semAcento in pairs(acentos) do
    texto = texto:gsub(comAcento, semAcento)
  end
  texto = texto:gsub("[^a-z0-9]+", "-"):gsub("^%-+", ""):gsub("%-+$", "")
  return "gl-" .. texto
end

-- Pasta do projeto (onde ficam _quarto.yml e glossario.yaml)
local function pastaProjeto()
  if quarto.project and quarto.project.directory then
    return quarto.project.directory
  end
  if os.getenv("QUARTO_PROJECT_DIR") then
    return os.getenv("QUARTO_PROJECT_DIR")
  end
  -- Documento renderizado avulso (ex.: ebook_pdf.qmd): usa a pasta do próprio documento
  return pandoc.path.directory(quarto.doc.input_file or ".")
end

-- Lê o YAML uma única vez, usando o leitor de metadados do próprio Pandoc
local function carregarVerbetes()
  if carregado then return end
  carregado = true
  local caminho = pandoc.path.join({pastaProjeto(), arquivoYaml})
  local arquivo = io.open(caminho, "r")
  if not arquivo then
    quarto.log.warning("glossario: arquivo não encontrado: " .. caminho)
    return
  end
  local conteudo = arquivo:read("a")
  arquivo:close()
  local meta = pandoc.read("---\n" .. conteudo .. "\n---\n", "markdown").meta

  -- Cada chave vira um verbete; âncoras repetidas são informadas
  local ancorasUsadas = {}
  for termo, valor in pairs(meta) do
    local definicao
    if pandoc.utils.type(valor) == "Blocks" then
      definicao = valor
    elseif pandoc.utils.type(valor) == "Inlines" then
      definicao = pandoc.Blocks({pandoc.Para(valor)})
    else
      definicao = pandoc.Blocks({pandoc.Para(pandoc.Inlines(pandoc.utils.stringify(valor)))})
    end
    local id = ancora(termo)
    if ancorasUsadas[id] then
      quarto.log.warning("glossario: os termos '" .. ancorasUsadas[id] .. "' e '" .. termo ..
                         "' geram a mesma âncora (" .. id .. ")")
    end
    ancorasUsadas[id] = termo
    verbetes[pandoc.text.lower(termo)] = {
      termo = termo,
      ancora = id,
      definicao = definicao,
      dica = textoDica(definicao)
    }
    table.insert(ordemTermos, termo)
  end

  -- Ordem alfabética sem distinguir maiúsculas nem acentos
  table.sort(ordemTermos, function(a, b) return ancora(a) < ancora(b) end)
end

-- Caminho do documento atual em relação à pasta do projeto
local function caminhoAtual()
  local entrada = quarto.doc.input_file or ""
  local relativo = pandoc.path.make_relative(entrada, pastaProjeto())
  return (relativo:gsub("\\", "/"))
end

-- Destino do link para um verbete, a partir do documento atual
local function destino(id)
  if not quarto.doc.is_format("html") then
    return "#" .. id
  end
  local atual = caminhoAtual()
  if atual == paginaGlossario then
    return "#" .. id
  end
  local _, niveis = atual:gsub("/", "")
  local html = paginaGlossario:gsub("%.qmd$", ".html")
  return string.rep("../", niveis) .. html .. "#" .. id
end

-- O Quarto reescreve caminhos do _quarto.yml relativos à pasta de cada capítulo
-- ("glossario.yaml" vira "../glossario.yaml"); aqui eles voltam a ser relativos ao projeto
local function relativoAoProjeto(caminho)
  local pastaDoc = pandoc.path.directory(caminhoAtual())
  local partes = {}
  for parte in (pastaDoc .. "/" .. caminho):gmatch("[^/]+") do
    if parte == ".." then
      table.remove(partes)
    elseif parte ~= "." then
      table.insert(partes, parte)
    end
  end
  return table.concat(partes, "/")
end

-- Etapa 1: lê a configuração opcional do _quarto.yml
local function lerConfiguracao(meta)
  local config = meta.glossario
  if config then
    if config.arquivo then
      arquivoYaml = relativoAoProjeto(pandoc.utils.stringify(config.arquivo))
    end
    if config.pagina then
      paginaGlossario = relativoAoProjeto(pandoc.utils.stringify(config.pagina))
    end
  end
  carregarVerbetes()
  if quarto.doc.is_format("html") then
    quarto.doc.add_html_dependency({
      name = "glossario",
      version = "1.0.0",
      stylesheets = {"glossario.css"},
      scripts = {{path = "glossario.js", afterBody = true}}
    })
  end
end

-- Etapa 2: preenche o apêndice com todos os verbetes, em ordem alfabética
local function gerarApendice(div)
  if div.identifier ~= "glossario-verbetes" then return nil end
  local blocos = pandoc.Blocks({})
  if #ordemTermos == 0 then
    blocos:insert(pandoc.Para(pandoc.Inlines("Nenhum termo cadastrado em " .. arquivoYaml .. ".")))
  end
  for _, termo in ipairs(ordemTermos) do
    local verbete = verbetes[pandoc.text.lower(termo)]
    blocos:insert(pandoc.Header(2, pandoc.Inlines(termo),
                                pandoc.Attr(verbete.ancora, {"unnumbered", "gl-verbete"})))
    blocos:extend(verbete.definicao)
    -- Controle de retorno: visível só quando o leitor veio de um termo marcado
    if quarto.doc.is_format("html") then
      blocos:insert(pandoc.RawBlock("html",
        '<p class="gl-voltar" hidden><a href="#" class="gl-voltar-link">' ..
        '<i class="bi bi-arrow-return-left" aria-hidden="true"></i> Voltar à leitura</a></p>'))
    end
  end
  div.content = blocos
  return div
end

-- Termo sem cadastro: registra para o glossario.log e destaca em vermelho
local function marcarPendente(chave, conteudo)
  quarto.log.warning("glossario: termo marcado sem cadastro em " .. arquivoYaml .. ": '" ..
                     chave .. "' (" .. caminhoAtual() .. ")")
  if not pendentesVistos[chave] then
    pendentesVistos[chave] = true
    table.insert(pendentes, chave)
  end
  if quarto.doc.is_format("html") then
    return pandoc.Span(conteudo, pandoc.Attr("", {"gl-pendente"},
                       {{"title", "Termo sem cadastro no glossário: " .. chave}}))
  end
  if quarto.doc.is_format("latex") then
    local inlines = pandoc.Inlines({pandoc.RawInline("latex", "\\textcolor{red}{")})
    inlines:extend(conteudo)
    inlines:insert(pandoc.RawInline("latex", "}"))
    return inlines
  end
  return conteudo
end

-- Etapa 3: transforma cada termo marcado em link para o verbete
local function marcarTermo(span)
  if not span.classes:includes("gl") then return nil end
  local chave = span.attributes["key"] or pandoc.utils.stringify(span.content)
  local verbete = verbetes[pandoc.text.lower(chave)]
  if not verbete then
    return marcarPendente(chave, span.content)
  end
  if quarto.doc.is_format("html") then
    return pandoc.Link(span.content, destino(verbete.ancora), "",
                       pandoc.Attr("", {"termo-glossario"}, {{"data-gl-def", verbete.dica}}))
  end
  return pandoc.Link(span.content, destino(verbete.ancora))
end

-- Etapa 4: atualiza o glossario.log com os termos sem cadastro do documento atual.
-- Só a renderização HTML grava o registro, pois o PDF reúne vários capítulos em um
-- único documento. Cada linha tem o documento e o termo, separados por tabulação.
local function gravarLog(doc)
  if not quarto.doc.is_format("html") then return nil end
  local atual = caminhoAtual()
  local caminho = pandoc.path.join({pastaProjeto(), arquivoLog})
  local cabecalho = "# Termos marcados sem cadastro em " .. arquivoYaml ..
                    ". Gerado pelo filtro glossario; não editar."
  -- Mantém as linhas dos outros documentos
  local linhas = {}
  local existente = io.open(caminho, "r")
  if existente then
    for linha in existente:lines() do
      local documento = linha:match("^([^\t#][^\t]*)\t")
      if documento and documento ~= atual then
        table.insert(linhas, linha)
      end
    end
    existente:close()
  end
  -- Acrescenta as linhas do documento atual
  for _, chave in ipairs(pendentes) do
    table.insert(linhas, atual .. "\t" .. chave)
  end
  table.sort(linhas)
  local saida = io.open(caminho, "w")
  if not saida then
    quarto.log.warning("glossario: não foi possível gravar " .. caminho)
    return nil
  end
  saida:write(cabecalho, "\n")
  for _, linha in ipairs(linhas) do saida:write(linha, "\n") end
  saida:close()
  return nil
end

return {
  {Meta = lerConfiguracao},
  {Div = gerarApendice},
  {Span = marcarTermo},
  {Pandoc = gravarLog}
}
