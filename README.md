# Predictive Factory · Technical Guide

![R](gpc.predictive.factory/docs/images/badges/lang-r.svg) ![C++](gpc.predictive.factory/docs/images/badges/lang-cpp.svg) ![Fortran](gpc.predictive.factory/docs/images/badges/lang-fortran.svg)
![Quarto](gpc.predictive.factory/docs/images/badges/lang-quarto.svg) ![AVX-512](gpc.predictive.factory/docs/images/badges/tec-avx512.svg)
![Intel oneAPI](gpc.predictive.factory/docs/images/badges/tec-oneapi.svg) ![oneMKL](gpc.predictive.factory/docs/images/badges/tec-mkl.svg)
![DuckDB](gpc.predictive.factory/docs/images/badges/tec-duckdb.svg) ![Oracle Database](gpc.predictive.factory/docs/images/badges/tec-oracle.svg)

Technical Guide da Predictive Factory, em Quarto, com tema claro e escuro, busca, componentes
interativos e exportação PDF. O guia é a especificação da implementação: o código descrito está na raiz do repositório,
nas pastas irmãs do servidor (`gpc.gerais`, `gpc.templates`, `gpc.predictive.factory` e as
learning tasks `gpc.predictive.*`), e o livro fica em `gpc.predictive.factory/docs/`. Funciona **100% offline**: depois de renderizar, basta abrir `_technical_guide/index.html`
com dois cliques, sem servidor local e sem internet. d3, Observable Plot e Font Awesome ficam em
`recursos/`; as fórmulas usam MathML, nativo do navegador.

## O pipeline em diagramas

### Processo: do `pipelineBegin` ao `pipelineFinish`

<img src="gpc.predictive.factory/diagramas/processo_pipeline.svg" alt="Processo animado do pipeline targets: um token percorre, em ordem, os 34 nós tar_target das sete fases da BuildPipeline(), do pipelineBegin ao pipelineFinish, e muda de forma e de cor em cada nó. As lineages de treino e de predição aparecem como um cartão empilhado com 22 quadrados, um por lineage do tar_map." width="100%">

Cada parada é um `tar_target`, na ordem em que a `BuildPipeline()` concatena as fases. As
lineages de treino e de predição são um único cartão empilhado: o `tar_map` cria um nó por
função `GenerateFeatureLineage_IM_ML_*` (22 hoje), e os 22 quadrados acendem um a um quando o
token passa. O token muda de forma conforme o que o nó entrega (verificação, registro, filtro,
tabela, gravação, modelo, relatório) e vai do laranja ao turquesa. Na execução, o `crew` roda
em paralelo os nós independentes. A versão em página está em
[`processo_pipeline.html`](gpc.predictive.factory/diagramas/processo_pipeline.html).

### Fluxo dos dados

![Fluxo dos dados: tabelas de origem do Oracle, features In-Memory e TARGET, feature store no DuckDB em memória, modelagem, predição e registro, modelo e relatórios em arquivo, e deploy para o DuckDB nativo e o Oracle](gpc.predictive.factory/diagramas/fluxo_dados.png)

As features são calculadas no Oracle (tabelas In-Memory); a modelagem e a predição rodam no
DuckDB em memória (`im`). Depois do `tar_make()`, a `RunPipeline()` troca os identificadores
provisórios pelos definitivos e copia os resultados para o DuckDB nativo (`dk`) e para o
Oracle. [Abrir em página](gpc.predictive.factory/diagramas/fluxo_dados.html)

### Modelo de dados (ER)

![Modelo entidade-relacionamento das tabelas ML_*, com ML_FEATURE_GENERATION ao centro](gpc.predictive.factory/diagramas/modelo_er.png)

Tabelas `ML_*` de `Sources/oracle_predictive_factory_create_tables_ML.sql`, iguais no Oracle e
no DuckDB nativo. Uma geração de features (data de referência e janelas) é reaproveitada pelos
modelos que a usam; cada modelo registrado tem seu target, suas predições e seus artefatos.
[Abrir em página](gpc.predictive.factory/diagramas/modelo_er.html)

## Organização do repositório

```
.
├── gpc.gerais/                 funções corporativas comuns (Funcoes/)
├── gpc.templates/              SQL parametrizado (*.sql.template)
├── gpc.predictive.factory/     Predictive Factory (_Setup.R, _targets.R, Funcoes/, Sources/)
│   ├── diagramas/              diagramas deste README (HTML, PNG e o processo animado em SVG)
│   └── docs/                   este Technical Guide (livro Quarto)
├── gpc.predictive.desercao/    learning task (_Main.R, Funcoes/, Sources/model_card.yaml)
├── gpc.predictive.of_inflow/   learning task
└── gpc.predictive.of_outflow/  learning task
```

As alterações de cada versão estão em `NEWS.md`. Nas seções abaixo, os caminhos são
relativos a `gpc.predictive.factory/docs/`, pasta a partir da qual os comandos são executados.

## Construir

Requisitos: Quarto CLI 1.5 ou posterior no PATH e R. Para o PDF: XeLaTeX, `fvextra` e fontes DejaVu.

```r
# RStudio Server, na pasta gpc.predictive.factory/docs
Sys.setenv(PF_PROJETO = "..")                      # pasta com Funcoes/*.R
source("build.R", encoding = "UTF-8")              # funções + livro em _technical_guide/
source("buildPdf.R", encoding = "UTF-8")           # PDF em ebook_pdf.pdf
```

```bash
# Terminal, na pasta gpc.predictive.factory/docs
Rscript scripts/funcoes.R ..
Rscript scripts/features-catalogo.R   # catálogo de features (implementacao/_features-catalogo.qmd)
Rscript scripts/json-viewer.R          # visualizador de contratos (widgets/json_viewer.html)
bash scripts/diagramas.sh              # diagramas Mermaid 12 em SVG (images/diagramas/)
quarto render                      # livro em _technical_guide/
quarto render ebook_pdf.qmd        # PDF
```

Ao final do `quarto render`, `scripts/busca-offline.R` embute o índice de busca no próprio
JavaScript do livro, para que a busca funcione em `file://`.

## Estrutura

| Caminho | Conteúdo |
|---|---|
| `_quarto.yml` | Livro: partes, apêndices, tema e opções globais |
| `index.qmd` | Página inicial com cartões de navegação |
| `prefacio.qmd` | Prefácio (projeto UFRGS e Banrisul) |
| `introducao/` | Introdução |
| `fundamentos/` | Parte Fundamentos: Padrões, normas e conceitos; Teoria e métodos |
| `implementacao/` | Parte Implementação: Arquitetura, Features e Modeling |
| `referencia/` | Parte Implementação: Referências (`index.qmd`, `ordem-pipeline.csv`) |
| `referencia/funcoes/` | Páginas `.qmd` geradas pela `RenderRoxygenToQuarto`, uma por função da Predictive Factory |
| `referencia/learning-tasks/` | Páginas das funções de cada learning task |
| `apendices/` | Apêndices: Bibliografia, Glossário e TODO (pendências) |
| `diagramas/` | Fontes Mermaid 12 (ishikawa e treeView) e configuração do Mermaid CLI |
| `dados/features-estudo.csv` | Nomes das features no estudo de referência, extraídos da análise descritiva |
| `glossario.yaml` | Cadastro único dos termos do glossário |
| `_extensions/glossario/` | Filtro do glossário: marcação no texto, dicas e geração do apêndice |
| `_interativos/` | Um arquivo por componente interativo, usado com `include` nos capítulos |
| `widgets/` | Páginas HTML dos componentes e o núcleo `pf-metrics.js`/`pf-metrics.css` |
| `recursos/` | Cópias locais de d3, Plot e Font Awesome; ajuste de altura dos iframes; botão de acessibilidade |
| `ebook_pdf.qmd` | Ordem dos capítulos no PDF |
| `estilo/` | Temas claro e escuro (SCSS) e estilos comuns (`pf.css`) |
| `scripts/funcoes.R` | Gera as páginas de funções e os índices na ordem do pipeline |
| `scripts/features-catalogo.R` | Gera o catálogo de features por lineage |
| `scripts/json-viewer.R` | Gera o visualizador de contratos a partir de `../Sources` |
| `scripts/diagramas.sh` | Renderiza `diagramas/*.mmd` em SVG com o Mermaid CLI |
| `scripts/busca-offline.R` | Habilita a busca em `file://` após a renderização |
| `referencias.bib`, `abnt.csl` | Bibliografia única do livro e estilo ABNT |

## Referência de funções

As páginas ficam em `referencia/funcoes/` e são geradas pela função `RenderRoxygenToQuarto` do
projeto predictive.factory. O caminho mais simples é:

```bash
Rscript scripts/funcoes.R ..
```

O script carrega `Sources/RenderRoxygenToQuarto.R` do projeto, gera um `.qmd` por função em
`referencia/funcoes/` e depois:

- monta o índice da Referência de funções na ordem do pipeline, conforme `referencia/ordem-pipeline.csv`;
  as funções sem uso ficam na seção **Fora do pipeline**;
- atualiza a lista de páginas no `_quarto.yml` (entre os marcadores `# >>> funcoes` e `# <<< funcoes`);
- gera `_referencia-pdf.qmd` para o PDF;
- gera as páginas das learning tasks (pastas `gpc.predictive.*` irmãs do projeto) em
  `referencia/learning-tasks/<task>/`.

Também é possível rodar a `RenderRoxygenToQuarto` direto no projeto, com
`pathOutputQmd = "<este repositório>/referencia/funcoes"`, e depois `Rscript scripts/funcoes.R`
sem argumentos para refazer os índices. Uma função nova que não esteja no CSV entra em
**Fora do pipeline** até ser adicionada a ele. Edite sempre o roxygen2, não os `.qmd` gerados.

As citações do roxygen2 (`@references` com `- @chave`) são resolvidas pelo `referencias.bib`, que
é a bibliografia única do livro.

## Glossário

Cada termo é cadastrado **uma única vez** em `glossario.yaml`: a chave é o termo na denominação
original (em inglês) e o valor é a definição em português.

```yaml
"feature store": >-
  Repositório organizado de variáveis preparadas para uso por modelos
  de aprendizado de máquina.
```

Para marcar uma ocorrência no texto, em qualquer capítulo e em qualquer pasta, basta envolver o
termo; não há caminho nem âncora a informar:

```markdown
O [feature store]{.gl} reúne as variáveis do modelo.
As [feature stores]{.gl key="feature store"} ...   <!-- forma flexionada -->
```

Repita a marcação quantas vezes quiser, inclusive no mesmo capítulo. Nas páginas de funções, a
marcação vai no cabeçalho roxygen2 (por exemplo, em `@description`) e é preservada pela
`RenderRoxygenToQuarto`.

Ao renderizar, o filtro `_extensions/glossario`:

- transforma cada termo marcado em link para o verbete, com sublinhado pontilhado turquesa, a cor
  do texto preservada e a definição em uma dica (mouse ou foco do teclado; Esc fecha);
- gera o apêndice **Glossário** com todos os termos do YAML em ordem alfabética, inclusive os que
  ainda não foram citados, com âncoras previsíveis (`gl-feature-store`);
- mostra em cada verbete o controle **Voltar à leitura**, só quando o leitor veio de um capítulo;
  o retorno usa o histórico do navegador e restaura a posição de leitura;
- no PDF, transforma cada termo em link interno para o verbete;
- avisa na renderização quando um termo marcado não está cadastrado ou quando dois termos geram a
  mesma âncora.

Depois de alterar uma definição no YAML, basta renderizar de novo: dicas e verbetes são refeitos.

## Acessibilidade

O botão no canto inferior direito de cada página abre um painel com tamanho do texto, espaçamento
ampliado, sublinhado em todos os links e redução de animações. As escolhas ficam salvas no
navegador e valem em todas as páginas. O código está em `recursos/acessibilidade.html`.

## Componentes interativos

Cada componente tem um arquivo em `_interativos/` e entra no capítulo com uma linha:

```markdown
{{< include ../_interativos/roc-auc.qmd >}}
```

Os arquivos de `_interativos/` contêm um `iframe` que aponta para uma página em `widgets/`; no
PDF, o `iframe` é trocado por um aviso de texto. As páginas de `widgets/` usam apenas
JavaScript clássico (`<script src>`), aceito pelo navegador em `file://`; por isso não há
Observable JS nem módulos ES. A altura de cada `iframe` é ajustada por
`recursos/ajuste-iframes.html`: o `id` do `iframe` deve ser `frame-<id>` e o widget deve chamar
`PF.autoResize('<id>')`. Para criar um componente, copie `widgets/sampling_strategy.html` e um
arquivo de `_interativos/` e troque o `id`, o título e o caminho.

| Componente | Capítulo |
|---|---|
| `split-treino-teste`, `validacao-cruzada`, `roc-auc`, `pr-auc`, `plot-escores`, `formattable` | Teoria e métodos |
| `sby-conceptual`, `sby-avx512`, `gb-playground`, `supertree` | Teoria e métodos |
| `sampling-strategy` | Features |
| `json-viewer`, `contract-dag` | Arquitetura |

## Diagramas

Os diagramas ficam no próprio capítulo, em blocos `{mermaid}`, com o Mermaid embarcado no
Quarto. Os tipos que ele ainda não suporta (`ishikawa-beta` e `treeView-beta`, do Mermaid 12)
ficam em `diagramas/*.mmd` e são convertidos em SVG por `scripts/diagramas.sh`, que usa o
Mermaid CLI e um Chrome local (`diagramas/puppeteer.json`).

## Shields

Cada shield é um SVG independente em `images/badges/`, com o ícone embutido (funciona offline) e,
na página inicial, link para o site ou repositório oficial. Para editar, altere a tabela em
`scripts/badges.R` (rótulo, valor, cor, ícone e link) e execute `Rscript scripts/badges.R`.

- `si-*` e `bi-*`: ícones monocromáticos em `images/badges/icones/` (Simple Icons, CC0; Bootstrap Icons, MIT).
- `logo-*`: logotipos coloridos em PNG em `images/badges/logos/`, obtidos dos sites oficiais
  (oneAPI, OpenMP, mimalloc, XGBoost, targets, tarchetypes, Oracle) e, no caso do jemalloc, da imagem fornecida.

## Publicação no GitLab Pages

`.gitlab-ci.yml`, na raiz do repositório, publica a pasta
`gpc.predictive.factory/docs/_technical_guide/`, já gerada no servidor, como `public/`, sem
renderizar no runner. Antes do push, gere o site e o PDF (`build.R` e `buildPdf.R`) e faça commit da pasta.
