# Validação da documentação

Verificações realizadas em 29/11/2026 com Quarto CLI 1.8.25, R 4.5, XeLaTeX (TeX Live) e Chrome
sem acesso à internet.

| Item | Resultado |
|---|---|
| Livro | `quarto render --to html` sem avisos; 87 páginas em `_technical_guide/` |
| Execução sem internet | Todas as páginas abertas com as requisições externas bloqueadas, nos temas claro e escuro: nenhuma requisição externa, nenhum erro de JavaScript |
| Estrutura | Prefácio, Introdução, Fundamentos, teoria e métodos, Implementação (Execução, Resultados, Referência de funções) e Apêndices (Referências, Glossário), no HTML e no PDF |
| Glossário: marcação | Duas ocorrências no mesmo capítulo, uma em outro capítulo e uma em página de função: mesmo sublinhado pontilhado turquesa, cor do texto preservada, mesma dica |
| Glossário: navegação | Clique e Enter abrem o mesmo verbete; foco do teclado visível; dica aparece no foco e fecha com Esc |
| Glossário: retorno | "Voltar à leitura" retorna ao capítulo de origem com a posição de rolagem restaurada (o Quarto desliga a restauração automática do navegador; o filtro guarda e restaura a posição); no acesso direto ao apêndice o controle fica oculto |
| Glossário: apêndice | Todos os termos do YAML em ordem alfabética, inclusive termo cadastrado e não citado |
| Glossário: atualização | Definição alterada no YAML: dicas e verbete atualizados após nova renderização |
| Glossário: roxygen2 | Marcação `[termo]{.gl}` no cabeçalho roxygen2 preservada pela `RenderRoxygenToQuarto` |
| Glossário: PDF | Cada ocorrência marcada é um link interno para o verbete |
| Acessibilidade | Botão com tamanho do texto, espaçamento, sublinhado de links e redução de animações; operável pelo teclado; escolhas mantidas após recarregar. Auditoria axe-core (WCAG 2 A/AA): sem violações nos recursos novos |

Pendências fora deste repositório (conteúdo gerado pela `RenderRoxygenToQuarto`):

- `TuneModelBoundsXGBoost`: fórmula `$[\log_{10} 0{,}015; \log_{10} 0{,}08]$` quebrada em duas linhas
  de uma tabela; o PDF não compila enquanto ela não estiver em uma única linha.
- Selo de ciclo de vida das páginas de funções sem texto alternativo para leitores de tela.

Limites: os widgets usam dados sintéticos ou de exemplo.
