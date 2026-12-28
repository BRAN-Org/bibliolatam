# Changelog

Todas as alterações notáveis neste projeto serão documentadas neste arquivo.

O formato é baseado em [Keep a Changelog](https://keepachangelog.com/pt-BR/1.0.0/), e este projeto adere ao [Semantic Versioning](https://semver.org/lang/pt-BR/).

## [1.1.1] - 2026-12-28

### Fix
- **Filtro e inferência de idioma `LA` (Issue `#50`)** (`R/utils_sources.R`, `R/download_scielo_search.R`, `R/download_vufind.R`, `R/omnisearch_bibliolatam.R`): remoção dos fallbacks hardcoded `"PORTUGUESE"` / `"SPANISH"` quando a API omite idioma, introdução de `bl_infer_language_label()` / `bl_detect_text_lang()` com priorização do idioma do título em registros bilíngues do VuFind, `NA_character_` para textos ambíguos e filtro por fonte antes do corte `limit_per_source`.
- **Encoding determinístico multi-OS e scripts não-latinos** (`R/utils_sources.R`, `R/read_bdtd.R`, `R/read_scielo.R`, `R/read_spell.R`, `R/read_dialnet.R`, `R/read_redalyc.R`, `R/read_teseo.R`, `R/query_engine.R`, `R/mod_omnisearch_inspector.R`, `R/shiny_omnisearch.R`, `R/merge_bibliolatam.R`): promoção de `bl_strip_accents_ascii(preserve_case = FALSE)` para `R/utils_sources.R`, remoção de todas as 9 chamadas restantes a `iconv(..., to = "ASCII//TRANSLIT")` e `from = ""`, validação UTF-8 estrita (`bl_is_valid_utf8_file`, `bl_read_lines_utf8`, `bl_read_csv_utf8`) antes de fallback Latin-1, proteção catalão/galego em `detect_pt_es_lang()` e preservação de scripts não-latinos em `normalize_title_str()`.
- **Cliente HTTP VuFind/Crossref e paginação por cursor OpenAlex** (`R/utils_sources.R`, `R/download_vufind.R`, `R/download_scielo_search.R`, `R/download_dialnet.R`, `R/download_teseo.R`): suporte a `HTTP 429` + `Retry-After` em `bl_http_get_text()`, migração de `query_vufind_api()` e `download_scielo_search()` para o cliente com retry, paginação por cursor (`cursor=*` -> `meta$next_cursor`) em `query_openalex_works()` e pushdown nativo `language:` em `download_dialnet()` e `download_teseo()`.

### Feat
- **Notas da Versão (Patch Notes) e feedback de usabilidade no app** (`R/release_notes.R`, `R/app_bibliolatam.R`, `R/shiny_info.R`, `R/i18n.R`, `R/ui_icons.R`, `inst/app/www/js/shell.js`, `inst/app/www/css/layout.css`, `inst/app/www/css/components.css`): badge clicável `v1.1.1` na barra superior com ponto de novidade, abertura automática 1x por versão nova do modal trilíngue de patch notes e pedido de feedback (GitHub Issue pré-preenchida, e-mail e log da última busca) e integração do mesmo conteúdo na aba `Sobre` com notas de transparência metodológica das APIs.

### Docs
- Sincronização de `README.md`, `README.pt-BR.md` e `README.es.md` (Workflow/Fluxo/Flujo 1 atualizado para o Workbench atual, Dialnet/TESEO e `TC` real do OpenAlex na matriz de compatibilidade, versão `1.1.1` no BibTeX e seção de feedback).
- Atualização de `DESCRIPTION`, `NEWS.md`, `CITATION.cff`, `.zenodo.json`, `cran-comments.md`, `TODO.md` e documentação Rd (`man/download_dialnet.Rd`, `man/download_teseo.Rd`).

### Test
- Adição de `tests/testthat/test-encoding_and_http.R` cobrindo transliteração determinística, validação UTF-8 vs Latin-1, catalão/galego e não-latinos, inferência de idioma da Issue `#50`, `Retry-After` de `HTTP 429`, paginação por cursor OpenAlex e pushdown `language:`.
- Ampliação de testes de UI/i18n para o modal de notas da versão, badge `#dwReleaseNotesBtn` e card de feedback nos 3 idiomas.

## [1.1.0] - 2026-12-23

### Feat
- **Motor de busca estruturada e expansão trilíngue** (`R/query_engine.R`, `R/omnisearch_bibliolatam.R`): `build_bibliolatam_query()`, `compile_query_for_backend()` (`crossref`, `vufind`, `openalex`), exclusão determinística `NOT` pós-coleta e `expand_query_multilingual()` (léxico PT/ES/EN + Wikidata opcional).
- **Novas fontes e SPELL v2** (`R/download_dialnet.R`, `R/read_dialnet.R`, `R/download_teseo.R`, `R/read_teseo.R`, `R/download_spell.R`, `R/read_spell.R`, `inst/extdata/spell_issns.csv`): integração Dialnet e TESEO via OpenAlex + parsers locais, `download_spell()` via Crossref com catálogo curado de ISSNs e filtro `degree` em `download_bdtd()`.
- **Workbench Omnisearch modular** (`R/app_bibliolatam.R`, `R/shiny_omnisearch.R`, `R/mod_omnisearch_sidebar.R`, `R/mod_omnisearch_inspector.R`, `R/ui_components.R`, `R/ui_icons.R`, `inst/app/www/`): CSS e JS externalizados, modos `Simples` e `Avançada`, abas conectadas, tema claro/escuro completo, triagem PRISMA em 3 estados (`Incluir`, `Dúvida`, `Excluir`), indicadores quadrados de completude (`TI`, `AU`, `AB`, `DE`, `DOI`, `CR`) com tooltip no hover, card flutuante de progresso em tempo real e ícones Lucide SVG offline.
- **Sessões locais, importação unificada e exportadores** (`R/sessions.R`, `R/read_auto.R`, `R/export_formats.R`, `R/shiny_import_hub.R`, `R/shiny_settings.R`): auto-save local e snapshots `.rds`, `read_bibliolatam()`, `export_ris()`, `export_bibtex()`, `export_prisma_report()`, modal `Tesauro VOSviewer` no menu `Exportar & Dados` e diagnósticos `bibliolatam_last_run()` (`R/diagnostics.R`).

### Fix
- **Compatibilidade com `bibliometrix` no CRAN** (`R/as_bibliometrix.R`, `man/as_bibliometrix.Rd`): extração de `AU_UN`, `AU1_UN`, `AU_CO` e `AU1_CO` em caixa alta preservando `C1`, corrigindo erro `Affiliation_frac$Frequency`, e restauração da tag `@return` (`\value{}`) no manual Rd.
- **Isolamento de diretórios em check/testes** (`R/diagnostics.R`, `R/sessions.R`): uso de `tempdir()` sob `TESTTHAT` e `_R_CHECK_PACKAGE_NAME_`.
- **Correções de interface e exportação** (`inst/app/www/js/workbench.js`, `R/shiny_omnisearch.R`, `R/export_formats.R`): correção de erro de sintaxe no card de progresso, remoção de botões redundantes e da tela manual `#dwStepDedup`, correção da prévia `Query APIs` (`compile_query_for_backend`), escape LaTeX (`&`, `%`, `_`) em `export_bibtex()`, newline final no JSON de `export_prisma_report()` e alinhamento visual das abas `APIs & Rede`, `Importar Lote` e `Qualidade & PRISMA-S`.
- **Auditoria e performance em `merge_bibliolatam()`**: bloqueio de conflito de DOI, compatibilidade de tipo documental, desduplicação intra-fonte, sobrenomes compostos hispânicos, títulos bilíngues OAI-PMH, variantes de separador DOI e poda O(1) por comprimento/fast-path exato.

### Docs
- Sincronização de `README.md`, `README.pt-BR.md` e `README.es.md` com badges de versão e downloads do CRAN e tabelas atualizadas para as 7 fontes online.
- Atualização de `NEWS.md`, `cran-comments.md`, `CITATION.cff` e `.zenodo.json` para `1.1.0`.

### Chore / Test
- Expansão de `.github/workflows/check.yml` com matriz CRAN multi-OS (`ubuntu-latest` release/devel, `windows-latest`, `macos-latest`) e checagem `node --check` para JS.
- Novos testes em `test-diagnostics.R`, `test-dialnet_teseo.R`, `test-query_engine.R`, `test-export_and_auto.R`, `test-shiny_omnisearch.R`, `test-bibliometrix_analytical.R` e `test-adversarial_merge_benchmark.R`.
- Remoção de `AGENTS.md` do rastreamento Git e inclusão de `AGENTS.md`, `agent.md`, `design/` e `..Rcheck/` no `.gitignore`.

## [1.0.0] - 2026-10-20

### Fixed
- Conformidade estrita com as diretrizes do CRAN e feedback de revisão (Leonore Hochhauser):
  - Adição e detalhamento da tag `\value` em todas as 30 funções exportadas, documentando classes S3 de retorno e efeitos colaterais nos módulos Shiny server (`bibliolatamMergeServer`, `omnisearchServer`, `redalycServer`, etc.).
  - Encapsulamento de exemplos de funções interativas com `if (interactive()) {}`.
  - Remoção de código comentado em exemplos (`read_redalyc`) e inclusão de fixture representativa BibTeX (`inst/extdata/redalyc_sample.bib`).
  - Documentação explícita do uso de `\donttest{}` exclusivamente para funções dependentes de APIs de rede externas no `cran-comments.md`.

### Added
- Lançador oficial da aplicação standalone interativa (`run_app`) com navegação por abas integrando Omnisearch, SciELO, BDTD, Oasisbr, Redalyc, Merge e Sobre.
- Suporte a execução dual-mode nos módulos de servidor do Shiny com detecção dinâmica `is_biblioshiny` e resiliência com fallback para exportação (.RData/.CSV) fora do biblioshiny (`values = NULL`).
- Vetorização completa de `normalize_authors()` aceitando vetores de strings de autores de qualquer extensão.
- Cobertura de 100% de exemplos (`@examples`) e retornos (`@return`) na documentação Roxygen em todas as 30 funções exportadas.
- Inclusão de `cran-comments.md` na raiz para o processo de submissão ao CRAN.
- Elaboração de vignette instrutiva completa em `vignettes/introduction-to-bibliolatam.Rmd`.
- Declaração de `jsonlite`, `utils` e `tools` em `Imports:` no `DESCRIPTION`.
- Estrutura inicial do pacote R `bibliolatam` com compatibilidade planejada para `bibliometrix`.
- Conversor canônico `as_bibliometrix()` com geração automática de tags `SR`, `SR_FULL`, `JI`, `J9` e validação de contrato `bibliometrixDB`.
- Parser tabular SPELL / ANPAD (`read_spell`) com detecção automática de delimitadores e normalização de autores.
- Parser tabular SciELO CSV (`read_scielo`) para exportações multilíngues.
- Parser de XML completo NLM/JATS SciELO (`read_scielo_jats`) com reconstrução de referências citadas (`CR`).
- Motor de download automatizado SciELO (`download_scielo_jats`) com resolução de DOI/PID/URL, retentativas em falhas de gateway e validação de integridade XML.
- Extração e normalização de idioma (`LA`) a partir do atributo `xml:lang` no parser JATS SciELO.
- Módulo de interface gráfica para teses e dissertações da BDTD no `biblioshiny` (`bdtdUI` e `bdtdServer`) com busca online direta na API VuFind, filtro por grau acadêmico, cartões métricos e injeção reativa.
- Módulo de interface gráfica dedicado para o portal Oasisbr no `biblioshiny` (`oasisbrUI` e `oasisbrServer`) com busca online na API VuFind, upload local e filtros por tipo de documento (`DT`).
- Motor de consulta e download direto via API REST VuFind/IBICT (`download_bdtd` e `download_oasisbr`).
- Motor de consulta e download para a rede latino-americana LA Referencia (`download_lareferencia`) via API REST VuFind v1.
- Motor de busca online para artigos do SciELO (`download_scielo_search`) via API pública do Crossref com filtro de prefixo DOI `10.1590`.
- Motor de busca federada unificada Latino-Americana (`omnisearch_bibliolatam`) com agregação paralela, deduplicação automática e fusão de metadados via `merge_bibliolatam`.
- Painel interativo de Omnisearch no `biblioshiny` (`omnisearchUI` e `omnisearchServer`) com carregamento direto no `values$M`.
- Filtragem temporal a nível de API (`years`) em `download_bdtd`, `download_oasisbr`, `download_lareferencia`, `download_scielo_search` e `omnisearch_bibliolatam` via Crossref e VuFind.
- Enriquecimento opcional de referências citadas (`CR`) para artigos do SciELO via download automático de JATS XML (`download_scielo_jats`) no Omnisearch.
- Botões de exportação direta em CSV e `.RData` compatível com Biblioshiny no painel do Omnisearch.
- Motor de fusão e deduplicação entre bases heterogêneas (`merge_bibliolatam`) com resolução exata por DOI e correspondência aproximada por título em português e espanhol.
- Parser de periódicos científicos do Redalyc e AmeliCA (`read_redalyc`) com suporte a formatos BibTeX, RIS e CSV, e normalização de nomes compostos hispânicos.
- Módulo de interface gráfica para o Redalyc (`redalycUI`, `redalycServer`) e painel de fusão de coleções (`bibliolatamMergeUI`, `bibliolatamMergeServer`) no `biblioshiny`.
- Módulo de interface gráfica para o `biblioshiny` (`scieloUI`, `scieloServer`, `bibliolatamInfoUI`) criando menu dedicado "Bibliolatam" com submenus para SciELO e aba de Informações ("Info & About").
- Exportador para interface gráfica `export_biblioshiny()` gerando arquivos `.RData` prontos para importação direta.
- Normalizador independente de nomes de autores (`normalize_authors`) com suporte a sufixos geracionais brasileiros e partículas.
- Licença dual (GNU GPL-3.0 para software e CC BY-NC-SA 4.0 para dados de exemplo).
- Documentação inicial, código de conduta e diretrizes de contribuição da BRAN Org.
- Templates de Pull Request e Issues para bugs e novas bases de dados.
- Workflow de CI com `R CMD check` no GitHub Actions.
