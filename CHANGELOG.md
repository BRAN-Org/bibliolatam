# Changelog

Registro de mudanças do `bibliolatam`. Formato baseado em [Keep a Changelog](https://keepachangelog.com/pt-BR/1.0.0/) e [Semantic Versioning](https://semver.org/lang/pt-BR/).

## [Unreleased]

### Refatoração e testes (`development`)
- Registro central de fontes (`R/search_registry.R`), cliente HTTP unificado (`R/http_client.R`) e backends por protocolo (`R/backend_crossref.R`, `R/backend_openalex.R`, `R/backend_vufind.R`).
- Divisão de `R/merge_bibliolatam.R` em `R/merge_normalize.R`, `R/merge_dedup.R` e `R/merge_fuse.R`, com `apply_merge_guardrails()` único, normalização canônica de `DT`, blocking por hash/ano e fusão por prioridade de fonte e completude.
- Divisão de `R/shiny_omnisearch.R` em 6 submódulos (`R/mod_omnisearch_*.R`) e de `components.css` em `sidebar.css`, `inspector.css`, `modals.css` e `components.css`.
- 7 fixtures reais de contrato em `tests/testthat/fixtures/contracts/`, testes offline/live em `tests/testthat/test-api_contracts.R` e workflow semanal `.github/workflows/api-contract-monitor.yml`.
- Limpeza de comentários internos e variáveis mortas (`codetools`), extração de 74 `style = "..."` estáticos do Omnisearch para CSS.

### Documentação
- Nova vignette `vignettes/field-mapping-and-audit.Rmd` com matriz de campos `bibliometrixDB`, travas de deduplicação, hierarquia de fusão e exemplo offline reproduzível.
- Reescrita de `README*.md`, `NEWS.md`, `CHANGELOG.md`, `CONTRIBUTING.md`, `SUPPORT.md`, `TODO.md`, `vignettes/introduction-to-bibliolatam.Rmd` e templates do `.github/` em texto técnico direto; remoção da cópia desatualizada `docs/todo.md`.
- Registro do baseline empírico do SciELO atual (`8edc506`) no `TODO.md` para nortear os testes de 2027.

## [1.1.1] - 2026-12-28

### Correções
- Issue #50: removidos fallbacks fixos `"PORTUGUESE"` / `"SPANISH"` nos conectores online; adicionados `bl_infer_language_label()` e `bl_detect_text_lang()`, pushdown `language:` no OpenAlex e filtro por idioma antes de `limit_per_source`.
- Encoding multi-OS: substituídos os usos restantes de `iconv(..., "ASCII//TRANSLIT")` e `from = ""` por `bl_strip_accents_ascii()` e validação UTF-8 estrita antes do fallback Latin-1.
- HTTP e paginação: `query_vufind_api()` e `download_scielo_search()` migrados para `bl_http_get_text()` com `HTTP 429` / `Retry-After`; OpenAlex migrado para paginação por cursor.
- Conformidade CRAN: `R (>= 4.0.0)`, `bibliolatam_last_run(copy = FALSE)` por padrão e `tempdir()` em sessões não-interativas.

### Adições
- Modal trilíngue de notas da versão e feedback (`R/release_notes.R`), aberto pelo badge de versão e exibido na aba `Sobre` junto com transparência das APIs.
- Testes em `tests/testthat/test-encoding_and_http.R`.

## [1.1.0] - 2026-12-23

### Adições
- Motor booleano `build_bibliolatam_query()` e expansão trilíngue opcional `expand_query_multilingual()` (léxico PT/ES/EN + Wikidata opcional).
- Suporte a Dialnet e TESEO via OpenAlex e parsers locais (`download_dialnet`, `read_dialnet`, `download_teseo`, `read_teseo`).
- Busca online SPELL via Crossref filtrado por ISSNs (`download_spell`, `inst/extdata/spell_issns.csv`) e melhorias no `read_spell`.
- Redesign do workbench `run_app()` com 3 painéis redimensionáveis, modos simples/avançado, sub-configurações por fonte, temas claro/escuro, sessões locais e `.rds` (`R/sessions.R`), triagem em 3 estados e diagnósticos `bibliolatam_last_run()`.
- `read_bibliolatam()`, aba de status das APIs (`settingsUI`/`settingsServer`) e exportadores `export_ris()`, `export_bibtex()` e `export_prisma_report()`.

### Correções
- Extração de `AU_UN`, `AU1_UN`, `AU_CO` e `AU1_CO` em caixa alta em `as_bibliometrix()` preservando `C1`.
- Escape LaTeX em `export_bibtex()`, correção da prévia `Query APIs` e newline final em `export_prisma_report()`.
- Guardrails anti-falso positivo no `merge_bibliolatam()` (conflito de DOI, `DT`, partes/séries, PT/ES, sobrenomes hispânicos, deduplicação intra-fonte) e otimizações de poda por comprimento e match exato.

### Testes e CI
- Matriz multi-OS (`ubuntu-latest` release/devel, `windows-latest`, `macos-latest`) e checagem `node --check` em `.github/workflows/check.yml`.

## [1.0.0] - 2026-10-20

- Primeira versão publicada no CRAN com leitores locais (`read_scielo`, `read_scielo_jats`, `read_spell`, `read_bdtd`, `read_oasisbr`, `read_redalyc`), clientes online (`download_scielo_search`, `download_scielo_jats`, `download_bdtd`, `download_oasisbr`, `download_lareferencia`, `omnisearch_bibliolatam`), `normalize_authors()`, `as_bibliometrix()`, `merge_bibliolatam()`, `export_biblioshiny()` e interface Shiny trilíngue (`run_app()`).
- Licença dual: GNU GPL-3.0 para código e CC BY-NC-SA 4.0 para amostras em `inst/extdata/`.
