# TODO - bibliolatam

## Roadmap v1.1.1 — Hardening, Arquitetura Modular, Encoding Multi-OS & Resiliência de APIs

Planejamento baseado na auditoria pós-`v1.1.0` (merge/arquitetura, suporte multilíngue/encoding e contratos de APIs), na ordem recomendada de execução:

### Etapa 1 — Encoding Determinístico Multi-OS & Suporte Multilíngue
- [x] Promover `bl_strip_accents_ascii()` a helper interno compartilhado do pacote em `R/utils_sources.R` e substituir todas as chamadas restantes de `iconv(..., to = "ASCII//TRANSLIT")` em:
  - `R/read_bdtd.R:63`
  - `R/read_scielo.R:56`
  - `R/read_spell.R:66`
  - `R/read_dialnet.R:60`
  - `R/read_redalyc.R:251`
  - `R/read_teseo.R:119`
  - `R/query_engine.R:79`
  - `R/mod_omnisearch_inspector.R:169`
  - `R/shiny_omnisearch.R:664`
  (evita `NA` e apóstrofos do `libiconv` no macOS ao mapear cabeçalhos acentuados e termos de busca).
- [x] Eliminar todo `iconv(..., from = "")` (dependente do locale do sistema em Windows não-UTF-8), trocando por `enc2utf8()` e `from = "UTF-8"` explícito.
- [x] Endurecer a detecção de encoding na leitura de arquivos antes do fallback para `latin1`: validar UTF-8 (`validUTF8()` / checagem estrita de bytes via `bl_is_valid_utf8_file()` / `bl_read_lines_utf8()` / `bl_read_csv_utf8()`) antes de cair para `latin1`, prevenindo corrupção silenciosa em catalão, galego, quéchua e outros idiomas multibyte.
- [x] Refinar a heurística lexical `PT/ES` (`detect_pt_es_lang()`) para evitar falsos positivos em títulos em catalão e galego.
- [x] Preservar tokens de alfabetos não-latinos (grego, cirílico, etc.) na normalização de títulos para que registros distintos não colapsem em strings vazias.
- [x] Corrigir vazamento de idioma `PT -> ES` (Issue `#50`): remover fallbacks hardcoded `"PORTUGUESE"` / `"SPANISH"` nos 3 conectores online (`parse_crossref_scielo_items`, `parse_vufind_records`, `parse_openalex_works`), inferir `LA` via `bl_infer_language_label()` (priorizando idioma do título em registros bilíngues do VuFind) e filtrar `languages` por fonte antes do corte `limit_per_source`.

### Etapa 2 — Unificação do Cliente HTTP (`VuFind`), Rate-Limit (`HTTP 429`) & Paginação por Cursor (`OpenAlex`)
- [x] Refatorar `query_vufind_api()` (`R/download_vufind.R`, base de `download_bdtd()`, `download_oasisbr()` e `download_lareferencia()`) e `download_scielo_search()` para usar `bl_http_get_text()` em vez de `url()` direto sem retry, herdando timeout unificado, retries com backoff exponencial e `bl_user_agent()`.
- [x] Adicionar tratamento de `HTTP 429 Too Many Requests` e leitura do cabeçalho `Retry-After` em `bl_http_get_text()` (`R/utils_sources.R`).
- [x] Migrar os conectores OpenAlex (`download_dialnet()` e `download_teseo()`) de paginação por `page` (cap de 10.000 resultados no OpenAlex) para paginação por cursor (`cursor=*` -> `meta$next_cursor`) e adicionar pushdown nativo `language:`.

### Etapa 3 — Extração Única de Guardrails no Merge & Normalização Canônica de `DT`
- [x] Extrair helper único `apply_merge_guardrails(i, cand_indices, ctx1, ctx2)` (`R/merge_dedup.R`) para unificar as regras de conflito de DOI, incompatibilidade de `DT`, janela de ano (`PY`), partes/volumes/séries e colisão `PT <-> ES`, eliminando os blocos duplicados entre os estágios de título e estrutural.
- [x] Normalizar canonicamente `DT` na entrada antes dos guardrails (`normalize_doc_type_token()` em `R/merge_normalize.R`: `"Tese"`, `"doctoralThesis"`, `"Dissertação"`, `"article"`, `"journal-article"`, etc. -> `"THESIS"`, `"DISSERTATION"`, `"ARTICLE"`).

### Etapa 4 — Modularização de Arquivos Grandes & Blocking Sub-Quadrático
- [x] Dividir `R/merge_bibliolatam.R` (1.300 -> ~200 linhas) em:
  - `R/merge_normalize.R` (normalização de DOI, título, autor, `DT`, bucket por ano e índice invertido)
  - `R/merge_dedup.R` (`apply_merge_guardrails`, lookup `O(1)` por hash e `resolve_duplicate_pairs`)
  - `R/merge_fuse.R` (fusão de metadados com prioridade por fonte e regeneração de `SR`)
- [x] Modularizar `R/shiny_omnisearch.R` (2.617 -> 762 linhas) em 6 submódulos server (`R/mod_omnisearch_sessions.R`, `query.R`, `insights.R`, `screening.R`, `table.R`, `exports.R`) e dividir `components.css` (2.612 -> 627 linhas) em `sidebar.css`, `inspector.css`, `modals.css` e `components.css`.
- [x] Implementar *blocking* pré-loop por hash (DOI e `(VL, BP)`), bucket de ano `+- 1` e índice invertido de tokens para corpora grandes.

### Etapa 5 — Fusão de Metadados com Prioridade por Fonte e Completude
- [x] Substituir a fusão ingênua em `R/merge_fuse.R` por fusão guiada por prioridade de fonte (`scielo > spell > redalyc > dialnet > teseo > bdtd > lareferencia > oasisbr`) e completude de metadados (`AB`, `C1`, `RP`, `TC`, `TI`, `SO`, `VL`, `IS`, `BP`, `EP`, união case-insensitive de `CR`/`DE`/`ID`).

### Etapa 6 — Testes de Contrato Offline, Monitor Semanal de APIs na CI & Check Pré-CRAN `1.1.1`
- [x] Limpar artefatos locais antigos fora de versão (`bibliolatam_0.1.0.9000.tar.gz`, `bibliolatam.Rcheck/` e `..Rcheck/`).
- [x] Criar testes de contrato offline por API com fixtures reais gravadas (`tests/testthat/fixtures/contracts/*.json` e `tests/testthat/test-api_contracts.R`) para Crossref/SciELO, Crossref/SPELL, OpenAlex/Dialnet (`S4306401293`), OpenAlex/TESEO e VuFind BDTD/Oasisbr/LA Referencia.
- [x] Adicionar validação explícita de existência e cobertura do Source ID do OpenAlex (`S4306401293` para Dialnet) no modo live de `test-api_contracts.R`.
- [x] Adicionar workflow agendado semanal (`.github/workflows/api-contract-monitor.yml`) que chama cada API ao vivo e abre/comenta issue automática no GitHub caso o schema mude.
- [x] Executar `R CMD check --as-cran` limpo para `1.1.1` na `main` (`0 ERRORS | 0 WARNINGS | 0 NOTES`, tarball `bibliolatam_1.1.1.tar.gz` pronto).
- [ ] Rodar pré-voo no Win-Builder (`R-release` e `R-devel`) e submeter atualização `1.1.1` no CRAN quando o portal reabrir em 8 de janeiro de 2027.

## Parsers & Data Adapters
- [x] SPELL / ANPAD parser (`read_spell`) and Crossref ISSN search client (`download_spell`)
- [x] SciELO tabular CSV parser (`read_scielo`)
- [x] SciELO NLM/JATS XML parser (`read_scielo_jats`) with Cited References (`CR`) extraction
- [x] Direct automated XML retrieval helper (`download_scielo_jats`): download raw XMLs from official SciELO endpoints by vector of DOIs or PID article identifiers
- [x] BDTD / Oasisbr tabular and OAI-PMH thesis/dissertation parser (`read_bdtd` / `read_oasisbr`)
- [x] Redalyc / AmeliCA metadata parser (`read_redalyc`)
- [x] LA Referencia regional aggregator parser and API client (`download_lareferencia`)
- [x] Dialnet OpenAlex connector and offline parser (`download_dialnet` / `read_dialnet`)
- [x] TESEO OpenAlex connector and offline parser (`download_teseo` / `read_teseo`)
- [x] Unified multi-file auto-detecting reader (`read_bibliolatam`)
- [x] SciELO Crossref search client (`download_scielo_search`)
- [x] Federated Latin American Omnisearch engine (`omnisearch_bibliolatam`)
- [x] Cross-database deduplication & metadata fusion engine (`merge_bibliolatam`)

## Core Features & Workflow Integrations
- [x] Canonical `as_bibliometrix()` converter enforcing `bibliometrixDB` class contract
- [x] Standalone Brazilian/Hispanic author normalizer (`normalize_authors`) with generational suffixes and particles
- [x] Vectorized support for `normalize_authors()` (accepts character vectors directly)
- [x] Web GUI exporter (`export_biblioshiny`) creating loadable `.RData` objects
- [x] Biblioshiny UI/Server modules (`scieloUI`, `bdtdUI`, `oasisbrUI`, `redalycUI`, `bibliolatamMergeUI`, `omnisearchUI`)
- [x] Standalone interactive Shiny application launcher (`run_app()`)

## CRAN Submission Readiness
- [x] Standardize `DESCRIPTION` (`Imports` for `jsonlite`/`utils`/`tools`, compliant Description text)
- [x] Harmonize versioning across code, docs, and dynamic HTTP User-Agents (`utils::packageVersion("bibliolatam")`, `1.1.0+`)
- [x] Update maintainer details (`Gabriel Gama <gabrielngama@gmail.com>`), ORCID (`0009-0000-3113-9820`), and institutional contribution (`BRAN Org` as `ctb`) across `DESCRIPTION`, `CITATION`, `CITATION.cff`, and `.zenodo.json`
- [x] Archive package on Zenodo and register permanent DOI (`10.5281/zenodo.23623700`)
- [x] Add executable `@examples` to all 28 exported functions in Roxygen documentation
- [x] Add `@return` / `\value` documentation for all Shiny server modules
- [x] Sanitize non-ASCII / corrupted mojibake characters in R comments and roxygen tags
- [x] Make Shiny server modules resilient to standalone mode (`values = NULL` fallback)
- [x] Create `cran-comments.md` documenting testing environments and check results
- [x] Create introductory package vignette (`vignettes/introduction-to-bibliolatam.Rmd`)
- [x] Publish initial CRAN release (`1.0.0`)

## Developer Tooling & Agent Guidelines
- [x] Maintain local `AGENTS.md` (unversioned via `.gitignore` and `.Rbuildignore`, never distributed in the repository or CRAN tarball)

## Internationalization (i18n) & Multilingual Documentation
- [x] Dedicated trilingual engine (`R/i18n.R`) supporting English (`en`), Portuguese (`pt`), and Spanish (`es`)
- [x] Dynamic in-app language switcher in `run_app()` header preserving form inputs
- [x] Full Spanish documentation (`README.es.md`) and trilingual navigation badges across all README files
- [x] Unit test coverage for translations and localized UI components (`test-i18n.R`)

## Post-CRAN Roadmap (v1.1.0)
- [x] **Passo 1 (Anti-Falso Positivo)**: Guardrails determinísticos no `merge_bibliolatam`:
  - Detecção e bloqueio de discrepância entre séries e numerais ordinais (`Parte I` vs `Parte II`, `Parte 1` vs `Parte 2`).
  - Bloqueio por sobreposição de sobrenomes de autores com tolerância fonética a grafias comuns (ex.: `Sousa` vs `Souza`).
  - Elevação automática de threshold para 0.95 quando registros não possuem autor declarado.
- [x] **Passo 2 (Testes Adversariais Massivos e Benchmark Empírico)**:
  - Bateria de testes adversariais em `test-adversarial_merge_benchmark.R` com sequências de 4 partes, inversão de autores e sufixos ordinais.
  - Benchmark de matriz de confusão automatizado com 50 duplicatas reais versus 50 armadilhas adversariais atingindo FPR = 0,0% e Recall = 100%.
  - Expansão de abreviações de séries (`vol` -> `volume`, `pt` -> `parte`, `sec` -> `secao`) em `normalize_title_str()`.
- [x] **Passo 3 (Otimização Assintótica para Grandes Coleções em `merge_bibliolatam`)**:
  - Filtro matemático de extensão de string (*Length Bound Filter*, $O(1)$) baseado na desigualdade triangular de Levenshtein ($\lceil |t_1| \theta \rceil \le |t_2| \le \lfloor |t_1| / \theta \rfloor$), podando de 80% a 90% dos candidatos em nanossegundos.
  - Atalho de igualdade exata pré-Levenshtein (*Exact Match Fast-Path*, $O(1)$) com priorização de autores compatíveis, proporcionando speedup de mais de 200x para títulos idênticos.
  - Bloqueio por palavras de conteúdo significativas (*Significant Content Word Canopy*) para coleções densas de candidatos (> 15).
- [x] **Passo 4 (Polimento da Aplicação Shiny `run_app()` & Módulos UI/Server)**:
  - [x] **Corrigir botão de recolher painel no Omnisearch (`R/shiny_omnisearch.R`)**: Substituído `shiny::removeUI(selector = "#omnisearchContent", immediate = TRUE)` por animação reversível via jQuery `slideToggle(300)` com `data-i18n-title="btn_collapse"` e 61 testes unitários em `test-shiny_omnisearch.R`.
  - [x] **Completar cobertura trilíngue (i18n) nos rótulos internos das abas secundárias (`R/shiny_bdtd.R`, `R/shiny_oasisbr.R`, `R/shiny_redalyc.R`, `R/shiny_merge.R`)**: Mapear banners informativos, títulos dos cartões KPI (`TOTAL WORKS`, `TIMESPAN`, etc.), opções de filtro (`radioButtons`/`selectInput`) e botões de exportação com `bl_i18n()` e atributos `data-i18n` em `R/i18n.R`.
  - [x] **Adicionar busca online por palavra-chave na aba dedicada SciELO (`scieloUI` / `scieloServer` em `R/shiny_scielo.R`)**: Integrar `download_scielo_search()` na aba SciELO (além da busca atual por lista de DOIs/PIDs via `download_scielo_jats()`), permitindo busca textual direta com filtro de ano e enriquecimento opcional de referências citadas (`CR`).
  - [x] **Expor upload explícito para arquivos SPELL / ANPAD (`read_spell`) na interface gráfica (`run_app()`)**: Adicionar aba dedicada (`spellUI` / `spellServer` em `R/shiny_spell.R`) para exportações CSV/TSV do SPELL com pré-visualização, cartões KPI de resumo e exportação.
  - [x] **Redesign do menu lateral único, construtor booleano dinâmico e sessões locais (`R/sessions.R`, `R/shiny_omnisearch.R`, `R/app_bibliolatam.R`)**: Removidas as 3 sub-abas internas (`Consulta | Fontes | Limpeza`) e o botão redundante `#omnisearchTogglePanel`; adicionados presets rápidos de escopo (`Tudo | Só Artigos | Teses & Diss.`), pills clicáveis para as 7 fontes com engrenagem de sub-configuração, construtor booleano multi-linha (`+ Bloco AND`, `+ Sinônimos OR`, `+ Excluir NOT`, prévia da fórmula ao vivo e modo `String livre`), acordeões para `Filtros & Qualidade` e `Arquivos Locais`, histórico automático local de sessões/triagem PRISMA (`tools::R_user_dir`) e exportação/importação portátil de projeto `.rds`.
- [ ] **Passo 5 (Expansão da Cobertura Ibero-Americana 100% — Superação das Limitações 1, 2 e 3)**:
  - [x] **Limitação 1 — Busca Online Multi-País no SciELO (`download_scielo_search.R`)**:
    - Expandir o filtro `filter=prefix:...` na API do Crossref (atualmente restrito ao prefixo `10.1590` do SciELO Brasil) para incluir os prefixos DOI das demais coleções nacionais da Rede SciELO:
      - SciELO Brasil / Saúde Pública: `10.1590`
      - SciELO Chile (ANID): `10.4067`
      - SciELO Espanha (ISCIII): `10.4321`
      - SciELO Costa Rica (UCR): `10.15517`
      - SciELO Peru: `10.17843`
      - SciELO Uruguai: `10.26461`
    - Adicionar parâmetro opcional `collections` / `prefixes` em `download_scielo_search()` para permitir buscar em toda a rede SciELO ibero-americana simultaneamente ou filtrar por país específico.
  - [x] **Limitação 2 — Busca Online SPELL (`download_spell`) e Hardening do `read_spell`**:
    - `download_spell()` consulta a API REST do Crossref filtrada pelo catálogo curado de ISSNs de periódicos indexados no SPELL (`inst/extdata/spell_issns.csv`).
    - `read_spell()` atualizado para multi-arquivo, UTF-8 BOM, `.ris`/`.bib`/`.csv`/`.tsv`, separação `BP`/`EP` e campos `SN`/`LA`/`C1`/`DT`.
  - [x] **Limitação 3 — Fontes Dialnet e TESEO (`download_dialnet`, `read_dialnet`, `download_teseo`, `read_teseo`)**:
    - **Dialnet**: Conector online via OpenAlex (`S4306401293`) + parser offline RIS/BibTeX/CSV.
    - **TESEO**: Conector online para teses doutorais espanholas via OpenAlex + parser offline CSV/HTML/RIS/BibTeX mapeando `Director` -> `RP` e `DT = "THESIS"`.
    - [ ] **Biblat/CLASE, LILACS/PePSIC e Latindex**: Pendente para próximas iterações.
- [x] **Passo 6 (Workbench Cientométrico Unificado, Sub-Configurações por Base & Diagnóstico de Execução `bibliolatam_last_run()`)**:
  - [x] Workbench 3-painéis com divisores arrastáveis, `Modo Foco`, escala `A- / A / A+` (`80%`–`140%`), tema claro/escuro, topbar focada no `Omnisearch`, estado inicial limpo e abertura automática da `Ficha Bibliográfica` após a coleta.
  - [x] Sub-configurações dinâmicas por base marcada na aba `Fontes` (SciELO coleções + JATS CR, SPELL áreas/ISSNs, BDTD grau Mestrado/Doutorado, Dialnet/TESEO Acesso Aberto + tipologia).
  - [x] `settingsUI()` / `settingsServer()` com timeout, e-mail Crossref Polite Pool, chave opcional OpenAlex, ping de status das APIs e diagnóstico do ambiente.
  - [x] `importHubUI()` / `importHubServer()` com `read_bibliolatam()` multi-arquivo auto-detectável.
  - [x] Triagem PRISMA pré-download (3 estados `[I]`/`[M]`/`[E]`, exclusão em lote, desfazer, lixeira, `Ficha Bibliográfica` completa + modal expandido, auditoria de quase-duplicatas, tesauro VOSviewer, exportação CSV/RData/RIS/BibTeX/PRISMA + gerador de código R).
  - [x] Barra de progresso em tempo real por base/página (`progress_callback`) e comando de terminal `bibliolatam::bibliolatam_last_run()` (+ modal `Log / Issue`) com gravação incremental em disco e cópia automática para issue no GitHub.
- [x] **Passo 7 (Busca Multilíngue Automática / Cross-Lingual Query Expansion PT <-> ES <-> EN + Exclusão `NOT`)**:
  - [x] `expand_query_multilingual()` (léxico científico trilíngue + Wikidata API opcional) e `build_bibliolatam_query()` com sinônimos (`OR`), exclusão de temas (`NOT` determinístico pós-coleta) e escopo de campo.
- [x] **Passo 8 (Auditoria Científica: Blindagem Anti-Falso Positivo Residual, Normalização Hispânica & Transparência Metodológica)**:
  - [x] **Achado #1 — Conflito explícito de DOIs distintos no Passo 2 (`R/merge_bibliolatam.R`)**: Bloquear o matching aproximado por título sempre que **ambos** os registros possuírem DOI válido não-vazio e `dois1[i] != dois2[c_idx]` (evitando fundir artigo + errata/comentário ou tese com DOI institucional + artigo publicado derivado com DOI de periódico).
  - [x] **Achado #2 — Transparência metodológica para imputação `TC = 0` e espelhamento `ID <- DE` (`R/as_bibliometrix.R`)**: Documentar explicitamente em `vignettes/introduction-to-bibliolatam.Rmd`, na aba *About* (`R/shiny_info.R`) e na seção de Metodologia do artigo que `df$TC[is.na(df$TC)] <- 0` é convenção técnica de compatibilidade com `bibliometrix` (em bases sem índice de citações como BDTD, Oasisbr, LA Referencia e SPELL significa *"citação não indexada nesta fonte"*, e não *"zero citações reais"*) e que `df$ID <- df$DE` espelha *Author Keywords* em *Keywords Plus* quando ausente.
  - [x] **Achado #3 — Fusão Tese/Dissertação vs. Artigo homônimo (`DT`) & Deduplicação intra-fonte (`R/merge_bibliolatam.R`, `R/omnisearch_bibliolatam.R`)**:
    - Adicionar guardrail (padrão ou configurável) de compatibilidade de Tipo Documental (`DT`) para não fundir automaticamente `THESIS`/`DISSERTATION` com `ARTICLE` homônimos quando ambos estiverem declarados e sem DOI em comum (mesmo com `|PY1 - PY2| <= 1`).
    - Implementar deduplicação intra-fonte antes do `Reduce(merge_bibliolatam, results_list)` em `omnisearch_bibliolatam()` para eliminar registros já duplicados dentro de uma mesma fonte (comum em Oasisbr e LA Referencia quando um trabalho está espelhado em múltiplos repositórios universitários).
  - [x] **Achado #4 — Sobrenomes compostos hispânicos sem vírgula (`R/normalize_authors.R`)**: Aprimorar a heurística para nomes retornados sem vírgula pelas APIs (ex.: `"Gabriel García Márquez"` atualmente vira `"MÁRQUEZ GG"` em vez de preservar o sobrenome composto como em `"García Márquez, Gabriel"` -> `"GARCÍA MÁRQUEZ G"`), evitando fragmentação de autores hispano-americanos entre bases heterogêneas.
  - [x] **Testes adversariais de regressão (`test-merge_bibliolatam.R`, `test-adversarial_merge_benchmark.R`, `test-author_normalization.R`)**: Cobrir pares com DOIs divergentes + título idêntico, tese vs. artigo homônimo, duplicatas intra-fonte e variações com/sem vírgula de sobrenomes compostos hispânicos.
- [x] **Passo 9 (Auditoria de Inclusividade Multilíngue & Otimização de Estágios em `merge_bibliolatam`)**:
  - [x] **Reordenação dos filtros $O(1)$ antes do loop onomástico (`R/merge_bibliolatam.R`)**: Antecipar o *Length-Bound Filter* vetorizado, o *Exact Match Fast-Path* e o *Content Word Canopy* para antes da verificação `surnames_compatible()` (`utils::adist`), reduzindo o tempo em lotes densos sem DOI em ~28,5x com equivalência exata de resultados.
  - [x] **Marcadores de séries acadêmicas em espanhol seguidos de subtítulo (`R/merge_bibliolatam.R`)**: Expandir a regex de `extract_part_token()` (antes restrita a PT/EN `parte|part|volume|vol|secao|section|fase|phase|ensaio`) para reconhecer `volumen`, `seccion`, `tomo`, `entrega` e `capitulo` mesmo quando seguidos de subtítulo (`", Volumen I: analisis regional"` vs `", Volumen II: analisis regional"`).
  - [x] **Prefixos onomásticos não-distintivos hispânicos e sufixos isolados (`R/merge_bibliolatam.R`)**: Filtrar `san`, `santa`, `santo`, `sao`, `van`, `von` e sufixos agnáticos mal formatados em `extract_author_surnames()`, impedindo falso match pelo sub-token de 3 letras `"SAN"` entre autores disjuntos (ex.: `SAN MARTÍN J` vs `SAN ROMÁN F`, `SANTA CRUZ R` vs `SANTA MARÍA T`).
  - [x] **Títulos bilíngues concatenados no OAI-PMH sem DOI (`R/merge_bibliolatam.R`)**: Tratar registros de repositórios DSpace/VuFind (ex.: Oasisbr, RCAAP, LA Referencia) que concatenam dois idiomas no mesmo campo `TI` (`"Título em Português / English Title"` ou `"Título = English Title"`), evitando que o dobro de comprimento ($L_2 \approx 2L_1$) cause descarte imediato no *Length-Bound Filter* quando não há DOI.
  - [x] **Colisão translinguística de cognatos próximos `PT <-> ES` em artigos distintos (`R/merge_bibliolatam.R`)**: Adicionar guardrail morfológico de idioma (`LA` / marcadores exclusivos `ção/ções/nh/lh` vs `ción/ciones/ñ/del/los`) para impedir fusão sem DOI entre dois artigos distintos (um em português e outro em espanhol sobre tema cognato com $>90\%$ de similaridade lexical) publicados por autores distintos com sobrenomes ibéricos irmãos (`RODRIGUES` vs `RODRÍGUEZ`, `GOMES` vs `GÓMEZ`, `SILVA` vs `SILVA`).
- [ ] OpenAlex Latin American harvester backend
- [ ] Canopy clustering e string distance heuristics para desambiguação avançada de autores
- [ ] Automated co-citation and bibliographic coupling graph export for Gephi / Pajek

## Roadmap 2027 (Caminho ate v2.0.0) — Motores de Busca, SciELO Rede Completa & Usabilidade

- [x] Executar benchmark empírico de baseline do conector SciELO atual (`development` @ `8edc506`, 6 prefixos DOI no Crossref + JATS opcional): `n = 45` obras (`"saude publica"`, `"educacion superior"`, `"open science"`), latência ~`3.6s`/consulta, completude `DI/TI/AU/SO/PY = 100%`, `VL = 80%`, `BP = 36%`, `TC > 0 = 69%`, `LA = 98%` (`82%` `ENGLISH`), `C1 = 27%`, `AB = 13%`, `DE = 0%`, `CR = 0%`. No probe JATS (`limit = 3`), 2/3 DOIs `10.1590` falharam na resolução de URL (`7.37s`, `CR = 0%`). Também detectada inconsistência de schema entre consultas (`26` vs `30` colunas quando `AU_UN`/`AU1_UN`/`AU_CO`/`AU1_CO` são criadas apenas se `C1` não estiver vazio).
- [ ] Garantir emissão consistente das colunas `AU_UN`, `AU1_UN`, `AU_CO` e `AU1_CO` (mesmo quando `C1` vier vazio) em todos os conectores para evitar erro em `do.call(rbind, ...)`.
- [ ] Extrair e embarcar o catálogo oficial de ISSNs das 17 coleções certificadas/ativas da Rede SciELO (`articlemeta.scielo.org`, ~2.286 periódicos) em `inst/extdata/scielo_journals.csv` cobrindo `ar`, `bo`, `br`, `cl`, `co`, `cr`, `cu`, `ec`, `es`, `mx`, `pe`, `pt`, `py`, `sp`, `za`, `uy`, `ve`.
- [ ] Prototipar em branch isolada um conector SciELO híbrido (OpenAlex `primary_location.source.issn` + fallback Crossref + enriquecimento JATS atualizado) e reexecutar o mesmo benchmark de 3 consultas comparando com o baseline (`AB >= 70%`, `DE >= 50%`, `>= 12/17` coleções, JATS/CR `>= 80%`, latência `<= 6s`) antes de substituir o motor padrão.
- [ ] Avaliar inclusão de novas bases regionais de consulta (Biblat/CLASE, LILACS/PePSIC, Latindex).
- [ ] Rodar testes reais de usabilidade e refinar a identidade visual e o layout dos menus rumo à `v2.0.0`.
- [ ] Revisão manual progressiva e redução do uso de geração de código por IA durante 2027, consolidando consistência e cobertura dos motores com base nas Issues abertas pelos pesquisadores.
