# TODO - bibliolatam

## Release CRAN `1.1.1` (`main` congelada)

- [x] Código e documentação validados na `main` (`ba727e9`, `R CMD check --as-cran` sem erros, warnings ou notes).
- [x] Tarball `bibliolatam_1.1.1.tar.gz` pronto localmente.
- [ ] Rodar Win-Builder (`R-release` e `R-devel`) e subir a `1.1.1` no CRAN quando o portal reabrir em 8 de janeiro de 2027.
- [ ] Criar release/tag `v1.1.1` no GitHub e atualizar Zenodo após aceitação do CRAN.

## Concluído na `development`

- [x] Issue #50: inferência de idioma `LA` sem fallback fixo (`bl_infer_language_label()` / `bl_detect_text_lang()`), filtro antes de `limit_per_source` e pushdown `language:` no OpenAlex.
- [x] Encoding determinístico multi-OS (`bl_strip_accents_ascii()`, validação UTF-8 estrita antes de Latin-1) e proteção contra falso positivo em catalão/galego e scripts não-latinos.
- [x] Cliente HTTP unificado (`R/http_client.R`) com `HTTP 429` / `Retry-After`, migração de VuFind e Crossref/SciELO, e paginação por cursor no OpenAlex.
- [x] Registro central de fontes (`R/search_registry.R`) e backends separados (`R/backend_crossref.R`, `R/backend_openalex.R`, `R/backend_vufind.R`).
- [x] Modularização do merge (`R/merge_normalize.R`, `R/merge_dedup.R`, `R/merge_fuse.R`) com `apply_merge_guardrails()` único, `normalize_doc_type_token()`, blocking por hash/ano e fusão por prioridade de fonte.
- [x] Modularização do Omnisearch (`R/mod_omnisearch_*.R`) e divisão de `components.css` em `sidebar.css`, `inspector.css`, `modals.css` e `components.css`.
- [x] 7 fixtures reais de contrato em `tests/testthat/fixtures/contracts/`, testes offline/live em `test-api_contracts.R` (incluindo `S4306401293`) e monitor semanal `.github/workflows/api-contract-monitor.yml`.
- [x] Limpeza de comentários internos, variáveis mortas (`codetools`) e extração de `style = "..."` estáticos do Omnisearch para CSS.
- [x] Vignette `vignettes/field-mapping-and-audit.Rmd` e revisão da escrita da documentação e templates.

## Roadmap 2027 (até `v2.0.0`)

- [x] Baseline empírico do SciELO atual (`development` @ `8edc506`, 6 prefixos DOI no Crossref + probe JATS): 45 registros em 3 consultas (`"saude publica"`, `"educacion superior"`, `"open science"`), ~`3.6s`/consulta, `DI/TI/AU/SO/PY = 100%`, `VL = 80%`, `BP = 36%`, `TC > 0 = 69%`, `LA = 98%` (`82%` `ENGLISH`), `C1 = 27%`, `AB = 13%`, `DE = 0%`, `CR = 0%`. No probe JATS (`limit = 3`), 2/3 DOIs `10.1590` falharam na resolução de URL (`7.37s`). Também apareceu diferença de schema (`26` vs `30` colunas quando `AU_UN`/`AU1_UN`/`AU_CO`/`AU1_CO` só entram se `C1` não estiver vazio).
- [ ] Garantir emissão fixa das colunas `AU_UN`, `AU1_UN`, `AU_CO` e `AU1_CO` em todos os conectores (mesmo quando `C1` vier vazio) para evitar falha em `do.call(rbind, ...)`.
- [ ] Embarcar catálogo oficial de ISSNs das 17 coleções ativas da Rede SciELO (`articlemeta.scielo.org`, ~2.286 periódicos) em `inst/extdata/scielo_journals.csv` (`ar`, `bo`, `br`, `cl`, `co`, `cr`, `cu`, `ec`, `es`, `mx`, `pe`, `pt`, `py`, `sp`, `za`, `uy`, `ve`).
- [ ] Prototipar em branch separada um conector SciELO híbrido (OpenAlex `primary_location.source.issn` + fallback Crossref + resolução JATS atualizada) e rodar o mesmo benchmark de 3 consultas (`AB >= 70%`, `DE >= 50%`, `>= 12/17` coleções, JATS/CR `>= 80%`, latência `<= 6s`) antes de trocar o padrão.
- [ ] Avaliar inclusão de novas bases regionais (Biblat/CLASE, LILACS/PePSIC, Latindex).
- [ ] Testar usabilidade real com pesquisadores e ajustar identidade visual e layout dos menus antes da `v2.0.0`.
- [ ] Reduzir geração de código por IA durante 2027 e revisar manualmente os conectores guiando as correções pelas issues abertas no repositório.
