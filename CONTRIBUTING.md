# Como contribuir

## Dados e compatibilidade

- Não invente metadados ausentes na fonte original. Se o campo não existir no arquivo ou na API, deixe como `NA`.
- Todo parser ou conversor deve devolver `c("bibliometrixDB", "data.frame")` com o atributo `dbsource` preenchido e passar nos testes de integração com `bibliometrix`.

## Fluxo de Git

- `main`: reservada para releases estáveis enviadas ao CRAN. Não faça commits diretos.
- `development`: branch de integração ativa. Todo PR deve apontar para `development`.
- Branches de trabalho: crie a partir de `development` usando nomes curtos em kebab-case (`feat/...`, `fix/...`, `refactor/...`, `docs/...`).
- Commits: use Conventional Commits (`feat:`, `fix:`, `docs:`, `test:`, `refactor:`, `chore:`).
- Abra um PR por vez usando `.github/PULL_REQUEST_TEMPLATE.md` e inclua testes em `tests/testthat/` para código novo ou correções.

## Rodando localmente

```r
devtools::load_all()
devtools::document()
devtools::test()
```

Antes de abrir PR, valide com `R CMD check --as-cran --no-manual` (ou `devtools::check()`). Ao suportar um novo formato local (CSV, RIS, BibTeX, XML), coloque um arquivo de exemplo pequeno em `inst/extdata/` e cubra com teste.
