> [!WARNING]
> **O bibliolatam está em desenvolvimento ativo** e ainda não está perfeito — a usabilidade do app vai melhorar bastante e novas funcionalidades estão a caminho. Deixe uma **Star** ⭐ e ative o **Watch** 👀 no repositório para ser avisado quando sair uma nova release.

<div align="center">

<img src="docs/assets/bibliolatam-logo-animated.svg" alt="bibliolatam" width="136" height="136" />

<h1>bibliolatam</h1>

<p>
  <strong>💎 Busca multibase em indexadores de acesso aberto diamante da América Latina e Península Ibérica, feito em R<br />
  Consulte, deduplice e trie SciELO, SPELL, BDTD, Oasisbr, LA Referencia, Dialnet, TESEO e Redalyc em <code>bibliometrixDB</code></strong>
</p>

<p>
  <a href="https://CRAN.R-project.org/package=bibliolatam"><img src="https://www.r-pkg.org/badges/version/bibliolatam" alt="CRAN status" /></a>
  <a href="https://CRAN.R-project.org/package=bibliolatam"><img src="https://cranlogs.r-pkg.org/badges/grand-total/bibliolatam" alt="CRAN downloads" /></a>
  <a href="https://doi.org/10.5281/zenodo.23623700"><img src="https://zenodo.org/badge/DOI/10.5281/zenodo.23623700.svg" alt="DOI" /></a>
  <img src="https://img.shields.io/badge/R-%3E%3D%204.0.0-276DC3" alt="R >= 4.0.0" />
  <a href="#licença"><img src="https://img.shields.io/badge/license-GPLv3-blue" alt="License: GPL v3" /></a>
</p>

<p>
  <a href="README.md"><img src="https://img.shields.io/badge/English-808080?style=flat" alt="English" /></a>
  <a href="README.pt-BR.md"><img src="https://img.shields.io/badge/Portugu%C3%AAs-007ec6?style=flat" alt="Português" /></a>
  <a href="README.es.md"><img src="https://img.shields.io/badge/Espa%C3%B1ol-808080?style=flat" alt="Español" /></a>
</p>

</div>

O `bibliolatam` normaliza nomes de autores brasileiros e hispânicos, remove duplicatas entre bases e devolve data frames `bibliometrixDB` nas tags padrão da Web of Science. Ele funciona sozinho no R ou via interface Shiny própria (`run_app()`, sem depender do `bibliometrix`). Quando o [`bibliometrix`](https://github.com/massimoaria/bibliometrix) está instalado, os dados entram direto em `biblioAnalysis()`, `biblioNetwork()` e no `biblioshiny`, complementando os parsers nativos voltados a bases globais (ver [issue #689 do bibliometrix](https://github.com/massimoaria/bibliometrix/issues/689)).

## Instalação

Pelo CRAN:

```r
install.packages("bibliolatam")
```

Versão de desenvolvimento no GitHub:

```r
# remotes
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("BRAN-Org/bibliolatam")

# ou pak
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pkg_install("BRAN-Org/bibliolatam")
```

Requisitos: `R (>= 4.0.0)` com `jsonlite`, `utils` e `tools`. Para abrir a interface gráfica (`run_app()`), instale `shiny`. O pacote `bibliometrix (>= 4.0.0)` é opcional e só é necessário para métricas bibliométricas e gráficos de rede.

## Fontes suportadas

| Fonte | Escopo | Arquivos locais | Busca online | Backend e observações |
|:---|:---|:---|:---|:---|
| SciELO | América Latina, Caribe, Península Ibérica | `read_scielo()`, `read_scielo_jats()` | `download_scielo_search()`, `download_scielo_jats()` | Crossref em 6 prefixos DOI (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`); referências citadas (`CR`) vêm do XML JATS |
| SPELL (ANPAD) | Brasil (Administração, Contabilidade, Turismo) | `read_spell()` | `download_spell()` | Crossref filtrado pelos ISSNs do catálogo SPELL (`inst/extdata/spell_issns.csv`), além de CSV/RIS/BibTeX locais |
| Dialnet | Ibero-América | `read_dialnet()` | `download_dialnet()` | Fonte `S4306401293` no OpenAlex (paginação por cursor) + RIS/BibTeX/CSV locais |
| BDTD | Brasil (teses e dissertações) | `read_bdtd()` | `download_bdtd()` | API VuFind do IBICT + CSV/TSV; mapeia orientadores em `RP` e filtra por grau |
| TESEO | Espanha (teses de doutorado) | `read_teseo()` | `download_teseo()` | Teses espanholas via OpenAlex + CSV/HTML/RIS/BibTeX locais (`RP` orientador) |
| Oasisbr | Brasil (acesso aberto multidisciplinar) | `read_oasisbr()` | `download_oasisbr()` | API VuFind do IBICT + CSV/TSV |
| LA Referencia | 12 países (AR, BR, CL, CO, CR, EC, ES, MX, PA, PE, SV, UY) | — | `download_lareferencia()` | API REST VuFind v1 cobrindo redes nacionais de repositórios |
| Redalyc / AmeliCA | Ibero-América | `read_redalyc()` | — | Exportações locais em BibTeX, RIS e CSV |

A função `omnisearch_bibliolatam()` consulta as 7 bases online em conjunto, aceita filtros booleanos com expansão opcional em PT/ES/EN e deduplica os registros via `merge_bibliolatam()`.

## Uso

### Aplicação interativa

O `run_app()` abre a interface Shiny no navegador (em português, inglês ou espanhol):

```r
library(bibliolatam)

run_app()
# Ou definindo porta e idioma inicial ("en", "pt", "es")
run_app(port = 7860, default_lang = "pt")
```

O que já vem no app:
- Tela única de Omnisearch com modos simples e avançado, blocos booleanos (`AND`, `OR`, `NOT`), expansão opcional PT/ES/EN e ajustes específicos por base marcada.
- Triagem em 3 estados (`Incluir`, `Dúvida`, `Excluir`), inspetor lateral, salvamento automático da sessão (`tools::R_user_dir()`) e arquivos de projeto `.rds`.
- Importação em lote de arquivos locais via `read_bibliolatam()` e aba para checar o status das APIs.
- Exportação em CSV, `.RData` (`bibliometrix`), RIS, BibTeX, tesauro VOSviewer e relatório PRISMA-S em JSON.
- Tema claro/escuro, ajuste de escala (`A-` / `A` / `A+`) e badge de versão com notas de atualização e links para feedback.

### Scripts R (sem `bibliometrix`)

```r
library(bibliolatam)

df <- omnisearch_bibliolatam(
  query = "inteligencia artificial saude",
  sources = c("scielo", "bdtd", "oasisbr", "lareferencia"),
  limit_per_source = 50,
  years = c(2020, 2024),
  deduplicate = TRUE,
  progress = TRUE
)

table(df$DB)
write.csv(df, "pesquisa_saude_latam.csv", row.names = FALSE)

# Ler arquivos locais de fontes mistas em uma tabela só
local_df <- read_bibliolatam(c("scielo_export.csv", "redalyc_export.bib"))
```

### Com `bibliometrix` e `biblioshiny`

Toda tabela retornada pelo `bibliolatam` recebe a classe `bibliometrixDB`:

```r
library(bibliolatam)
library(bibliometrix)

scielo_corpus <- download_scielo_search(
  query = "vacina dengue",
  limit = 40,
  years = c(2018, 2024),
  enrich_references = TRUE
)

analise <- biblioAnalysis(scielo_corpus)
summary(analise, k = 10)

rede_cocitacao <- biblioNetwork(
  scielo_corpus,
  analysis = "co-citation",
  network = "references",
  sep = ";"
)
networkPlot(rede_cocitacao, n = 30, type = "fruchterman", size = TRUE)
```

Para abrir no `biblioshiny`, exporte com `export_biblioshiny(df, "meu_corpus.RData")` e carregue em *Data -> Load bibliometrix RData*. Com o pacote instalado, os módulos Shiny (`scieloUI`, `bdtdUI`, `omnisearchUI`) também podem enviar a base direto para `values$M`.

## Convenções de metadados e limitações

Os data frames usam as tags padrão da Web of Science (`TI`, `AU`, `SO`, `PY`, `DI`, `AB`, `DE`, `ID`, `C1`, `RP`, `CR`, `TC`, `LA`, `DT`, `DB`, `SR`, `SR_FULL`, `JI`, `J9`). Campos ausentes na base de origem ficam como `NA`, salvo as exceções abaixo:

- `CR` (referências citadas): reconstruído do `<ref-list>` no XML JATS do SciELO (`read_scielo_jats()` ou `download_scielo_search(enrich_references = TRUE)`) e a partir dos IDs de obra do OpenAlex no Dialnet/TESEO. VuFind (BDTD, Oasisbr, LA Referencia), SPELL e CSV do Redalyc não fornecem listas estruturadas de referências.
- `TC` (citações recebidas): preenchido quando a API de origem informa contagem (`cited_by_count` do OpenAlex em Dialnet/TESEO; `is-referenced-by-count` do Crossref em SciELO/SPELL). Nas bases sem índice de citações (BDTD, Oasisbr, LA Referencia e exportações locais), `TC` recebe `0` para não quebrar rotinas do `bibliometrix` que rejeitam `NA`. Esse `0` indica não indexado na fonte, não zero citações reais.
- `ID` (Keywords Plus): espelha as palavras-chave do autor (`DE`) quando a base não tem Keywords Plus, para que as análises conceituais do `bibliometrix` funcionem direto.

A matriz completa de campos por fonte, as travas de deduplicação e a ordem de prioridade na fusão estão documentadas em:

```r
vignette("field-mapping-and-audit", package = "bibliolatam")
```

## Problemas e feedback

A tela do Omnisearch, os filtros iniciais e os conectores seguem em ajuste contínuo. Se algo quebrar, vier no idioma errado ou ficar confuso na interface, abra uma issue em [BRAN-Org/bibliolatam/issues](https://github.com/BRAN-Org/bibliolatam/issues) ou escreva para `gabrielngama@gmail.com`. Em falhas de busca, anexe a saída de:

```r
bibliolatam::bibliolatam_last_run(copy = TRUE)
```

## Licença

O código-fonte usa GNU GPL-3.0. As amostras de teste em `inst/extdata/` seguem [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/) para uso em testes e validação.

## Como citar

```bibtex
@manual{bibliolatam2026,
  title  = {bibliolatam: Latin American Bibliographic Data Parsers for 'bibliometrix'},
  author = {Gama, Gabriel and {BRAN Org}},
  year   = {2026},
  note   = {R package version 1.1.1},
  url    = {https://github.com/BRAN-Org/bibliolatam},
  doi    = {10.5281/zenodo.23623700}
}
```
