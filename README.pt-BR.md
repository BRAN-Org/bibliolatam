# bibliolatam: Adaptadores de Dados Bibliográficos Latino-Americanos para o 'bibliometrix'

<p align="left">
  <a href="https://github.com/BRAN-Org/bibliolatam/blob/main/README.md"><img src="https://raw.githubusercontent.com/BRAN-Org/bibliolatam/main/docs/assets/badge-english.svg" alt="English Version" height="28" /></a>
  <a href="https://github.com/BRAN-Org/bibliolatam/blob/main/README.pt-BR.md"><img src="https://raw.githubusercontent.com/BRAN-Org/bibliolatam/main/docs/assets/badge-portugues.svg" alt="Versão em Português" height="28" /></a>
  <a href="https://github.com/BRAN-Org/bibliolatam/blob/main/README.es.md"><img src="https://raw.githubusercontent.com/BRAN-Org/bibliolatam/main/docs/assets/badge-espanol.svg" alt="Versión en Español" height="28" /></a>
</p>

[![CRAN status](https://www.r-pkg.org/badges/version/bibliolatam)](https://CRAN.R-project.org/package=bibliolatam)
[![CRAN downloads](https://cranlogs.r-pkg.org/badges/grand-total/bibliolatam)](https://CRAN.R-project.org/package=bibliolatam)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.23623700.svg)](https://doi.org/10.5281/zenodo.23623700)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](#governança--princípios)

`bibliolatam` é um pacote em R projetado para conectar a literatura científica de acesso aberto da América Latina, Caribe e Península Ibérica tanto a fluxos de análise independentes (**Modo Standalone**) quanto ao ecossistema cienciométrico do [`bibliometrix`](https://github.com/massimoaria/bibliometrix) e [`biblioshiny`](https://github.com/massimoaria/bibliometrix).

---

## Por que o bibliolatam existe?

A maioria dos fluxos bibliométricos tradicionais foi construída assumindo bases de dados comerciais e proprietárias do Norte Global (Web of Science, Scopus). Contudo, a produção científica na América Latina e Caribe é historicamente distribuída em modelos não-comerciais de **Acesso Aberto Diamante** (como SciELO, Redalyc e SPELL) e preservada em repositórios nacionais de teses e dissertações (como BDTD e Oasisbr no Brasil, e a federação LA Referencia em 12 países).

Como o núcleo do `bibliometrix` deliberadamente restringe seus conversores nativos às grandes bases internacionais para manter a manutenção sustentável (conforme documentado na [issue #689 do bibliometrix](https://github.com/massimoaria/bibliometrix/issues/689)), o `bibliolatam` atua como uma ponte modular e flexível. Ele permite coletar, desduplicar, normalizar e exportar esses dados de maneira **100% autônoma** ou convertê-los no formato canônico da classe S3 `bibliometrixDB` para análises avançadas de redes e cienciometria.

---

## Dois Modos de Operação: Standalone ou Integrado

O `bibliolatam` foi desenhado para ser totalmente desacoplado. Você pode utilizá-lo de duas formas:

### 1. Modo Standalone (Independente)
* **Sem dependência do `bibliometrix`**: Funciona apenas com o R base e pacotes leves (`shiny`, `jsonlite`, `utils`, `tools`).
* **Aplicação Web Própria (`run_app()`)**: Inclui uma interface gráfica interativa completa com **suporte trilíngue em tempo real** (🇬🇧 Inglês, 🇧🇷 Português e 🇪🇸 Espanhol).
* **Coleta e Ingestão Flexível**: Baixa dados diretamente de APIs públicas (SciELO, BDTD, Oasisbr, LA Referencia) ou processa arquivos locais (JATS XML, CSV, TSV, RIS, BibTeX).
* **Normalização e Desduplicação**: Normaliza autores brasileiros e hispânicos e funde bases com resolução de duplicatas por DOI e título fuzzy.
* **Exportação Universal**: Exporta datasets harmonizados diretamente para `.csv` ou `.RData` para uso no R, Python, Excel, VOSviewer ou Gephi.

### 2. Modo Integrado (com `bibliometrix` & `biblioshiny`)
* **Contrato Canônico S3 `bibliometrixDB`**: Converte e valida todos os campos (`TI`, `AU`, `SO`, `PY`, `CR`, `DE`, `DI`, etc.) para conformidade imediata com as rotinas do `bibliometrix`.
* **Análises Cientométricas Avançadas**: Execução de `biblioAnalysis()`, leis bibliométricas (Bradford, Lotka), mapeamento temático e redes de coautoria.
* **Redes de Co-citação e Acoplamento**: Ativado pela extração completa de referências citadas (`CR`) de artigos SciELO em JATS XML.
* **Extensão Nativa do Biblioshiny**: Injeção em 1 clique na sessão ativa (`values$M`) dentro do `biblioshiny` ou importação de arquivos `.RData`.

---

## Comparativo de Recursos por Modo de Uso

| Capacidade / Recurso | Modo Standalone (`bibliolatam`) | Modo Integrado (`bibliolatam` + `bibliometrix`) |
|:---|:---:|:---:|
| **Requer `bibliometrix` instalado?** | ❌ Não (Apenas R + Shiny/jsonlite) | ✅ Sim (`bibliometrix` >= 4.0.0) |
| **Aplicação Web Interativa** | ✅ `bibliolatam::run_app()` (Trilíngue EN/PT/ES) | ✅ Interface do `biblioshiny` |
| **Busca Federada Online (Omnisearch)** | ✅ Sim (SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr, LA Referencia) | ✅ Sim |
| **Ingestão de Arquivos Locais (XML/CSV/RIS/BibTeX)** | ✅ Sim | ✅ Sim |
| **Extração de Referências Citadas (`CR`)** | ✅ Sim (XML JATS SciELO) | ✅ Sim |
| **Normalização de Autores Regionais** | ✅ Sim (`normalize_authors`) | ✅ Sim |
| **Desduplicação e Fusão entre Bases** | ✅ Sim (`merge_bibliolatam`) | ✅ Sim |
| **Exportação Direta para CSV e .RData** | ✅ Sim | ✅ Sim |
| **Análise Bibliométrica (`biblioAnalysis`, Bradford)** | ❌ Requer bibliometrix | ✅ Sim |
| **Redes de Co-citação e Acoplamento (`biblioNetwork`)** | ❌ Requer bibliometrix | ✅ Sim |
| **Mapas Temáticos e Estrutura Conceitual** | ❌ Requer bibliometrix | ✅ Sim |

---

## Arquitetura e Fluxo dos Dados

```text
[ Fontes Latino-Americanas e Ibéricas ]
├── SciELO          (Arquivos: CSV, JATS XML      | APIs: Crossref works, XMLs NLM)
├── SPELL / ANPAD   (Arquivos: CSV, RIS, BibTeX   | APIs: Crossref ISSNs curados)
├── Dialnet         (Arquivos: RIS, BibTeX, CSV   | APIs: OpenAlex S4306401293)
├── BDTD / Oasisbr  (Arquivos: CSV, TSV           | APIs: IBICT VuFind Solr)
├── TESEO           (Arquivos: CSV, HTML, RIS/Bib | APIs: OpenAlex teses ES)
├── LA Referencia   (APIs: VuFind REST v1 cobrindo 12 redes nacionais)
└── Redalyc         (Arquivos: BibTeX, RIS, CSV)
         │
         ▼
[ Motor bibliolatam (Independente) ]
├── Clientes REST & Parsers Locais (Paginação, tratamento defensivo de rede)
├── Normalizador de Autores (Sufixos brasileiros e sobrenomes compostos hispânicos)
├── Desduplicação & Fusão entre Bases (DOI canônico + similaridade de título fuzzy)
└── Harmonizador Canônico (`as_bibliometrix`)
         │
         ├───▶ [ MODO STANDALONE (Sem bibliometrix) ]
         │     ├── App Web Próprio: `bibliolatam::run_app()` (Trilíngue: EN, PT, ES)
         │     ├── Exportação Direta: Arquivos `.csv` e `.RData`
         │     └── Manipulação em R Base / Tidyverse / Python / VOSviewer / Gephi
         │
         └───▶ [ MODO INTEGRADO (Com bibliometrix) ]
               ├── Análise Cientométrica R: `biblioAnalysis()`, Bradford, Lotka
               ├── Redes de Conhecimento: Co-citação (CR), Coautoria, Acoplamento
               └── Interface Biblioshiny: Injeção reativa direta em `values$M`
```

---

## Instalação

Instale a versão oficial diretamente do CRAN:

```r
install.packages("bibliolatam")
```

Ou instale a versão de desenvolvimento pelo GitHub:

```r
# Utilizando o pacote remotes
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("BRAN-Org/bibliolatam")

# Ou utilizando o pak
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pkg_install("BRAN-Org/bibliolatam")
```

### Requisitos e Dependências

- **Obrigatório para o núcleo**: R (>= 3.6.0), `jsonlite`, `utils`, `tools`.
- **Para a aplicação web interativa própria (`run_app()`)**: `shiny`.
- **Para análises cientométricas e redes (opcional)**: `bibliometrix` (>= 4.0.0).

---

## Fontes Suportadas e Métodos de Acesso

| Fonte | Escopo Geográfico | Tipologia | Modo de Ingestão | Destaques Técnicos |
|:---|:---|:---|:---|:---|
| **SciELO** | América Latina, Caribe, Península Ibérica | Artigos de Periódicos | Arquivo (`read_scielo`, `read_scielo_jats`) e API (`download_scielo_search`, `download_scielo_jats`) | Referências citadas (`CR`) extraídas do XML NLM/JATS; busca online via Crossref em 6 prefixos DOI nacionais (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`). |
| **SPELL (ANPAD)** | Brasil | Administração, Contabilidade e Turismo | Arquivo (`read_spell`) e API (`download_spell`) | Catálogo curado de ISSNs via Crossref com filtro por área/ISSN, detecção de delimitador e separação de páginas (`BP`/`EP`). |
| **Dialnet** | Ibero-América | Periódicos e Revisões | Arquivo (`read_dialnet`) e API (`download_dialnet`) | Busca online via OpenAlex (`S4306401293`) com filtro de acesso aberto/tipo documental e parser nativo RIS/BibTeX/CSV. |
| **BDTD** | Brasil | Teses e Dissertações | Arquivo (`read_bdtd`) e API REST (`download_bdtd`) | Orientadores (`RP`), filtro de grau (`masterThesis`/`doctoralThesis`), paginação VuFind Solr do IBICT. |
| **TESEO** | Espanha | Teses Doutorais | Arquivo (`read_teseo`) e API (`download_teseo`) | Teses doutorais espanholas via OpenAlex e parser CSV/HTML/RIS/BibTeX mapeando orientadores em `RP`. |
| **Oasisbr** | Brasil | Artigos, Teses, Relatórios | Arquivo (`read_oasisbr`) e API REST (`download_oasisbr`) | Portal brasileiro de publicações em acesso aberto, mapeamento de tipologias. |
| **LA Referencia** | 12 Países (AR, BR, CL, CO, CR, EC, ES, MX, PA, PE, SV, UY) | Redes Nacionais de Repositórios | API REST (`download_lareferencia`) | Consulta federada colhendo das redes nacionais de repositórios latino-americanos. |
| **Redalyc / AmeliCA** | Ibero-América | Periódicos Diamante | Arquivo (`read_redalyc`) | Formatos BibTeX (`.bib`), RIS (`.ris`) e CSV com normalização de sobrenomes compostos. |
| **Omnisearch** | Regional (Multi-Base) | Todas as Tipologias | Função R e Workbench Shiny | Busca federada simultânea (SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr e LA Referencia) com construtor booleano/trilíngue, triagem PRISMA e exportação CSV/RData/RIS/BibTeX/PRISMA-S. |

---

## Tutoriais Práticos e Exemplos

### Fluxo 1: Aplicação Web Standalone (Trilíngue)

O `bibliolatam` inclui sua própria aplicação web interativa em Shiny. Não requer `bibliometrix` para ser executada:

```r
library(bibliolatam)

# Inicia o aplicativo interativo no seu navegador padrão
run_app()

# Ou configurando porta e idioma inicial (en, pt ou es)
run_app(port = 7860, default_lang = "pt")
```

**Recursos do Workbench Standalone:**
* **Tela Única de Busca (Omnisearch)**: Modos Simples e Avançado cobrindo SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr e LA Referencia com construtor booleano (`AND`, `OR`, `NOT`), expansão opcional do termo em PT/ES/EN e ajustes específicos por base marcada.
* **Idioma, Tema e Escala**: Alterne entre Português, Espanhol e Inglês sem perder o que digitou, troque entre tema claro e escuro e ajuste a escala de texto (`A-` / `A` / `A+`) para leitura confortável em notebooks.
* **Triagem Pré-Download e Sessões Locais**: Marcação rápida (`Incluir`, `Dúvida`, `Excluir`), painel lateral com resumo destacado e indicadores de completude, salvamento automático da sessão local e exportação/importação de projetos `.rds`.
* **Importação em Lote, Diagnóstico e Exportações**: Importador auto-detectável (`read_bibliolatam()`), verificação de status das APIs (`APIs & Rede`), progresso real com `bibliolatam::bibliolatam_last_run()` e exportação em CSV, `.RData` (`bibliometrix`), RIS, BibTeX, tesauro VOSviewer e relatório PRISMA-S.
* **Notas da Versão & Feedback**: Clique na versão no topo da barra (ou acesse a aba *Sobre*) para ver o que mudou em cada versão e mandar feedback pelo GitHub, e-mail ou com o log da última busca.

---

### Fluxo 2: Modo Standalone via Scripts R (Sem bibliometrix)

Você pode realizar buscas, extrações e desduplicações em lote usando apenas funções do `bibliolatam`:

```r
library(bibliolatam)

# 1. Busca federada em 4 bases simultaneamente
dados_unificados <- omnisearch_bibliolatam(
  query = "inteligencia artificial saude",
  sources = c("scielo", "bdtd", "oasisbr", "lareferencia"),
  limit_per_source = 50,
  years = c(2020, 2024),
  deduplicate = TRUE,
  progress = TRUE
)

# 2. Verificar resumo dos dados coletados
table(dados_unificados$DB)

# 3. Exportar diretamente para CSV para análise em qualquer ferramenta
write.csv(dados_unificados, "pesquisa_saude_latam.csv", row.names = FALSE)
```

---

### Fluxo 3: Modo Integrado com bibliometrix (Análises Cientométricas)

Quando o pacote `bibliometrix` está instalado, todo dataset gerado pelo `bibliolatam` é reconhecido nativamente como um objeto `bibliometrixDB`:

```r
library(bibliolatam)
library(bibliometrix)

# Coletar artigos do SciELO enriquecidos com referências citadas (CR)
scielo_corpus <- download_scielo_search(
  query = "vacina dengue",
  limit = 40,
  years = c(2018, 2024),
  enrich_references = TRUE
)

# 1. Análise bibliométrica global
analise <- biblioAnalysis(scielo_corpus)
summary(analise, k = 10)

# 2. Rede de co-citação de referências (requer CR, presente no SciELO JATS XML)
rede_cocitacao <- biblioNetwork(
  scielo_corpus,
  analysis = "co-citation",
  network = "references",
  sep = ";"
)
networkPlot(rede_cocitacao, n = 30, type = "fruchterman", size = TRUE)

# 3. Rede de colaboração entre autores
rede_coautoria <- biblioNetwork(
  scielo_corpus,
  analysis = "collaboration",
  network = "authors",
  sep = ";"
)
networkPlot(rede_coautoria, n = 30, type = "sphere", Title = "Coautoria")
```

---

### Fluxo 4: Modo Integrado com biblioshiny

Você pode usar o `bibliolatam` dentro da interface gráfica oficial do `biblioshiny` de duas formas:

1. **Exportação de `.RData` para Carga Manual**:
   ```r
   export_biblioshiny(dados_unificados, "meu_corpus.RData")
   ```
   Abra `biblioshiny::biblioshiny()`, acesse o menu *Data -> Load bibliometrix RData* e selecione o arquivo gerado.

2. **Uso dos Módulos Bibliolatam no Biblioshiny**:
   Ao iniciar o Biblioshiny em um ambiente onde o `bibliolatam` está instalado, os módulos regionais (`scieloUI`, `bdtdUI`, `omnisearchUI`) ficam acessíveis para carregar dados diretamente na sessão ativa (`values$M`) sem necessidade de salvar arquivos intermediários.

---

## Matriz de Compatibilidade Analítica e Limitações Conhecidas

Como os repositórios latino-americanos são mantidos por diferentes entidades públicas com práticas de indexação distintas, nem todos os campos encontrados em bases fechadas (WoS/Scopus) estão disponíveis em todas as fontes abertas.

Veja a matriz de compatibilidade com as rotinas do `bibliometrix`:

| Módulo Analítico | Campos Necessários | Fontes Regionais Suportadas | Comportamento Prático |
|:---|:---|:---|:---|
| **Produção Anual e Crescimento** | `PY`, `SO`, `DT` | **Todas** (SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr, LA Referencia, Redalyc) | **Funcional**. Produção anual, lei de Bradford e relevância de fontes funcionam nativamente. |
| **Estrutura Conceitual e Tópicos** | `TI`, `AB`, `DE`, `ID` | **Todas** | **Funcional**. Redes de coocorrência de palavras-chave, mapas temáticos (`thematicMap`) e MCA funcionam diretamente. |
| **Redes de Colaboração (Coautoria)** | `AU`, `C1`, `RP` | **Todas** | **Funcional**. Normalizado por `normalize_authors()` (sufixos brasileiros e sobrenomes compostos hispânicos). BDTD e TESEO mapeiam orientadores em `RP`. |
| **Estrutura Intelectual (Co-citação e Acoplamento)** | `CR` (Referências Citadas) | **SciELO (via JATS XML)** | **Suportado no SciELO**: `read_scielo_jats()` e `download_scielo_search(enrich_references = TRUE)` reconstroem `<ref-list>` em `CR`.<br>**Indisponível em BDTD / Oasisbr / LA Referencia / SPELL / Redalyc CSV**: esses serviços não expõem listas estruturadas de referências. |
| **Impacto e Citações Recebidas** | `TC` (Times Cited) | **Dialnet / TESEO (OpenAlex)** | **Varia por fonte**: registros vindos via OpenAlex (Dialnet/TESEO) trazem `cited_by_count` real. Nas demais fontes sem índice de citações, `TC` recebe `0` apenas por exigência estrutural do `bibliometrix` (significa "não indexado na fonte", não zero citações reais). |

### De onde vêm os dados de cada fonte
- **SciELO**: busca via Crossref pelos prefixos DOI de 6 coleções nacionais (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`), com opção de baixar o XML JATS original do SciELO para extrair `CR`.
- **SPELL**: busca via Crossref filtrada pela lista curada de ISSNs (`inst/extdata/spell_issns.csv`), além de leitura direta de arquivos CSV/RIS/BibTeX.
- **Dialnet e TESEO**: índice aberto do OpenAlex (fonte `S4306401293` e teses espanholas) com paginação por cursor, além de arquivos locais RIS/BibTeX/CSV/HTML.
- **BDTD, Oasisbr e LA Referencia**: APIs oficiais VuFind/Solr com nova tentativa automática em falhas transitórias.
- **Redalyc**: apenas leitura de arquivos locais exportados do portal (BibTeX, RIS e CSV).

---

## Contrato de Metadados: `bibliometrixDB`

Todo data frame gerado pelo `bibliolatam` herda a classe S3 `bibliometrixDB` e padroniza as colunas nas convenções da Web of Science:

- `TI` (Título), `AU` (Autores: `SOBRENOME INICIAIS; ...`), `SO` (Periódico / Instituição de Pós-Graduação).
- `PY` (Ano, numérico), `DE` (Palavras-chave de autor), `AB` (Resumo), `C1` (Afiliações), `RP` (Orientador/Autor correspondente).
- `CR` (Referências citadas), `TC` (Contagem de citações), `DI` (DOI canônico), `DT` (Tipo de documento), `LA` (Idioma).
- `DB` (Base de origem), `SR` & `SR_FULL` (Identificadores para matrizes), `JI` & `J9` (Identificadores de periódico).

Campos não suportados pela fonte são preenchidos como `NA` (ou `0` para citações) de forma transparente, sem fabricação de dados.

---

## Princípios e Licenciamento Duplo

- **[Princípios FAIR](https://www.gofair.foundation/fair-principles)**: Localizabilidade, Acessibilidade, Interoperabilidade e Reusabilidade para a ciência do Sul Global.
- **[BOAI](https://www.budapestopenaccessinitiative.org/)**: Alinhamento estrito à Iniciativa de Acesso Aberto de Budapeste e à comunicação científica não-comercial.
- **Licenciamento Duplo**:
  - **Código-Fonte**: GNU General Public License v3.0 (GPL-3.0) - Software livre copyleft garantindo abertura contínua.
  - **Fixtures de Amostra (`inst/extdata/`)**: [Creative Commons Attribution-NonCommercial-ShareAlike 4.0 (CC BY-NC-SA 4.0)](https://creativecommons.org/licenses/by-nc-sa/4.0/) - Uso exclusivo para validação acadêmica e testes, com cláusula de proteção contra raspagem para IA comercial.

---

## Feedback e Testes de Usabilidade

A interface principal em tela única e os filtros iniciais de busca ainda estão em validação prática. Se algum ajuste ficou confuso, apareceram resultados em idioma errado ou alguma coleta falhou, abra uma issue em [BRAN-Org/bibliolatam/issues](https://github.com/BRAN-Org/bibliolatam/issues) (ou mande e-mail para `gabrielngama@gmail.com`) anexando a saída de:

```r
bibliolatam::bibliolatam_last_run(copy = TRUE)
```

---

## Como Citar

Se você utilizar o `bibliolatam` em sua pesquisa ou análise cienciométrica, por favor cite:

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
