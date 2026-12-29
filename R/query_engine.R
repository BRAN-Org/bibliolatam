# ==============================================================================
# Structured Boolean Query Engine, Lexicon Expansion & Backend Compilation
# ==============================================================================

#' Curated Trilingual Scientific Lexicon (PT / ES / EN) for Instant Fallback
#'
#' Add new concept rows as `list(pt = "...", es = "...", en = "...")` to extend
#' offline cross-lingual expansion without touching any connector code.
#'
#' @noRd
BL_TRILINGUAL_LEXICON <- list(
  list(pt = "saude publica", es = "salud publica", en = "public health"),
  list(pt = "saude coletiva", es = "salud colectiva", en = "collective health"),
  list(pt = "inteligencia artificial", es = "inteligencia artificial", en = "artificial intelligence"),
  list(pt = "aprendizado de maquina", es = "aprendizaje automatico", en = "machine learning"),
  list(pt = "aprendizado profundo", es = "aprendizaje profundo", en = "deep learning"),
  list(pt = "modelos de linguagem", es = "modelos de lenguaje", en = "large language models"),
  list(pt = "processamento de linguagem natural", es = "procesamiento del lenguaje natural", en = "natural language processing"),
  list(pt = "ciencia aberta", es = "ciencia abierta", en = "open science"),
  list(pt = "acesso aberto", es = "acceso abierto", en = "open access"),
  list(pt = "bibliometria", es = "bibliometria", en = "bibliometrics"),
  list(pt = "cientometria", es = "cienciometria", en = "scientometrics"),
  list(pt = "ciencia da informacao", es = "ciencia de la informacion", en = "information science"),
  list(pt = "biblioteconomia", es = "bibliotecologia", en = "library science"),
  list(pt = "arquivologia", es = "archivistica", en = "archival science"),
  list(pt = "curadoria digital", es = "curacion digital", en = "digital curation"),
  list(pt = "preservacao digital", es = "preservacion digital", en = "digital preservation"),
  list(pt = "revisao sistematica", es = "revision sistematica", en = "systematic review"),
  list(pt = "revisao de escopo", es = "revision de alcance", en = "scoping review"),
  list(pt = "mudancas climaticas", es = "cambio climatico", en = "climate change"),
  list(pt = "sustentabilidade", es = "sostenibilidad", en = "sustainability"),
  list(pt = "desenvolvimento sustentavel", es = "desarrollo sostenible", en = "sustainable development"),
  list(pt = "transicao energetica", es = "transicion energetica", en = "energy transition"),
  list(pt = "desmatamento", es = "deforestacion", en = "deforestation"),
  list(pt = "educacao superior", es = "educacion superior", en = "higher education"),
  list(pt = "ensino superior", es = "educacion superior", en = "higher education"),
  list(pt = "educacao basica", es = "educacion basica", en = "basic education"),
  list(pt = "evasao escolar", es = "desercion escolar", en = "school dropout"),
  list(pt = "alfabetizacao", es = "alfabetizacion", en = "literacy"),
  list(pt = "educacao a distancia", es = "educacion a distancia", en = "distance education"),
  list(pt = "politicas publicas", es = "politicas publicas", en = "public policy"),
  list(pt = "governanca corporativa", es = "gobierno corporativo", en = "corporate governance"),
  list(pt = "governanca", es = "gobernanza", en = "governance"),
  list(pt = "inovacao", es = "innovacion", en = "innovation"),
  list(pt = "empreendedorismo", es = "emprendimiento", en = "entrepreneurship"),
  list(pt = "economia solidaria", es = "economia solidaria", en = "solidarity economy"),
  list(pt = "pequenas e medias empresas", es = "pequenas y medianas empresas", en = "small and medium enterprises"),
  list(pt = "energia renovavel", es = "energia renovable", en = "renewable energy"),
  list(pt = "energia solar", es = "energia solar", en = "solar energy"),
  list(pt = "recursos hidricos", es = "recursos hidricos", en = "water resources"),
  list(pt = "saneamento basico", es = "saneamiento basico", en = "basic sanitation"),
  list(pt = "biodiversidade", es = "biodiversidad", en = "biodiversity"),
  list(pt = "seguranca alimentar", es = "seguridad alimentaria", en = "food security"),
  list(pt = "saude mental", es = "salud mental", en = "mental health"),
  list(pt = "atencao primaria", es = "atencion primaria", en = "primary health care"),
  list(pt = "telemedicina", es = "telemedicina", en = "telemedicine"),
  list(pt = "enfermagem", es = "enfermeria", en = "nursing"),
  list(pt = "epidemiologia", es = "epidemiologia", en = "epidemiology"),
  list(pt = "mortalidade infantil", es = "mortalidad infantil", en = "infant mortality"),
  list(pt = "vacinacao", es = "vacunacion", en = "vaccination"),
  list(pt = "envelhecimento", es = "envejecimiento", en = "aging"),
  list(pt = "desigualdade social", es = "desigualdad social", en = "social inequality"),
  list(pt = "seguranca publica", es = "seguridad publica", en = "public security"),
  list(pt = "pobreza", es = "pobreza", en = "poverty"),
  list(pt = "direitos humanos", es = "derechos humanos", en = "human rights"),
  list(pt = "direito ambiental", es = "derecho ambiental", en = "environmental law"),
  list(pt = "propriedade intelectual", es = "propiedad intelectual", en = "intellectual property"),
  list(pt = "protecao de dados", es = "proteccion de datos", en = "data protection"),
  list(pt = "democracia", es = "democracia", en = "democracy"),
  list(pt = "corrupcao", es = "corrupcion", en = "corruption"),
  list(pt = "administracao publica", es = "administracion publica", en = "public administration"),
  list(pt = "gestao do conhecimento", es = "gestion del conocimiento", en = "knowledge management"),
  list(pt = "transformacao digital", es = "transformacion digital", en = "digital transformation"),
  list(pt = "governo digital", es = "gobierno digital", en = "digital government"),
  list(pt = "cidades inteligentes", es = "ciudades inteligentes", en = "smart cities"),
  list(pt = "economia circular", es = "economia circular", en = "circular economy"),
  list(pt = "agricultura familiar", es = "agricultura familiar", en = "family farming"),
  list(pt = "meio ambiente", es = "medio ambiente", en = "environment"),
  list(pt = "amazonia", es = "amazonia", en = "amazon"),
  list(pt = "violencia contra a mulher", es = "violencia contra la mujer", en = "violence against women"),
  list(pt = "genero", es = "genero", en = "gender"),
  list(pt = "racismo", es = "racismo", en = "racism"),
  list(pt = "indigenas", es = "pueblos indigenas", en = "indigenous peoples"),
  list(pt = "contabilidade", es = "contabilidad", en = "accounting"),
  list(pt = "auditoria", es = "auditoria", en = "auditing"),
  list(pt = "turismo", es = "turismo", en = "tourism"),
  list(pt = "turismo sustentavel", es = "turismo sostenible", en = "sustainable tourism"),
  list(pt = "comunicacao cientifica", es = "comunicacion cientifica", en = "scientific communication"),
  list(pt = "avaliacao da ciencia", es = "evaluacion de la ciencia", en = "research evaluation"),
  list(pt = "repositorios digitais", es = "repositorios digitales", en = "digital repositories"),
  list(pt = "dados abertos", es = "datos abiertos", en = "open data"),
  list(pt = "mineracao de dados", es = "mineria de datos", en = "data mining"),
  list(pt = "redes sociais", es = "redes sociales", en = "social networks"),
  list(pt = "desinformacao", es = "desinformacion", en = "misinformation"),
  list(pt = "trabalho remoto", es = "teletrabajo", en = "remote work"),
  list(pt = "mercado de trabalho", es = "mercado laboral", en = "labor market"),
  list(pt = "financas publicas", es = "finanzas publicas", en = "public finance"),
  list(pt = "credito rural", es = "credito rural", en = "rural credit"),
  list(pt = "cadeia de suprimentos", es = "cadena de suministro", en = "supply chain"),
  list(pt = "estrategia organizacional", es = "estrategia organizacional", en = "organizational strategy"),
  list(pt = "qualidade de vida", es = "calidad de vida", en = "quality of life"),
  list(pt = "dengue", es = "dengue", en = "dengue"),
  list(pt = "malaria", es = "malaria", en = "malaria")
)

#' Normalize Text for Accent- and Case-Insensitive Matching
#'
#' @param x Character vector.
#' @return Lowercase ASCII-transliterated character vector.
#' @noRd
bl_norm_ascii_lower <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0L))
  x_chr <- as.character(x)
  x_chr[is.na(x_chr)] <- ""
  tr <- bl_strip_accents_ascii(x_chr)
  tr[is.na(tr)] <- ""
  trimws(gsub("\\s+", " ", tr))
}

#' Split Comma/Semicolon/Newline Separated Terms Preserving Quoted Phrases
#'
#' @param x Character vector or scalar.
#' @return Character vector of trimmed non-empty terms.
#' @noRd
bl_split_term_list <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0L))
  raw <- paste(as.character(x[!is.na(x)]), collapse = ";")
  if (!nzchar(trimws(raw))) return(character(0L))
  parts <- unlist(strsplit(raw, "[;\n,]+"))
  parts <- trimws(parts)
  parts <- gsub('^"|"$', "", parts)
  parts <- trimws(parts)
  unique(parts[nzchar(parts)])
}

#' Parse a Free-Form Boolean Query String into Structured Blocks & Exclusions
#'
#' Supports optional field prefixes (`TI:`, `AU:`, `SO:`, `AB:`), top-level
#' `AND` groups (respecting parentheses and quotes), internal `OR` synonyms,
#' and trailing/top-level `NOT` exclusions.
#'
#' @param query Character scalar query expression.
#' @return Named list with `field`, `blocks` (list of OR character vectors),
#'   and `exclude` (character vector).
#' @noRd
parse_boolean_query_string <- function(query) {
  s <- trimws(as.character(query[1L]))
  detected_field <- NULL

  # Optional leading field prefix (e.g., "TI:(...)" or "AU:Silva")
  m_pref <- regexec("^(TI|AU|SO|AB|DE)\\s*:\\s*(.+)$", s, ignore.case = TRUE, perl = TRUE)
  pm <- regmatches(s, m_pref)[[1L]]
  if (length(pm) == 3L) {
    detected_field <- switch(
      toupper(pm[2L]),
      TI = "title",
      AU = "author",
      SO = "source",
      AB = "abstract",
      DE = "subject",
      NULL
    )
    s <- trimws(pm[3L])
  }

  # Tokenize top-level segments split by boolean operators outside quotes & parens
  split_top_level_op <- function(expr, op_regex) {
    chars <- strsplit(expr, "", fixed = TRUE)[[1L]]
    n_ch <- length(chars)
    if (n_ch == 0L) return(character(0L))
    in_q <- FALSE
    depth <- 0L
    cuts <- integer(0L)
    cut_lens <- integer(0L)
    i <- 1L
    while (i <= n_ch) {
      ch <- chars[i]
      if (ch == '"') {
        in_q <- !in_q
      } else if (!in_q) {
        if (ch == "(") depth <- depth + 1L
        else if (ch == ")" && depth > 0L) depth <- depth - 1L
        else if (depth == 0L && (i == 1L || grepl("\\s|\\)", chars[i - 1L]))) {
          rem <- substr(expr, i, min(n_ch, i + 6L))
          m_op <- regexpr(op_regex, rem, perl = TRUE)
          if (m_op[1L] == 1L) {
            cuts <- c(cuts, i)
            cut_lens <- c(cut_lens, attr(m_op, "match.length"))
            i <- i + attr(m_op, "match.length") - 1L
          }
        }
      }
      i <- i + 1L
    }
    if (length(cuts) == 0L) return(trimws(expr))
    parts <- character(length(cuts) + 1L)
    starts <- c(1L, cuts + cut_lens)
    ends <- c(cuts - 1L, n_ch)
    for (k in seq_along(parts)) {
      parts[k] <- trimws(substr(expr, starts[k], ends[k]))
    }
    parts[nzchar(parts)]
  }

  strip_outer_parens <- function(x) {
    x <- trimws(x)
    while (startsWith(x, "(") && endsWith(x, ")")) {
      chars <- strsplit(x, "", fixed = TRUE)[[1L]]
      d <- 0L
      in_q <- FALSE
      wraps_all <- TRUE
      for (idx in seq_along(chars)) {
        if (chars[idx] == '"') in_q <- !in_q
        else if (!in_q) {
          if (chars[idx] == "(") d <- d + 1L
          else if (chars[idx] == ")") d <- d - 1L
        }
        if (d == 0L && idx < length(chars)) {
          wraps_all <- FALSE
          break
        }
      }
      if (!wraps_all) break
      x <- trimws(substr(x, 2L, nchar(x) - 1L))
    }
    x
  }

  # 1. Split off top-level NOT clauses
  not_parts <- split_top_level_op(s, "^NOT(?=\\s|\\()")
  pos_expr <- if (length(not_parts) > 0L) not_parts[1L] else ""
  exc_vec <- character(0L)
  if (length(not_parts) > 1L) {
    for (np in not_parts[-1L]) {
      np_clean <- strip_outer_parens(np)
      or_items <- split_top_level_op(np_clean, "^OR(?=\\s|\\()")
      or_items <- gsub('^"|"$', "", trimws(or_items))
      exc_vec <- c(exc_vec, or_items[nzchar(or_items)])
    }
  }

  # 2. Split positive expression into top-level AND blocks, each containing OR terms
  and_parts <- split_top_level_op(strip_outer_parens(pos_expr), "^AND(?=\\s|\\()")
  blocks <- list()
  for (ap in and_parts) {
    ap_clean <- strip_outer_parens(ap)
    or_items <- split_top_level_op(ap_clean, "^OR(?=\\s|\\()")
    or_items <- gsub('^"|"$', "", trimws(or_items))
    or_items <- unique(or_items[nzchar(or_items)])
    if (length(or_items) > 0L) {
      blocks[[length(blocks) + 1L]] <- or_items
    }
  }

  list(
    field = detected_field,
    blocks = blocks,
    exclude = unique(exc_vec)
  )
}

#' Query Wikidata Action API for Multilingual Labels (PT / ES / EN)
#'
#' @param term Character scalar search term.
#' @param target_languages Character vector of target languages.
#' @param timeout Numeric timeout in seconds.
#' @return Character vector of resolved multilingual labels (empty on error/no match).
#' @noRd
query_wikidata_multilingual <- function(term,
                                        target_languages = c("pt", "es", "en"),
                                        timeout = 8) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    return(character(0L))
  }
  term <- trimws(as.character(term[1L]))
  if (!nzchar(term)) return(character(0L))

  wd_cfg <- bl_get_source_config("wikidata")
  base_api <- wd_cfg$base_url

  entity_id <- NULL
  for (search_lang in unique(c(target_languages, "en", "pt", "es"))) {
    search_url <- paste0(
      base_api, "?action=wbsearchentities",
      "&search=", utils::URLencode(term, reserved = TRUE),
      "&language=", search_lang,
      "&format=json&limit=2"
    )
    txt <- tryCatch(
      bl_http_get_text(search_url, timeout = timeout, retries = as.integer(wd_cfg$retries)),
      error = function(e) NULL
    )
    if (!is.null(txt) && nzchar(txt) && grepl("^\\{", trimws(txt))) {
      parsed <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.null(parsed$search) && length(parsed$search) > 0L && !is.null(parsed$search[[1L]]$id)) {
        entity_id <- as.character(parsed$search[[1L]]$id)
        break
      }
    }
  }

  if (is.null(entity_id) || !nzchar(entity_id)) {
    return(character(0L))
  }

  langs_param <- paste(unique(tolower(target_languages)), collapse = "|")
  ent_url <- paste0(
    base_api, "?action=wbgetentities",
    "&ids=", utils::URLencode(entity_id, reserved = TRUE),
    "&languages=", langs_param,
    "&props=labels&format=json"
  )
  ent_txt <- tryCatch(
    bl_http_get_text(ent_url, timeout = timeout, retries = as.integer(wd_cfg$retries)),
    error = function(e) NULL
  )
  if (is.null(ent_txt) || !nzchar(ent_txt) || !grepl("^\\{", trimws(ent_txt))) {
    return(character(0L))
  }

  ent_parsed <- tryCatch(jsonlite::fromJSON(ent_txt, simplifyVector = FALSE), error = function(e) NULL)
  labels_obj <- ent_parsed$entities[[entity_id]]$labels
  if (is.null(labels_obj) || length(labels_obj) == 0L) {
    return(character(0L))
  }

  out <- character(0L)
  for (lg in target_languages) {
    if (!is.null(labels_obj[[lg]]$value) && nzchar(trimws(labels_obj[[lg]]$value))) {
      out <- c(out, trimws(as.character(labels_obj[[lg]]$value)))
    }
  }
  unique(out)
}

#' Expand Scientific Search Terms Across Portuguese, Spanish, and English
#'
#' Resolves equivalent scientific concepts across Portuguese (`"pt"`), Spanish (`"es"`),
#' and English (`"en"`) using an embedded trilingual Ibero-American lexicon and optional
#' live resolution via the open Wikidata API (no API key required).
#'
#' @param terms Character vector of search terms or a single boolean/query string.
#' @param target_languages Character vector of target ISO language codes (`"pt"`, `"es"`, `"en"`).
#'   Defaults to `c("pt", "es", "en")`.
#' @param use_api Logical. If `TRUE` (default), queries Wikidata Action API when a term is not
#'   matched in the built-in lexicon. Set `FALSE` for deterministic offline expansion.
#' @param timeout Numeric. Maximum seconds for Wikidata API lookup. Default is 8.
#' @return A list of class `"bibliolatam_expansions"` containing `terms_by_input`,
#'   `expanded_terms`, `languages`, and `source`.
#' @export
#' @examples
#' exp_res <- expand_query_multilingual("saude publica", use_api = FALSE)
#' exp_res$expanded_terms
expand_query_multilingual <- function(terms,
                                      target_languages = c("pt", "es", "en"),
                                      use_api = TRUE,
                                      timeout = 8) {
  if (is.null(terms) || !is.character(terms) || length(terms) == 0L) {
    stop("O argumento 'terms' deve ser um vetor de caracteres nao vazio.", call. = FALSE)
  }

  valid_langs <- intersect(tolower(trimws(as.character(target_languages))), c("pt", "es", "en"))
  if (length(valid_langs) == 0L) {
    valid_langs <- c("pt", "es", "en")
  }

  cleaned_inputs <- unlist(lapply(terms, function(t) {
    t_str <- trimws(as.character(t))
    t_str <- gsub('\\b(AND|OR|NOT|OU|Y|E)\\b', ';', t_str, perl = TRUE)
    t_str <- gsub('[()]', '', t_str)
    bl_split_term_list(t_str)
  }))
  cleaned_inputs <- unique(cleaned_inputs[nzchar(cleaned_inputs)])

  if (length(cleaned_inputs) == 0L) {
    return(structure(
      list(
        terms_by_input = list(),
        expanded_terms = character(0L),
        languages = valid_langs,
        source = "none"
      ),
      class = "bibliolatam_expansions"
    ))
  }

  terms_by_input <- list()
  sources_used <- character(0L)

  for (inp in cleaned_inputs) {
    inp_norm <- bl_norm_ascii_lower(inp)
    found <- inp

    for (entry in BL_TRILINGUAL_LEXICON) {
      entry_vals <- bl_norm_ascii_lower(unlist(entry[c("pt", "es", "en")], use.names = FALSE))
      if (inp_norm %in% entry_vals) {
        lex_hits <- unlist(entry[valid_langs], use.names = FALSE)
        found <- c(found, lex_hits[nzchar(lex_hits)])
        sources_used <- c(sources_used, "lexicon")
        break
      }
    }

    if (length(unique(bl_norm_ascii_lower(found))) <= 1L && isTRUE(use_api)) {
      wd_hits <- tryCatch(
        query_wikidata_multilingual(inp, target_languages = valid_langs, timeout = timeout),
        error = function(e) character(0L)
      )
      if (length(wd_hits) > 0L) {
        found <- c(found, wd_hits)
        sources_used <- c(sources_used, "wikidata")
      }
    }

    norm_f <- bl_norm_ascii_lower(found)
    keep_idx <- !duplicated(norm_f) & nzchar(norm_f)
    terms_by_input[[inp]] <- found[keep_idx]
  }

  all_terms <- unlist(terms_by_input, use.names = FALSE)
  all_norm <- bl_norm_ascii_lower(all_terms)
  all_terms <- all_terms[!duplicated(all_norm) & nzchar(all_norm)]

  structure(
    list(
      terms_by_input = terms_by_input,
      expanded_terms = all_terms,
      languages = valid_langs,
      source = if (length(sources_used) > 0L) paste(unique(sources_used), collapse = "+") else "identity"
    ),
    class = "bibliolatam_expansions"
  )
}

#' Build a Structured, Reproducible Search Query for bibliolatam
#'
#' Combines core search terms, optional additional `AND` blocks, `OR` synonyms,
#' optional per-block cross-lingual expansion (PT/ES/EN), `NOT` exclusion topics,
#' and target field scope into a standardized `bibliolatam_query` object with a
#' PRISMA-ready canonical boolean string.
#'
#' @param query Character scalar. Main search expression or topic.
#' @param synonyms Optional character vector (or semicolon/comma-separated string) of OR synonyms for block 1.
#' @param exclude Optional character vector (or semicolon/comma-separated string) of terms to exclude (NOT).
#' @param field Character scalar. Field scope: `"all"` (default), `"title"`, `"abstract"`,
#'   `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @param expand_languages Logical. If `TRUE`, expands each `AND` block independently across `target_languages`. Default is `FALSE`.
#' @param target_languages Character vector of languages for expansion (`"pt"`, `"es"`, `"en"`).
#' @param custom_expansions Optional character vector of pre-edited expanded terms for block 1.
#' @param use_api Logical. Passed to [expand_query_multilingual()] when `expand_languages = TRUE`.
#' @param timeout Numeric. Timeout in seconds for optional API expansion lookup.
#' @param and_blocks Optional character vector of additional `AND` blocks (terms within a block separated by `;`, `,`, or `OR`).
#' @return An S3 object of class `"bibliolatam_query"` containing `blocks`, `positive_terms`,
#'   `exclude_terms`, `field`, `expanded_terms`, and the canonical `boolean_string`.
#' @export
#' @examples
#' q <- build_bibliolatam_query(
#'   query = "saude publica",
#'   synonyms = c("saude coletiva"),
#'   and_blocks = c("inteligencia artificial"),
#'   exclude = c("covid", "veterinaria"),
#'   expand_languages = TRUE,
#'   use_api = FALSE
#' )
#' q$boolean_string
build_bibliolatam_query <- function(query,
                                    synonyms = NULL,
                                    exclude = NULL,
                                    field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject"),
                                    expand_languages = FALSE,
                                    target_languages = c("pt", "es", "en"),
                                    custom_expansions = NULL,
                                    use_api = TRUE,
                                    timeout = 8,
                                    and_blocks = NULL) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  field <- match.arg(field)
  q_clean <- trimws(query)

  parsed_q <- parse_boolean_query_string(q_clean)
  if (field == "all" && !is.null(parsed_q$field)) {
    field <- parsed_q$field
  }

  syn_vec <- bl_split_term_list(synonyms)
  exc_vec <- unique(c(parsed_q$exclude, bl_split_term_list(exclude)))
  exc_norm <- bl_norm_ascii_lower(exc_vec)
  exc_vec <- exc_vec[!duplicated(exc_norm) & nzchar(exc_norm)]

  # Construct ordered AND blocks (preserving OR groups inside each block)
  blocks <- if (length(parsed_q$blocks) > 0L) parsed_q$blocks else list(q_clean)
  if (length(syn_vec) > 0L) {
    blocks[[1L]] <- unique(c(blocks[[1L]], syn_vec))
  }

  if (!is.null(and_blocks) && length(and_blocks) > 0L) {
    for (ab in as.character(and_blocks)) {
      ab_trim <- trimws(ab)
      if (!nzchar(ab_trim)) next
      if (grepl("\\bOR\\b", ab_trim)) {
        ab_parsed <- parse_boolean_query_string(ab_trim)
        if (length(ab_parsed$blocks) > 0L) {
          for (sub_b in ab_parsed$blocks) {
            blocks[[length(blocks) + 1L]] <- sub_b
          }
        }
        if (length(ab_parsed$exclude) > 0L) {
          exc_vec <- unique(c(exc_vec, ab_parsed$exclude))
        }
      } else {
        ab_terms <- bl_split_term_list(ab_trim)
        if (length(ab_terms) > 0L) {
          blocks[[length(blocks) + 1L]] <- ab_terms
        }
      }
    }
  }

  # Cross-lingual expansion per AND block (never flattens AND into OR)
  exp_vec <- character(0L)
  exp_source <- "none"
  sources_seen <- character(0L)

  if (!is.null(custom_expansions) && length(custom_expansions) > 0L) {
    custom_vec <- bl_split_term_list(custom_expansions)
    if (length(custom_vec) > 0L) {
      blocks[[1L]] <- unique(c(blocks[[1L]], custom_vec))
      exp_vec <- custom_vec
      exp_source <- "custom"
    }
  } else if (isTRUE(expand_languages)) {
    for (b_idx in seq_along(blocks)) {
      exp_res <- expand_query_multilingual(
        terms = blocks[[b_idx]],
        target_languages = target_languages,
        use_api = use_api,
        timeout = timeout
      )
      blocks[[b_idx]] <- unique(c(blocks[[b_idx]], exp_res$expanded_terms))
      exp_vec <- c(exp_vec, exp_res$expanded_terms)
      if (!identical(exp_res$source, "none")) {
        sources_seen <- c(sources_seen, exp_res$source)
      }
    }
    exp_source <- if (length(sources_seen) > 0L) paste(unique(sources_seen), collapse = "+") else "identity"
  }

  # Deduplicate inside each block
  for (b_idx in seq_along(blocks)) {
    bn <- bl_norm_ascii_lower(blocks[[b_idx]])
    blocks[[b_idx]] <- blocks[[b_idx]][!duplicated(bn) & nzchar(bn)]
  }
  blocks <- Filter(function(x) length(x) > 0L, blocks)

  # Flatten positive terms for backward compatibility & simple previews
  core_pool <- unique(unlist(blocks, use.names = FALSE))
  core_norm <- bl_norm_ascii_lower(core_pool)
  core_pool <- core_pool[!duplicated(core_norm) & nzchar(core_norm)]

  exp_norm <- bl_norm_ascii_lower(exp_vec)
  exp_vec <- exp_vec[!duplicated(exp_norm) & nzchar(exp_norm)]

  quote_term <- function(t) {
    t <- trimws(t)
    if (grepl("\\s", t) && !grepl('^".*"$', t) && !grepl("\\b(AND|OR|NOT)\\b", t)) {
      paste0('"', t, '"')
    } else {
      t
    }
  }

  fmt_block <- function(terms_vec) {
    if (length(terms_vec) == 1L) {
      quote_term(terms_vec[1L])
    } else {
      paste0("(", paste(vapply(terms_vec, quote_term, character(1L)), collapse = " OR "), ")")
    }
  }

  pos_expr <- paste(vapply(blocks, fmt_block, character(1L)), collapse = " AND ")

  field_prefix <- switch(
    field,
    title = "TI:",
    abstract = "AB:",
    title_abstract = "TI_AB:",
    author = "AU:",
    source = "SO:",
    subject = "DE:",
    ""
  )

  bool_str <- paste0(field_prefix, pos_expr)
  if (length(exc_vec) > 0L) {
    neg_expr <- paste(vapply(exc_vec, quote_term, character(1L)), collapse = " OR ")
    bool_str <- if (length(exc_vec) > 1L) {
      paste0(bool_str, " NOT (", neg_expr, ")")
    } else {
      paste0(bool_str, " NOT ", neg_expr)
    }
  }

  structure(
    list(
      raw_query = q_clean,
      synonyms = syn_vec,
      and_blocks = blocks,
      blocks = blocks,
      expanded_terms = exp_vec,
      positive_terms = core_pool,
      exclude_terms = exc_vec,
      field = field,
      expand_languages = isTRUE(expand_languages),
      target_languages = target_languages,
      expansion_source = exp_source,
      boolean_string = bool_str
    ),
    class = "bibliolatam_query"
  )
}

#' Compile a Structured Query for a Specific API Backend
#'
#' @param q_obj A `bibliolatam_query` object.
#' @param backend Character scalar: `"crossref"`, `"vufind"`, or `"openalex"`.
#' @return Character scalar compiled query string for the backend.
#' @noRd
compile_query_for_backend <- function(q_obj, backend = c("crossref", "vufind", "openalex")) {
  backend <- match.arg(backend)
  if (!inherits(q_obj, "bibliolatam_query")) {
    return(as.character(q_obj[1L]))
  }

  blocks <- if (!is.null(q_obj$blocks) && length(q_obj$blocks) > 0L) {
    q_obj$blocks
  } else {
    list(q_obj$positive_terms)
  }
  exc_terms <- q_obj$exclude_terms

  fmt_phrase <- function(t) {
    t <- trimws(t)
    if (grepl("\\s", t) && !grepl('^".*"$', t) && !grepl("\\b(AND|OR|NOT)\\b", t)) {
      paste0('"', t, '"')
    } else {
      t
    }
  }

  if (backend == "crossref") {
    # Crossref ?query= ignores NOT and OR syntax; send positive terms only and enforce
    # AND blocks + NOT exclusions deterministically in apply_query_post_filters()
    pos_clean <- unique(gsub('"', "", unlist(blocks, use.names = FALSE), fixed = TRUE))
    return(paste(pos_clean, collapse = " "))
  }

  block_strs <- vapply(blocks, function(b) {
    if (length(b) == 1L) {
      fmt_phrase(b[1L])
    } else {
      paste0("(", paste(vapply(b, fmt_phrase, character(1L)), collapse = " OR "), ")")
    }
  }, character(1L))
  pos_part <- paste(block_strs, collapse = " AND ")

  if (length(exc_terms) > 0L) {
    neg_part <- paste(vapply(exc_terms, fmt_phrase, character(1L)), collapse = " OR ")
    return(paste0(pos_part, " NOT (", neg_part, ")"))
  }
  pos_part
}

#' Build a Backend Execution Plan with Native Field Pushdown and Sub-queries
#'
#' @param q_obj A `bibliolatam_query` object.
#' @param backend Character scalar: `"crossref"`, `"vufind"`, or `"openalex"`.
#' @return Named list describing backend query string(s) and native field parameters.
#' @noRd
compile_request_plan_for_backend <- function(q_obj, backend = c("crossref", "vufind", "openalex")) {
  backend <- match.arg(backend)
  if (!inherits(q_obj, "bibliolatam_query")) {
    return(list(
      backend = backend,
      query = as.character(q_obj[1L]),
      queries = as.character(q_obj[1L]),
      field = "all",
      query_param = "query",
      vufind_type = "AllFields",
      openalex_field_filter = ""
    ))
  }

  fld <- if (!is.null(q_obj$field)) q_obj$field else "all"
  blocks <- if (!is.null(q_obj$blocks) && length(q_obj$blocks) > 0L) q_obj$blocks else list(q_obj$positive_terms)
  q_str <- compile_query_for_backend(q_obj, backend)

  if (backend == "crossref") {
    qp <- if (fld %in% names(BL_CROSSREF_FIELD_PARAMS)) unname(BL_CROSSREF_FIELD_PARAMS[[fld]]) else "query"
    sub_qs <- q_str
    # When block 1 has multiple OR terms (e.g., PT/ES/EN expansion), run up to 4
    # short sub-queries so Crossref BM25 doesn't dilute monolingual articles.
    if (length(blocks) == 1L && length(blocks[[1L]]) > 1L) {
      sub_qs <- utils::head(unique(gsub('"', "", blocks[[1L]], fixed = TRUE)), 4L)
    } else if (length(blocks) > 1L && length(blocks[[1L]]) > 1L) {
      anchors <- vapply(blocks[-1L], function(b) gsub('"', "", b[1L], fixed = TRUE), character(1L))
      b1_vars <- utils::head(unique(gsub('"', "", blocks[[1L]], fixed = TRUE)), 4L)
      sub_qs <- vapply(b1_vars, function(v) paste(c(v, anchors), collapse = " "), character(1L))
    }
    return(list(
      backend = "crossref",
      query = q_str,
      queries = unname(sub_qs),
      field = fld,
      query_param = qp
    ))
  }

  if (backend == "vufind") {
    vt <- if (fld %in% names(BL_VUFIND_FIELD_TYPES)) unname(BL_VUFIND_FIELD_TYPES[[fld]]) else "AllFields"
    return(list(
      backend = "vufind",
      query = q_str,
      queries = q_str,
      field = fld,
      vufind_type = vt
    ))
  }

  oa_ff <- if (fld %in% names(BL_OPENALEX_FIELD_FILTERS)) unname(BL_OPENALEX_FIELD_FILTERS[[fld]]) else ""
  list(
    backend = "openalex",
    query = q_str,
    queries = q_str,
    field = fld,
    openalex_field_filter = oa_ff
  )
}

#' Convert Search Term (with Optional Trailing Wildcard) to Regex Pattern
#'
#' @param term Character scalar search term.
#' @return Character scalar regex pattern for normalized ASCII lowercase text.
#' @noRd
bl_term_to_regex <- function(term) {
  norm <- bl_norm_ascii_lower(term)
  norm <- gsub('^"|"$', "", norm)
  if (!nzchar(norm)) return("")
  has_star <- grepl("\\*$", norm)
  core <- sub("\\*+$", "", norm)
  escaped <- gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", core, perl = TRUE)
  if (has_star) {
    paste0("\\b", escaped, "[a-z0-9]*")
  } else {
    paste0("\\b", escaped, "\\b")
  }
}

#' Deterministically Enforce Exclusion Terms, Multi-Block AND, and Field Scoping Post-Retrieval
#'
#' @param df Data frame of bibliographic records.
#' @param exclude_terms Character vector of terms to exclude.
#' @param exclude_fields Character vector of columns to inspect for exclusions.
#' @param field_scope Character scalar: `"all"`, `"title"`, `"abstract"`, `"title_abstract"`,
#'   `"author"`, `"source"`, or `"subject"`.
#' @param required_terms Optional character vector of positive terms when `field_scope != "all"`.
#' @param and_blocks Optional list of character vectors; when provided, each block must match
#'   at least one of its OR terms.
#' @return Filtered data frame.
#' @noRd
apply_query_post_filters <- function(df,
                                     exclude_terms = NULL,
                                     exclude_fields = c("TI", "AB", "DE"),
                                     field_scope = "all",
                                     required_terms = NULL,
                                     and_blocks = NULL) {
  if (!is.data.frame(df) || nrow(df) == 0L) return(df)

  # 1. Deterministic NOT exclusions across TI/AB/DE
  exc_vec <- bl_split_term_list(exclude_terms)
  if (length(exc_vec) > 0L) {
    cols <- intersect(exclude_fields, names(df))
    if (length(cols) > 0L) {
      combined <- apply(df[, cols, drop = FALSE], 1L, function(r) {
        paste(r[!is.na(r)], collapse = " ")
      })
      combined_norm <- bl_norm_ascii_lower(combined)
      patterns <- vapply(exc_vec, bl_term_to_regex, character(1L))
      patterns <- patterns[nzchar(patterns)]
      if (length(patterns) > 0L) {
        drop_mask <- rep(FALSE, nrow(df))
        for (pat in patterns) {
          drop_mask <- drop_mask | grepl(pat, combined_norm, perl = TRUE)
        }
        df <- df[!drop_mask, , drop = FALSE]
      }
    }
  }

  if (nrow(df) == 0L) {
    rownames(df) <- NULL
    return(df)
  }

  scope_cols <- switch(
    if (!is.null(field_scope)) field_scope else "all",
    title = "TI",
    abstract = "AB",
    title_abstract = c("TI", "AB"),
    author = "AU",
    source = "SO",
    subject = c("DE", "ID"),
    c("TI", "AB", "DE", "AU", "SO")
  )
  present_cols <- intersect(scope_cols, names(df))

  # 2. Multi-block AND enforcement (each block matches >= 1 OR term in target scope)
  if (!is.null(and_blocks) && is.list(and_blocks) && length(and_blocks) > 1L && length(present_cols) > 0L) {
    target_txt <- if (length(present_cols) == 1L) {
      bl_norm_ascii_lower(df[[present_cols[1L]]])
    } else {
      bl_norm_ascii_lower(apply(df[, present_cols, drop = FALSE], 1L, function(r) paste(r[!is.na(r)], collapse = " ")))
    }
    if (any(nzchar(target_txt))) {
      keep_all <- rep(TRUE, nrow(df))
      for (blk in and_blocks) {
        b_pats <- vapply(unique(as.character(blk)), bl_term_to_regex, character(1L))
        b_pats <- b_pats[nzchar(b_pats)]
        if (length(b_pats) == 0L) next
        blk_hit <- rep(FALSE, nrow(df))
        for (pat in b_pats) {
          blk_hit <- blk_hit | grepl(pat, target_txt, perl = TRUE)
        }
        keep_all <- keep_all & blk_hit
      }
      df <- df[keep_all, , drop = FALSE]
    }
  } else if (!is.null(field_scope) && !identical(field_scope, "all") &&
             !is.null(required_terms) && length(required_terms) > 0L &&
             length(present_cols) > 0L) {
    # 3. Single-block field scoping enforcement
    col_vals <- if (length(present_cols) == 1L) {
      bl_norm_ascii_lower(df[[present_cols[1L]]])
    } else {
      bl_norm_ascii_lower(apply(df[, present_cols, drop = FALSE], 1L, function(r) paste(r[!is.na(r)], collapse = " ")))
    }
    if (any(nzchar(col_vals))) {
      req_clean <- unlist(lapply(required_terms, function(t) {
        t <- gsub('^"|"$', "", trimws(t))
        if (grepl("\\b(AND|OR|NOT)\\b", t)) {
          bl_split_term_list(gsub("\\b(AND|OR|NOT)\\b", ";", t))
        } else {
          t
        }
      }))
      req_patterns <- vapply(unique(req_clean), bl_term_to_regex, character(1L))
      req_patterns <- req_patterns[nzchar(req_patterns)]
      if (length(req_patterns) > 0L) {
        keep_mask <- rep(FALSE, nrow(df))
        for (pat in req_patterns) {
          keep_mask <- keep_mask | grepl(pat, col_vals, perl = TRUE)
        }
        df <- df[keep_mask, , drop = FALSE]
      }
    }
  }

  rownames(df) <- NULL
  df
}
