#' Curated Trilingual Scientific Lexicon (PT / ES / EN) for Instant Fallback
#'
#' @noRd
BL_TRILINGUAL_LEXICON <- list(
  list(pt = "saude publica", es = "salud publica", en = "public health"),
  list(pt = "saude coletiva", es = "salud colectiva", en = "collective health"),
  list(pt = "inteligencia artificial", es = "inteligencia artificial", en = "artificial intelligence"),
  list(pt = "aprendizado de maquina", es = "aprendizaje automatico", en = "machine learning"),
  list(pt = "ciencia aberta", es = "ciencia abierta", en = "open science"),
  list(pt = "acesso aberto", es = "acceso abierto", en = "open access"),
  list(pt = "bibliometria", es = "bibliometria", en = "bibliometrics"),
  list(pt = "cientometria", es = "cienciometria", en = "scientometrics"),
  list(pt = "revisao sistematica", es = "revision sistematica", en = "systematic review"),
  list(pt = "mudancas climaticas", es = "cambio climatico", en = "climate change"),
  list(pt = "sustentabilidade", es = "sostenibilidad", en = "sustainability"),
  list(pt = "desenvolvimento sustentavel", es = "desarrollo sostenible", en = "sustainable development"),
  list(pt = "educacao superior", es = "educacion superior", en = "higher education"),
  list(pt = "ensino superior", es = "educacion superior", en = "higher education"),
  list(pt = "educacao basica", es = "educacion basica", en = "basic education"),
  list(pt = "politicas publicas", es = "politicas publicas", en = "public policy"),
  list(pt = "governanca corporativa", es = "gobierno corporativo", en = "corporate governance"),
  list(pt = "governanca", es = "gobernanza", en = "governance"),
  list(pt = "inovacao", es = "innovacion", en = "innovation"),
  list(pt = "empreendedorismo", es = "emprendimiento", en = "entrepreneurship"),
  list(pt = "pequenas e medias empresas", es = "pequenas y medianas empresas", en = "small and medium enterprises"),
  list(pt = "energia renovavel", es = "energia renovable", en = "renewable energy"),
  list(pt = "energia solar", es = "energia solar", en = "solar energy"),
  list(pt = "recursos hidricos", es = "recursos hidricos", en = "water resources"),
  list(pt = "biodiversidade", es = "biodiversidad", en = "biodiversity"),
  list(pt = "seguranca alimentar", es = "seguridad alimentaria", en = "food security"),
  list(pt = "saude mental", es = "salud mental", en = "mental health"),
  list(pt = "atencao primaria", es = "atencion primaria", en = "primary health care"),
  list(pt = "enfermagem", es = "enfermeria", en = "nursing"),
  list(pt = "epidemiologia", es = "epidemiologia", en = "epidemiology"),
  list(pt = "vacinacao", es = "vacunacion", en = "vaccination"),
  list(pt = "envelhecimento", es = "envejecimiento", en = "aging"),
  list(pt = "desigualdade social", es = "desigualdad social", en = "social inequality"),
  list(pt = "pobreza", es = "pobreza", en = "poverty"),
  list(pt = "direitos humanos", es = "derechos humanos", en = "human rights"),
  list(pt = "democracia", es = "democracia", en = "democracy"),
  list(pt = "administracao publica", es = "administracion publica", en = "public administration"),
  list(pt = "gestao do conhecimento", es = "gestion del conocimiento", en = "knowledge management"),
  list(pt = "transformacao digital", es = "transformacion digital", en = "digital transformation"),
  list(pt = "economia circular", es = "economia circular", en = "circular economy"),
  list(pt = "agricultura familiar", es = "agricultura familiar", en = "family farming"),
  list(pt = "meio ambiente", es = "medio ambiente", en = "environment"),
  list(pt = "amazonia", es = "amazonia", en = "amazon"),
  list(pt = "violencia contra a mulher", es = "violencia contra la mujer", en = "violence against women"),
  list(pt = "genero", es = "genero", en = "gender"),
  list(pt = "racismo", es = "racismo", en = "racism"),
  list(pt = "indigenas", es = "pueblos indigenas", en = "indigenous peoples"),
  list(pt = "contabilidade", es = "contabilidad", en = "accounting"),
  list(pt = "turismo", es = "turismo", en = "tourism"),
  list(pt = "comunicacao cientifica", es = "comunicacion cientifica", en = "scientific communication"),
  list(pt = "repositorios digitais", es = "repositorios digitales", en = "digital repositories"),
  list(pt = "dados abertos", es = "datos abiertos", en = "open data"),
  list(pt = "mineracao de dados", es = "mineria de datos", en = "data mining"),
  list(pt = "redes sociais", es = "redes sociales", en = "social networks"),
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
  tr <- suppressWarnings(iconv(x_chr, from = "", to = "ASCII//TRANSLIT"))
  tr[is.na(tr)] <- x_chr[is.na(tr)]
  tolower(trimws(gsub("\\s+", " ", tr)))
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

  # Try searching across pt, en, es until a clean entity match is found
  entity_id <- NULL
  for (search_lang in unique(c(target_languages, "en", "pt", "es"))) {
    search_url <- paste0(
      "https://www.wikidata.org/w/api.php?action=wbsearchentities",
      "&search=", utils::URLencode(term, reserved = TRUE),
      "&language=", search_lang,
      "&format=json&limit=2"
    )
    txt <- tryCatch(
      bl_http_get_text(search_url, timeout = timeout, retries = 0L),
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
    "https://www.wikidata.org/w/api.php?action=wbgetentities",
    "&ids=", utils::URLencode(entity_id, reserved = TRUE),
    "&languages=", langs_param,
    "&props=labels&format=json"
  )
  ent_txt <- tryCatch(
    bl_http_get_text(ent_url, timeout = timeout, retries = 0L),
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

  # Clean boolean connectors if a single query string was supplied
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

    # 1. Instant local lexicon match
    for (entry in BL_TRILINGUAL_LEXICON) {
      entry_vals <- bl_norm_ascii_lower(unlist(entry[c("pt", "es", "en")], use.names = FALSE))
      if (inp_norm %in% entry_vals) {
        lex_hits <- unlist(entry[valid_langs], use.names = FALSE)
        found <- c(found, lex_hits[nzchar(lex_hits)])
        sources_used <- c(sources_used, "lexicon")
        break
      }
    }

    # 2. Optional Wikidata resolution if lexicon yielded nothing new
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

    # Deduplicate preserving first-seen casing by normalized form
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
#' Combines core search terms, OR synonyms, optional cross-lingual expansion (PT/ES/EN),
#' NOT exclusion topics, and target field scope into a standardized `bibliolatam_query`
#' object with a PRISMA-ready canonical boolean string.
#'
#' @param query Character scalar. Main search expression or topic.
#' @param synonyms Optional character vector (or semicolon/comma-separated string) of OR synonyms.
#' @param exclude Optional character vector (or semicolon/comma-separated string) of terms to exclude (NOT).
#' @param field Character scalar. Field scope: `"all"` (default), `"title"`, `"author"`, or `"source"`.
#' @param expand_languages Logical. If `TRUE`, expands core terms across `target_languages`. Default is `FALSE`.
#' @param target_languages Character vector of languages for expansion (`"pt"`, `"es"`, `"en"`).
#' @param custom_expansions Optional character vector of pre-edited expanded terms (overrides automatic expansion lookup).
#' @param use_api Logical. Passed to [expand_query_multilingual()] when `expand_languages = TRUE`.
#' @param timeout Numeric. Timeout in seconds for optional API expansion lookup.
#' @return An S3 object of class `"bibliolatam_query"` containing parsed terms, exclusions,
#'   field scope, expanded terms, and the canonical `boolean_string`.
#' @export
#' @examples
#' q <- build_bibliolatam_query(
#'   query = "saude publica",
#'   synonyms = c("saude coletiva"),
#'   exclude = c("covid", "veterinaria"),
#'   expand_languages = TRUE,
#'   use_api = FALSE
#' )
#' q$boolean_string
build_bibliolatam_query <- function(query,
                                    synonyms = NULL,
                                    exclude = NULL,
                                    field = c("all", "title", "author", "source"),
                                    expand_languages = FALSE,
                                    target_languages = c("pt", "es", "en"),
                                    custom_expansions = NULL,
                                    use_api = TRUE,
                                    timeout = 8) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  field <- match.arg(field)
  q_clean <- trimws(query)

  syn_vec <- bl_split_term_list(synonyms)
  exc_vec <- bl_split_term_list(exclude)

  exp_vec <- character(0L)
  exp_source <- "none"
  if (!is.null(custom_expansions) && length(custom_expansions) > 0L) {
    exp_vec <- bl_split_term_list(custom_expansions)
    exp_source <- "custom"
  } else if (isTRUE(expand_languages)) {
    exp_res <- expand_query_multilingual(
      terms = c(q_clean, syn_vec),
      target_languages = target_languages,
      use_api = use_api,
      timeout = timeout
    )
    exp_vec <- exp_res$expanded_terms
    exp_source <- exp_res$source
  }

  # Combine main query + synonyms + expansions without normalized duplicates
  core_pool <- unique(c(q_clean, syn_vec, exp_vec))
  core_norm <- bl_norm_ascii_lower(core_pool)
  core_pool <- core_pool[!duplicated(core_norm) & nzchar(core_norm)]

  quote_term <- function(t) {
    t <- trimws(t)
    if (grepl("\\s", t) && !grepl('^".*"$', t) && !grepl("\\b(AND|OR|NOT)\\b", t)) {
      paste0('"', t, '"')
    } else {
      t
    }
  }

  if (length(core_pool) == 1L) {
    pos_expr <- quote_term(core_pool[1L])
  } else {
    pos_expr <- paste0("(", paste(vapply(core_pool, quote_term, character(1L)), collapse = " OR "), ")")
  }

  field_prefix <- switch(
    field,
    title = "TI:",
    author = "AU:",
    source = "SO:",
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

  pos_terms <- q_obj$positive_terms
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
    # Crossref ?query= does not reliably support NOT operators; send positive terms
    # and enforce NOT + field scoping deterministically in apply_query_post_filters()
    pos_clean <- unique(gsub('"', "", pos_terms, fixed = TRUE))
    return(paste(pos_clean, collapse = " "))
  }

  if (backend == "vufind") {
    pos_part <- if (length(pos_terms) == 1L) {
      pos_terms[1L]
    } else {
      paste0("(", paste(vapply(pos_terms, fmt_phrase, character(1L)), collapse = " OR "), ")")
    }
    if (length(exc_terms) > 0L) {
      neg_part <- paste(vapply(exc_terms, fmt_phrase, character(1L)), collapse = " OR ")
      return(paste0(pos_part, " NOT (", neg_part, ")"))
    }
    return(pos_part)
  }

  # OpenAlex boolean search syntax
  pos_part <- if (length(pos_terms) == 1L) {
    pos_terms[1L]
  } else {
    paste0("(", paste(vapply(pos_terms, fmt_phrase, character(1L)), collapse = " OR "), ")")
  }
  if (length(exc_terms) > 0L) {
    neg_part <- paste(vapply(exc_terms, fmt_phrase, character(1L)), collapse = " OR ")
    return(paste0(pos_part, " NOT (", neg_part, ")"))
  }
  pos_part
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

#' Deterministically Enforce Exclusion Terms and Field Scoping Post-Retrieval
#'
#' @param df Data frame of bibliographic records.
#' @param exclude_terms Character vector of terms to exclude.
#' @param exclude_fields Character vector of columns to inspect for exclusions.
#' @param field_scope Character scalar: `"all"`, `"title"`, `"author"`, or `"source"`.
#' @param required_terms Optional character vector of positive terms when `field_scope != "all"`.
#' @return Filtered data frame.
#' @noRd
apply_query_post_filters <- function(df,
                                     exclude_terms = NULL,
                                     exclude_fields = c("TI", "AB", "DE"),
                                     field_scope = "all",
                                     required_terms = NULL) {
  if (!is.data.frame(df) || nrow(df) == 0L) return(df)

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

  if (nrow(df) > 0L && !is.null(field_scope) && field_scope %in% c("title", "author", "source") &&
      !is.null(required_terms) && length(required_terms) > 0L) {
    target_col <- switch(field_scope, title = "TI", author = "AU", source = "SO")
    if (target_col %in% names(df)) {
      col_vals <- bl_norm_ascii_lower(df[[target_col]])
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
  }

  rownames(df) <- NULL
  df
}
