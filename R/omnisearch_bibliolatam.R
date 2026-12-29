#' Unified Ibero-American Scientific Omnisearch
#'
#' Queries multiple Ibero-American bibliographic repositories (SciELO via Crossref API,
#' SPELL via Crossref ISSN catalog, Dialnet and TESEO via OpenAlex, and BDTD, Oasisbr,
#' and LA Referencia via VuFind API), supports structured boolean refinement
#' (`synonyms`, `exclude_terms`, `field`), optional cross-lingual PT/ES/EN expansion,
#' harmonizes metadata into canonical `bibliometrixDB` format, and performs automated
#' cross-database deduplication and metadata fusion via [merge_bibliolatam()].
#'
#' @param query Character. Unified search terms or query expression (e.g. `"inteligencia artificial"`).
#' @param sources Character vector. Databases to query. Defaults to `c("scielo", "bdtd", "oasisbr", "lareferencia")`.
#'   Supported choices: `"scielo"`, `"bdtd"`, `"oasisbr"`, `"lareferencia"`, `"dialnet"`, `"teseo"`, `"spell"`.
#' @param limit_per_source Integer. Maximum records to retrieve per database. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2020, 2024)` or single year `2022`. Default is `NULL`.
#' @param enrich_references Logical. If `TRUE`, retrieves full JATS XML for SciELO records
#'   and enriches the `CR` (Cited References) field. Default is `FALSE`.
#' @param deduplicate Logical. If `TRUE` (default), runs [merge_bibliolatam()] on the combined results
#'   to resolve duplicate DOIs and fuzzy titles, and fuse metadata tags.
#' @param progress Logical. If `TRUE` (default), prints progress status for each database queried.
#' @param timeout Numeric. Maximum seconds allowed per API request. Default is 30.
#' @param match_by Character vector. Matching criteria passed to [merge_bibliolatam()]:
#'   `"doi"` and/or `"title"`. Defaults to `c("doi", "title")`.
#' @param similarity_threshold Numeric between 0 and 1. Minimum normalized string similarity
#'   passed to [merge_bibliolatam()] for fuzzy title matching. Default is 0.90.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes Luso-Hispanic author names
#'   across all queried repositories via [normalize_authors()].
#' @param scielo_collections Character vector. SciELO national collections passed to
#'   [download_scielo_search()] (`"br"`, `"cl"`, `"es"`, `"cr"`, `"pe"`, `"uy"`, or `"all"`).
#'   Defaults to all six collections.
#' @param doc_types Character vector or `NULL`. Optional post-retrieval filter on Document Type (`DT`),
#'   e.g. `c("ARTICLE", "THESIS", "DISSERTATION")`. Default is `NULL` (keep all types).
#' @param languages Character vector or `NULL`. Optional post-retrieval filter on Language (`LA`),
#'   e.g. `c("PORTUGUESE", "SPANISH", "ENGLISH")`. Default is `NULL` (keep all languages).
#' @param require_doi Logical. If `TRUE`, retains only records carrying a non-empty `DI` field. Default is `FALSE`.
#' @param require_abstract Logical. If `TRUE`, retains only records carrying a non-empty `AB` field. Default is `FALSE`.
#' @param synonyms Optional character vector (or semicolon/comma-separated string) of OR synonyms.
#' @param exclude_terms Optional character vector (or semicolon/comma-separated string) of topics/terms to exclude (NOT).
#' @param field Character scalar. Field scope: `"all"` (default), `"title"`, `"abstract"`,
#'   `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @param expand_languages Logical. If `TRUE`, expands search terms across Portuguese, Spanish, and English.
#' @param expand_targets Character vector of languages for cross-lingual expansion (`"pt"`, `"es"`, `"en"`).
#' @param custom_expansions Optional character vector of user-edited expanded terms.
#' @param and_blocks Optional character vector of additional `AND` blocks (terms within a block separated by `;`, `,`, or `OR`).
#' @param openalex_api_key Optional OpenAlex API key passed to `download_dialnet()` and `download_teseo()`.
#' @param crossref_mailto Optional contact email for the Crossref Polite Pool.
#' @param spell_issns Optional character vector of ISSNs passed to [download_spell()].
#' @param bdtd_degree Character scalar degree filter passed to [download_bdtd()]: `"all"` (default),
#'   `"doctoralThesis"`, or `"masterThesis"`.
#' @param dialnet_type Character scalar work type filter passed to [download_dialnet()]: `"all"` (default),
#'   `"article"`, or `"article|review"`.
#' @param openalex_oa_only Logical. If `TRUE`, restricts Dialnet and TESEO queries via OpenAlex to
#'   Open Access records (`is_oa:true`). Default is `FALSE`.
#' @param progress_callback Optional function `function(value, message, detail)` invoked in real time
#'   during query compilation, per-source fetching, deduplication, and filtering. Default is `NULL`.
#' @return A data frame with class `c("bibliometrixDB", "data.frame")` containing the
#'   deduplicated and harmonized bibliographic records aggregated across the queried databases,
#'   with a `"search_audit"` attribute containing query, source telemetry, and deduplication counts.
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- omnisearch_bibliolatam(
#'     "energia solar",
#'     sources = c("scielo", "bdtd"),
#'     limit_per_source = 2L,
#'     progress = FALSE,
#'     timeout = 4
#'   )
#'   head(df[, c("AU", "TI", "PY", "DB")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
omnisearch_bibliolatam <- function(query,
                                   sources = c("scielo", "bdtd", "oasisbr", "lareferencia"),
                                   limit_per_source = 50L,
                                   years = NULL,
                                   enrich_references = FALSE,
                                   deduplicate = TRUE,
                                   progress = TRUE,
                                   timeout = 30,
                                   match_by = c("doi", "title"),
                                   similarity_threshold = 0.90,
                                   normalize_authors = TRUE,
                                   scielo_collections = c("br", "cl", "es", "cr", "pe", "uy"),
                                   doc_types = NULL,
                                   languages = NULL,
                                   require_doi = FALSE,
                                   require_abstract = FALSE,
                                   synonyms = NULL,
                                   exclude_terms = NULL,
                                   field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject"),
                                   expand_languages = FALSE,
                                   expand_targets = c("pt", "es", "en"),
                                   custom_expansions = NULL,
                                   and_blocks = NULL,
                                   openalex_api_key = getOption("bibliolatam.openalex_api_key", NULL),
                                   crossref_mailto = getOption("bibliolatam.crossref_mailto", "gabrielngama@gmail.com"),
                                   spell_issns = NULL,
                                   bdtd_degree = c("all", "doctoralThesis", "masterThesis"),
                                   dialnet_type = c("all", "article", "article|review"),
                                   openalex_oa_only = FALSE,
                                   progress_callback = NULL) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  limit_per_source <- as.integer(limit_per_source)
  if (is.na(limit_per_source) || limit_per_source <= 0L) {
    stop("O argumento 'limit_per_source' deve ser um inteiro positivo.", call. = FALSE)
  }

  if (!is.numeric(similarity_threshold) || length(similarity_threshold) != 1L ||
      is.na(similarity_threshold) || similarity_threshold <= 0 || similarity_threshold > 1) {
    stop("O argumento 'similarity_threshold' deve ser um numero entre 0 e 1.", call. = FALSE)
  }

  field <- match.arg(field)
  bdtd_degree <- match.arg(bdtd_degree)
  dialnet_type <- match.arg(dialnet_type)
  valid_match <- intersect(tolower(as.character(match_by)), c("doi", "title"))
  if (length(valid_match) == 0L) {
    valid_match <- c("doi", "title")
  }

  valid_sources <- c("scielo", "bdtd", "oasisbr", "lareferencia", "dialnet", "teseo", "spell")
  matched_sources <- intersect(tolower(sources), valid_sources)
  if (length(matched_sources) == 0L) {
    stop(sprintf("Nenhuma fonte valida especificada. Escolha entre: %s",
                 paste(valid_sources, collapse = ", ")), call. = FALSE)
  }

  bl_diag_start(
    query = query,
    sources = matched_sources,
    params = list(
      limit_per_source = limit_per_source,
      years = years,
      enrich_references = enrich_references,
      deduplicate = deduplicate,
      field = field,
      expand_languages = expand_languages,
      timeout = timeout,
      scielo_collections = scielo_collections,
      bdtd_degree = bdtd_degree,
      dialnet_type = dialnet_type,
      openalex_oa_only = openalex_oa_only,
      openalex_api_key = openalex_api_key
    )
  )

  emit_prog <- function(val, msg, detail = "", stage = "run", source = NULL, count = NULL, elapsed_sec = NULL, status = "info") {
    log_msg <- if (nzchar(detail)) paste0(msg, " | ", detail) else msg
    bl_diag_event(stage = stage, message = log_msg, source = source, count = count, elapsed_sec = elapsed_sec, status = status)
    if (is.function(progress_callback)) {
      meta <- list(stage = stage, source = source, status = status, count = count, elapsed_sec = elapsed_sec)
      tryCatch({
        if (length(formals(progress_callback)) >= 4L) {
          progress_callback(val, msg, detail, meta)
        } else {
          progress_callback(val, msg, detail)
        }
      }, error = function(e) NULL)
    }
  }

  has_and_blocks <- !is.null(and_blocks) && length(and_blocks) > 0L && any(nzchar(trimws(as.character(and_blocks))))
  has_structured <- length(bl_split_term_list(synonyms)) > 0L ||
    length(bl_split_term_list(exclude_terms)) > 0L ||
    isTRUE(expand_languages) ||
    length(bl_split_term_list(custom_expansions)) > 0L ||
    has_and_blocks ||
    grepl("\\b(AND|OR|NOT)\\b|^(TI|AU|SO|AB|DE):", query, ignore.case = FALSE) ||
    field != "all"

  emit_prog(
    0.05,
    "Preparando estrategia de busca",
    if (isTRUE(expand_languages)) "Compilando operadores booleanos e expansao trilingue..." else "Compilando consulta para os conectores...",
    stage = "query"
  )

  q_obj <- if (has_structured) {
    build_bibliolatam_query(
      query = query,
      synonyms = synonyms,
      exclude = exclude_terms,
      field = field,
      expand_languages = expand_languages,
      target_languages = expand_targets,
      custom_expansions = custom_expansions,
      and_blocks = and_blocks,
      use_api = TRUE,
      timeout = min(as.numeric(timeout), 10)
    )
  } else {
    NULL
  }

  # Fetch extra headroom when post-retrieval NOT exclusions, multi-block AND, or language filters are active
  has_lang_filter <- !is.null(languages) && length(languages) > 0L && any(toupper(trimws(as.character(languages))) != "ALL")
  has_multi_block <- !is.null(q_obj) && length(q_obj$blocks) > 1L
  fetch_limit <- if ((!is.null(q_obj) && (length(q_obj$exclude_terms) > 0L || has_multi_block)) || has_lang_filter) {
    min(as.integer(ceiling(limit_per_source * 1.6)), limit_per_source + 80L)
  } else {
    limit_per_source
  }

  results_list <- list()
  source_status <- list()
  queries_by_source <- list()
  n_srcs <- length(matched_sources)
  inner_prog <- isTRUE(progress) || is.function(progress_callback)

  for (idx in seq_along(matched_sources)) {
    src <- matched_sources[idx]
    src_start <- 0.08 + ((idx - 1L) / n_srcs) * 0.70
    src_end <- 0.08 + (idx / n_srcs) * 0.70

    if (isTRUE(progress)) {
      message(sprintf("[Omnisearch] Consultando fonte: %s...", toupper(src)))
    }
    emit_prog(
      src_start,
      sprintf("Consultando %s (%d/%d)", toupper(src), idx, n_srcs),
      sprintf("Conectando a API %s (ate %d registros)...", toupper(src), fetch_limit),
      stage = "fetch",
      source = src
    )

    backend_id <- if (src %in% c("scielo", "spell")) "crossref" else if (src %in% c("dialnet", "teseo")) "openalex" else "vufind"
    req_plan <- if (is.null(q_obj)) {
      list(query = query, queries = query, field = field)
    } else {
      compile_request_plan_for_backend(q_obj, backend_id)
    }
    q_for_src <- req_plan$query
    fld_for_src <- if (!is.null(req_plan$field)) req_plan$field else field
    queries_by_source[[src]] <- list(backend = backend_id, query = q_for_src, field = fld_for_src)

    t_start <- proc.time()[["elapsed"]]
    err_msg <- NULL

    df_src <- tryCatch(
      withCallingHandlers(
        switch(
          src,
          "scielo" = download_scielo_search(
            query = q_for_src,
            limit = fetch_limit,
            years = years,
            enrich_references = enrich_references,
            convert = TRUE,
            progress = inner_prog,
            normalize_authors = normalize_authors,
            timeout = timeout,
            collections = scielo_collections,
            field = fld_for_src,
            mailto = crossref_mailto
          ),
          "bdtd" = download_bdtd(
            query = q_for_src,
            limit = fetch_limit,
            years = years,
            convert = TRUE,
            progress = inner_prog,
            normalize_authors = normalize_authors,
            timeout = timeout,
            degree = bdtd_degree,
            field = fld_for_src
          ),
          "oasisbr" = download_oasisbr(
            query = q_for_src,
            limit = fetch_limit,
            years = years,
            convert = TRUE,
            progress = inner_prog,
            normalize_authors = normalize_authors,
            timeout = timeout,
            field = fld_for_src
          ),
          "lareferencia" = download_lareferencia(
            query = q_for_src,
            limit = fetch_limit,
            years = years,
            convert = TRUE,
            progress = inner_prog,
            normalize_authors = normalize_authors,
            timeout = timeout,
            field = fld_for_src
          ),
          "dialnet" = download_dialnet(
            query = q_for_src,
            limit = fetch_limit,
            years = years,
            api_key = openalex_api_key,
            convert = TRUE,
            progress = inner_prog,
            normalize_authors = normalize_authors,
            timeout = timeout,
            work_type = dialnet_type,
            open_access_only = isTRUE(openalex_oa_only),
            languages = languages,
            field = fld_for_src
          ),
          "teseo" = download_teseo(
            query = q_for_src,
            limit = fetch_limit,
            years = years,
            api_key = openalex_api_key,
            convert = TRUE,
            progress = inner_prog,
            normalize_authors = normalize_authors,
            timeout = timeout,
            open_access_only = isTRUE(openalex_oa_only),
            languages = languages,
            field = fld_for_src
          ),
          "spell" = download_spell(
            query = q_for_src,
            limit = fetch_limit,
            years = years,
            issns = spell_issns,
            convert = TRUE,
            progress = inner_prog,
            normalize_authors = normalize_authors,
            timeout = timeout,
            mailto = crossref_mailto,
            field = fld_for_src
          )
        ),
        message = function(m) {
          txt <- trimws(conditionMessage(m))
          if (nzchar(txt)) {
            bl_diag_event(stage = "fetch_detail", message = txt, source = src)
            if (is.function(progress_callback)) {
              meta_d <- list(stage = "fetch_detail", source = src, status = "info", count = NULL, elapsed_sec = NULL)
              tryCatch({
                if (length(formals(progress_callback)) >= 4L) {
                  progress_callback(
                    (src_start + src_end) / 2,
                    sprintf("Baixando %s (%d/%d)", toupper(src), idx, n_srcs),
                    txt,
                    meta_d
                  )
                } else {
                  progress_callback(
                    (src_start + src_end) / 2,
                    sprintf("Baixando %s (%d/%d)", toupper(src), idx, n_srcs),
                    txt
                  )
                }
              }, error = function(e) NULL)
            }
          }
          if (!isTRUE(progress)) {
            invokeRestart("muffleMessage")
          }
        }
      ),
      error = function(e) {
        err_msg <<- e$message
        warning(sprintf("[Omnisearch] Falha ao consultar %s: %s", toupper(src), e$message), call. = FALSE)
        data.frame()
      }
    )

    elapsed_sec <- round(proc.time()[["elapsed"]] - t_start, 2)

    if (is.data.frame(df_src) && nrow(df_src) > 0L) {
      # Apply per-source post-filter first when exclude_terms or language filters boosted fetch_limit
      if (!is.null(q_obj)) {
        df_src <- apply_query_post_filters(
          df = df_src,
          exclude_terms = q_obj$exclude_terms,
          field_scope = q_obj$field,
          required_terms = q_obj$positive_terms,
          and_blocks = q_obj$blocks
        )
      }
      if (isTRUE(has_lang_filter) && nrow(df_src) > 0L && "LA" %in% names(df_src)) {
        df_src <- apply_omnisearch_quality_filters(df = df_src, languages = languages)
      }
      if ((!is.null(q_obj) || isTRUE(has_lang_filter)) && nrow(df_src) > limit_per_source) {
        df_src <- df_src[seq_len(limit_per_source), , drop = FALSE]
      }

      if (nrow(df_src) > 0L) {
        results_list[[src]] <- df_src
        source_status[[src]] <- list(status = "ok", count = nrow(df_src), elapsed_sec = elapsed_sec, message = "")
        emit_prog(
          src_end,
          sprintf("Concluido %s (%d/%d)", toupper(src), idx, n_srcs),
          sprintf("%d registros recebidos em %ss", nrow(df_src), elapsed_sec),
          stage = "fetch_done",
          source = src,
          count = nrow(df_src),
          elapsed_sec = elapsed_sec,
          status = "ok"
        )
        if (isTRUE(progress)) {
          message(sprintf("[Omnisearch] %s retornou %d registros.", toupper(src), nrow(df_src)))
        }
      } else {
        source_status[[src]] <- list(status = "empty", count = 0L, elapsed_sec = elapsed_sec, message = "Filtered to 0")
        emit_prog(
          src_end,
          sprintf("Concluido %s (%d/%d)", toupper(src), idx, n_srcs),
          sprintf("0 registros apos filtros (%ss)", elapsed_sec),
          stage = "fetch_empty",
          source = src,
          count = 0L,
          elapsed_sec = elapsed_sec,
          status = "warn"
        )
      }
    } else {
      st <- if (!is.null(err_msg)) "error" else "empty"
      source_status[[src]] <- list(
        status = st,
        count = 0L,
        elapsed_sec = elapsed_sec,
        message = if (!is.null(err_msg)) err_msg else ""
      )
      if (!is.null(err_msg)) {
        emit_prog(
          src_end,
          sprintf("Erro em %s (%d/%d)", toupper(src), idx, n_srcs),
          sprintf("%s (%ss)", err_msg, elapsed_sec),
          stage = "fetch_error",
          source = src,
          count = 0L,
          elapsed_sec = elapsed_sec,
          status = "error"
        )
      } else {
        emit_prog(
          src_end,
          sprintf("Concluido %s (%d/%d)", toupper(src), idx, n_srcs),
          sprintf("Nenhum registro retornado (%ss)", elapsed_sec),
          stage = "fetch_empty",
          source = src,
          count = 0L,
          elapsed_sec = elapsed_sec,
          status = "warn"
        )
        if (isTRUE(progress)) {
          message(sprintf("[Omnisearch] %s nao retornou registros.", toupper(src)))
        }
      }
    }
  }

  audit_obj <- list(
    raw_query = query,
    boolean_string = if (!is.null(q_obj)) q_obj$boolean_string else query,
    field = field,
    expand_languages = isTRUE(expand_languages),
    expanded_terms = if (!is.null(q_obj)) q_obj$expanded_terms else character(0L),
    exclude_terms = if (!is.null(q_obj)) q_obj$exclude_terms else character(0L),
    sources_queried = matched_sources,
    queries_by_source = queries_by_source,
    source_status = source_status,
    raw_total = sum(vapply(results_list, nrow, integer(1L))),
    duplicates_removed = 0L
  )

  if (length(results_list) == 0L) {
    has_err <- any(vapply(source_status, function(x) identical(x$status, "error"), logical(1L)))
    bl_diag_finish(status = if (has_err) "error" else "empty", total_records = 0L)
    warning("Nenhum registro recuperado em nenhuma das fontes consultadas.", call. = FALSE)
    empty_df <- data.frame(
      TI = character(0L),
      AU = character(0L),
      SO = character(0L),
      PY = numeric(0L),
      DB = character(0L),
      stringsAsFactors = FALSE
    )
    class(empty_df) <- c("bibliometrixDB", "data.frame")
    attr(empty_df, "dbsource") <- "omnisearch"
    attr(empty_df, "search_audit") <- audit_obj
    return(empty_df)
  }

  if (isTRUE(deduplicate)) {
    emit_prog(
      0.82,
      "Deduplicando e fundindo metadados",
      sprintf("Processando %d registros brutos de %d fonte(s)...", audit_obj$raw_total, length(results_list)),
      stage = "dedup"
    )
    # Deduplicacao intra-fonte em cada repositorio antes da fusao cruzada (Achado #3)
    results_list <- lapply(results_list, function(d) {
      if (nrow(d) > 1L) {
        merge_bibliolatam(
          d,
          match_by = valid_match,
          similarity_threshold = similarity_threshold
        )
      } else {
        d
      }
    })

    if (length(results_list) == 1L) {
      out_df <- results_list[[1L]]
    } else {
      if (isTRUE(progress)) {
        message(sprintf("[Omnisearch] Executando deduplicacao e fusao de metadados em %d fontes...",
                        length(results_list)))
      }
      out_df <- Reduce(function(acc, item) {
        merge_bibliolatam(
          acc,
          item,
          match_by = valid_match,
          similarity_threshold = similarity_threshold
        )
      }, results_list)
    }
    audit_obj$duplicates_removed <- max(0L, audit_obj$raw_total - nrow(out_df))
  } else {
    all_cols <- unique(unlist(lapply(results_list, names)))
    aligned_list <- lapply(results_list, function(d) {
      missing_cols <- setdiff(all_cols, names(d))
      for (mc in missing_cols) {
        d[[mc]] <- NA_character_
      }
      d[, all_cols, drop = FALSE]
    })
    out_df <- do.call(rbind, aligned_list)
  }

  # Filtros opcionais de qualidade do corpus (pos-coleta)
  emit_prog(
    0.93,
    "Aplicando filtros de elegibilidade",
    sprintf("%d registros unicos (%d duplicatas removidas)...", nrow(out_df), audit_obj$duplicates_removed),
    stage = "filter"
  )
  out_df <- apply_omnisearch_quality_filters(
    df = out_df,
    doc_types = doc_types,
    languages = languages,
    require_doi = require_doi,
    require_abstract = require_abstract
  )

  has_err <- any(vapply(source_status, function(x) identical(x$status, "error"), logical(1L)))
  final_st <- if (has_err) "partial" else "ok"
  emit_prog(
    1.0,
    "Coleta concluida",
    sprintf("%d registros harmonizados prontos.", nrow(out_df)),
    stage = "done",
    count = nrow(out_df),
    status = final_st
  )
  bl_diag_finish(status = final_st, total_records = nrow(out_df))

  class(out_df) <- unique(c("bibliometrixDB", class(out_df)))
  attr(out_df, "dbsource") <- "omnisearch"
  attr(out_df, "search_audit") <- audit_obj
  out_df
}

#' Apply optional post-retrieval quality filters to Omnisearch output
#'
#' @param df Data frame returned by Omnisearch aggregation.
#' @param doc_types Optional character vector of allowed `DT` values.
#' @param languages Optional character vector of allowed `LA` values.
#' @param require_doi Logical. Require non-empty `DI`.
#' @param require_abstract Logical. Require non-empty `AB`.
#' @return Filtered data frame.
#' @noRd
apply_omnisearch_quality_filters <- function(df,
                                             doc_types = NULL,
                                             languages = NULL,
                                             require_doi = FALSE,
                                             require_abstract = FALSE) {
  if (!is.data.frame(df) || nrow(df) == 0L) {
    return(df)
  }

  if (!is.null(doc_types) && length(doc_types) > 0L && "DT" %in% names(df)) {
    allowed_dt <- toupper(trimws(as.character(doc_types)))
    allowed_dt <- allowed_dt[nzchar(allowed_dt) & allowed_dt != "ALL"]
    if (length(allowed_dt) > 0L) {
      df_dt <- toupper(trimws(as.character(df$DT)))
      df <- df[!is.na(df_dt) & df_dt %in% allowed_dt, , drop = FALSE]
    }
  }

  if (!is.null(languages) && length(languages) > 0L && "LA" %in% names(df) && nrow(df) > 0L) {
    allowed_la <- toupper(trimws(as.character(languages)))
    allowed_la <- allowed_la[nzchar(allowed_la) & allowed_la != "ALL"]
    if (length(allowed_la) > 0L) {
      df_la <- toupper(trimws(as.character(df$LA)))
      df <- df[!is.na(df_la) & df_la %in% allowed_la, , drop = FALSE]
    }
  }

  if (isTRUE(require_doi) && nrow(df) > 0L) {
    if ("DI" %in% names(df)) {
      di_vals <- trimws(as.character(df$DI))
      df <- df[!is.na(di_vals) & nzchar(di_vals) & toupper(di_vals) != "NA", , drop = FALSE]
    } else {
      df <- df[0L, , drop = FALSE]
    }
  }

  if (isTRUE(require_abstract) && nrow(df) > 0L) {
    if ("AB" %in% names(df)) {
      ab_vals <- trimws(as.character(df$AB))
      df <- df[!is.na(ab_vals) & nzchar(ab_vals) & toupper(ab_vals) != "NA", , drop = FALSE]
    } else {
      df <- df[0L, , drop = FALSE]
    }
  }

  rownames(df) <- NULL
  df
}
