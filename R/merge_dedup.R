# ==============================================================================
# Deduplication Candidate Indexing, Unified Guardrails & Pair Resolution
# ==============================================================================

#' Retrieve Available Candidate Indices Compatible with +-1 Publication Year
#'
#' @param p1 Integer publication year of record `i` (or `NA_integer_`).
#' @param year_index Precomputed year bucket index from `build_year_bucket_index()`.
#' @param available_mask Logical vector marking unconsumed rows in target corpus.
#' @param min_idx Integer lower bound (`i` for intra-source self-join, `0L` cross-source).
#' @return Sorted integer vector of surviving candidate row indices.
#' @noRd
get_year_candidates <- function(p1, year_index, available_mask, min_idx = 0L) {
  if (is.na(p1)) {
    if (min_idx > 0L) {
      return(which(available_mask & (seq_len(year_index$n) > min_idx)))
    }
    return(which(available_mask))
  }

  idx <- c(
    year_index$buckets[[as.character(p1 - 1L)]],
    year_index$buckets[[as.character(p1)]],
    year_index$buckets[[as.character(p1 + 1L)]],
    year_index$na_idx
  )
  if (length(idx) == 0L) return(integer(0L))
  idx <- idx[available_mask[idx]]
  if (min_idx > 0L) idx <- idx[idx > min_idx]
  if (length(idx) <= 1L) return(idx)
  sort.int(unique(idx))
}

#' Apply Unified Anti-False-Positive Merge Guardrails
#'
#' Centralizes DOI conflict veto (with safe separator-variant exception),
#' normalized document-type incompatibility (`THESIS`/`DISSERTATION` vs `ARTICLE`),
#' publication year window (`+- 1`), series/part/sequel protection, and optional
#' cross-lingual `PT <-> ES` cognate blocking.
#'
#' @param i Integer row index in `ctx1`.
#' @param cand_indices Integer vector of candidate row indices in `ctx2`.
#' @param ctx1 Precomputed merge context for dataset 1.
#' @param ctx2 Precomputed merge context for dataset 2 (defaults to `ctx1`).
#' @param check_pt_es Logical; whether to apply `PT <-> ES` cognate collision guard.
#' @return Integer vector of surviving candidate indices in `ctx2`.
#' @noRd
apply_merge_guardrails <- function(i,
                                   cand_indices,
                                   ctx1,
                                   ctx2 = ctx1,
                                   check_pt_es = TRUE) {
  if (length(cand_indices) == 0L) return(integer(0L))

  # 1. Explicit distinct DOI conflict veto (allows safe separator variants)
  d1 <- ctx1$dois[i]
  if (!is.na(d1) && nzchar(d1)) {
    cand_d2 <- ctx2$dois[cand_indices]
    doi_conflict <- !is.na(cand_d2) & nzchar(cand_d2) & cand_d2 != d1
    if (any(doi_conflict)) {
      same_core <- which(doi_conflict & ctx2$dois_core[cand_indices] == ctx1$dois_core[i])
      for (cp in same_core) {
        if (is_doi_separator_variant(d1, cand_d2[cp])) {
          doi_conflict[cp] <- FALSE
        }
      }
      cand_indices <- cand_indices[!doi_conflict]
      if (length(cand_indices) == 0L) return(integer(0L))
    }
  }

  # 2. Document Type (DT) incompatibility (normalized THESIS/DISSERTATION vs ARTICLE)
  t_doc1 <- ctx1$dt[i]
  if (!is.na(t_doc1) && nzchar(t_doc1)) {
    is_thesis_1 <- t_doc1 %in% c("THESIS", "DISSERTATION")
    is_article_1 <- t_doc1 %in% c("ARTICLE", "JOURNAL ARTICLE", "JOURNAL")
    if (is_thesis_1 || is_article_1) {
      cand_dt2 <- ctx2$dt[cand_indices]
      cand_is_thesis_2 <- cand_dt2 %in% c("THESIS", "DISSERTATION")
      cand_is_article_2 <- cand_dt2 %in% c("ARTICLE", "JOURNAL ARTICLE", "JOURNAL")
      dt_incompatible <- (is_thesis_1 & cand_is_article_2) | (is_article_1 & cand_is_thesis_2)
      cand_indices <- cand_indices[!dt_incompatible]
      if (length(cand_indices) == 0L) return(integer(0L))
    }
  }

  # 3. Publication year tolerance (+- 1 year)
  p1 <- ctx1$py[i]
  if (!is.na(p1)) {
    cand_p2 <- ctx2$py[cand_indices]
    valid_year <- is.na(cand_p2) | abs(cand_p2 - p1) <= 1L
    cand_indices <- cand_indices[valid_year]
    if (length(cand_indices) == 0L) return(integer(0L))
  }

  # 4. Series / Part / Sequel guardrail
  part1 <- ctx1$parts[i]
  cand_parts2 <- ctx2$parts[cand_indices]
  both_diff <- !is.na(part1) & !is.na(cand_parts2) & part1 != cand_parts2
  is_sequel_1 <- !is.na(part1) && grepl("_(2|3|4|5|6|7|8|9|10)$", part1)
  seq_disc_1 <- is_sequel_1 & is.na(cand_parts2)
  seq_disc_2 <- is.na(part1) & !is.na(cand_parts2) & grepl("_(2|3|4|5|6|7|8|9|10)$", cand_parts2)
  cand_indices <- cand_indices[!both_diff & !seq_disc_1 & !seq_disc_2]
  if (length(cand_indices) == 0L) return(integer(0L))

  # 5. Cross-lingual PT <-> ES cognate guard (without shared DOI)
  if (isTRUE(check_pt_es)) {
    l1 <- ctx1$langs[i]
    if (!is.na(l1)) {
      cand_l2 <- ctx2$langs[cand_indices]
      pt_es_conflict <- !is.na(cand_l2) & cand_l2 != l1 & ctx2$titles[cand_indices] != ctx1$titles[i]
      cand_indices <- cand_indices[!pt_es_conflict]
    }
  }

  cand_indices
}

#' Resolve Duplicate Record Pairs (Intra-Source or Cross-Source)
#'
#' Runs three staged matching passes using hash-based DOI lookup, year-bucketed
#' fuzzy/bilingual title matching with unified guardrails, and hash-based
#' structural `(VL, BP) + SO >= 0.90 + AU` matching for translated non-DOI editions.
#'
#' @param df1 First bibliographic data frame.
#' @param ctx1 Precomputed merge context for `df1`.
#' @param df2 Optional second bibliographic data frame (`NULL` for intra-source dedup).
#' @param ctx2 Optional precomputed merge context for `df2`.
#' @param match_by Character vector: `"doi"` and/or `"title"`.
#' @param similarity_threshold Numeric minimum normalized title similarity.
#' @return List containing `matched_pairs`, `consumed`, and telemetry counters.
#' @noRd
resolve_duplicate_pairs <- function(df1,
                                    ctx1,
                                    df2 = NULL,
                                    ctx2 = NULL,
                                    match_by = c("doi", "title"),
                                    similarity_threshold = 0.90) {
  self_mode <- is.null(df2)
  if (self_mode) {
    df2 <- df1
    ctx2 <- ctx1
  }

  n1 <- ctx1$n
  n2 <- ctx2$n
  matched_pairs <- list()
  consumed <- logical(n2)
  matched_in_1 <- logical(n1)

  # Stage 1: Exact DOI matching via O(1) hash bucket lookup
  if ("doi" %in% match_by) {
    valid_doi_j <- which(!is.na(ctx2$dois) & nzchar(ctx2$dois))
    if (length(valid_doi_j) > 0L) {
      doi_buckets <- split(valid_doi_j, ctx2$dois[valid_doi_j])
      limit_i <- if (self_mode) n1 - 1L else n1
      for (i in seq_len(limit_i)) {
        if (self_mode && consumed[i]) next
        d1 <- ctx1$dois[i]
        if (is.na(d1) || !nzchar(d1)) next
        pos <- doi_buckets[[d1]]
        if (is.null(pos) || length(pos) == 0L) next
        pos <- if (self_mode) pos[pos > i & !consumed[pos]] else pos[!consumed[pos]]
        if (length(pos) == 0L) next

        if (self_mode) {
          for (j in pos) {
            matched_pairs[[length(matched_pairs) + 1L]] <- c(i, j)
            consumed[j] <- TRUE
          }
        } else {
          j <- pos[1L]
          matched_pairs[[length(matched_pairs) + 1L]] <- c(i, j)
          consumed[j] <- TRUE
          matched_in_1[i] <- TRUE
        }
      }
    }
  }
  doi_matches_count <- length(matched_pairs)

  # Stage 2: Fuzzy and bilingual title matching with year-bucket indexing
  candidates_before_len <- 0L
  pruned_by_len <- 0L
  total_cartesian_len_pruned <- 0L

  if ("title" %in% match_by) {
    active_i <- if (self_mode) {
      seq_len(max(0L, n1 - 1L))
    } else {
      which(!matched_in_1)
    }

    if (!self_mode && similarity_threshold > 0 && length(active_i) > 0L) {
      t2_lens <- ctx2$titles_lens
      for (i_l in active_i) {
        l1_i <- ctx1$titles_lens[i_l]
        if (!is.na(l1_i) && l1_i >= 15L) {
          min_l_i <- ceiling(l1_i * similarity_threshold)
          max_l_i <- floor(l1_i / similarity_threshold)
          total_cartesian_len_pruned <- total_cartesian_len_pruned +
            sum(t2_lens < min_l_i | t2_lens > max_l_i, na.rm = TRUE)
        }
      }
    }

    for (i in active_i) {
      if (self_mode && consumed[i]) next
      t1 <- ctx1$titles[i]
      t1_len <- ctx1$titles_lens[i]
      if (!nzchar(t1) || t1_len < 15L) next

      cand_indices <- get_year_candidates(
        p1 = ctx1$py[i],
        year_index = ctx2$year_index,
        available_mask = !consumed,
        min_idx = if (self_mode) i else 0L
      )
      if (length(cand_indices) == 0L) next

      cand_indices <- apply_merge_guardrails(
        i = i,
        cand_indices = cand_indices,
        ctx1 = ctx1,
        ctx2 = ctx2,
        check_pt_es = TRUE
      )
      if (length(cand_indices) == 0L) next

      # Length-bound filter (rescuing bilingual concatenated titles)
      candidates_before_len <- candidates_before_len + length(cand_indices)
      if (similarity_threshold > 0) {
        min_len <- ceiling(t1_len * similarity_threshold)
        max_len <- floor(t1_len / similarity_threshold)
        cand_lens <- ctx2$titles_lens[cand_indices]
        valid_len <- cand_lens >= min_len & cand_lens <= max_len
        if (ctx1$has_seg[i] || any(ctx2$has_seg[cand_indices])) {
          s1_lens <- if (ctx1$has_seg[i]) c(t1_len, nchar(ctx1$segs[[i]])) else t1_len
          for (k in which(!valid_len)) {
            c_idx <- cand_indices[k]
            if (!ctx1$has_seg[i] && !ctx2$has_seg[c_idx]) next
            s2_lens <- if (ctx2$has_seg[c_idx]) c(cand_lens[k], nchar(ctx2$segs[[c_idx]])) else cand_lens[k]
            ok_seg <- FALSE
            for (l_seg in s1_lens) {
              if (any(s2_lens >= ceiling(l_seg * similarity_threshold) & s2_lens <= floor(l_seg / similarity_threshold))) {
                ok_seg <- TRUE
                break
              }
            }
            if (ok_seg) valid_len[k] <- TRUE
          }
        }
        pruned_by_len <- pruned_by_len + sum(!valid_len)
        cand_indices <- cand_indices[valid_len]
        if (length(cand_indices) == 0L) next
      }

      cand_titles <- ctx2$titles[cand_indices]
      sn1 <- ctx1$au_surnames[[i]]

      # Exact normalized title fast-path
      exact_match_pos <- which(cand_titles == t1)
      if (length(exact_match_pos) > 0L) {
        ex_cands <- cand_indices[exact_match_pos]
        if (length(sn1) > 0L) {
          ok_ex <- vapply(ex_cands, function(c_idx) {
            sn2 <- ctx2$au_surnames[[c_idx]]
            length(sn2) == 0L || surnames_compatible(sn1, sn2)
          }, logical(1L))
          ex_cands <- ex_cands[ok_ex]
        }
        if (length(ex_cands) > 0L) {
          if (length(ex_cands) > 1L && length(sn1) > 0L) {
            has_au <- vapply(ex_cands, function(c_idx) length(ctx2$au_surnames[[c_idx]]) > 0L, logical(1L))
            if (any(has_au)) ex_cands <- ex_cands[has_au]
          }
          target_j <- ex_cands[1L]
          matched_pairs[[length(matched_pairs) + 1L]] <- c(i, target_j)
          consumed[target_j] <- TRUE
          if (!self_mode) matched_in_1[i] <- TRUE
          next
        }
        cand_indices <- cand_indices[-exact_match_pos]
        if (length(cand_indices) == 0L) next
        cand_titles <- ctx2$titles[cand_indices]
      }

      # Content-word canopy (inverted hash index for large candidate sets)
      if (length(cand_indices) > 15L) {
        sig_words <- unique(unlist(regmatches(t1, gregexpr("[a-z0-9]{4,}", t1))))
        if (length(sig_words) > 0L) {
          if (length(cand_indices) > 250L && !is.null(ctx2$word_index)) {
            hit_lists <- mget(sig_words, envir = ctx2$word_index, ifnotfound = list(integer(0L)))
            hits <- unique(unlist(hit_lists, use.names = FALSE))
            keep_mask <- cand_indices %in% hits
            cand_indices <- cand_indices[keep_mask]
          } else {
            shared_term <- logical(length(cand_indices))
            for (w in sig_words) {
              shared_term <- shared_term | grepl(w, cand_titles, fixed = TRUE)
            }
            cand_indices <- cand_indices[shared_term]
          }
          if (length(cand_indices) == 0L) next
          cand_titles <- ctx2$titles[cand_indices]
        }
      }

      # Author surname compatibility
      if (length(sn1) > 0L && length(cand_indices) > 0L) {
        valid_authors <- vapply(cand_indices, function(c_idx) {
          sn2 <- ctx2$au_surnames[[c_idx]]
          length(sn2) == 0L || surnames_compatible(sn1, sn2)
        }, logical(1L))
        cand_indices <- cand_indices[valid_authors]
        if (length(cand_indices) == 0L) next
        cand_titles <- ctx2$titles[cand_indices]
      }

      # Normalized Levenshtein similarity + bilingual segment boost
      dists <- utils::adist(t1, cand_titles)[1, ]
      max_lens <- pmax(t1_len, ctx2$titles_lens[cand_indices])
      sims <- 1 - (dists / max_lens)
      if (ctx1$has_seg[i] || any(ctx2$has_seg[cand_indices])) {
        for (k in seq_along(cand_indices)) {
          c_idx <- cand_indices[k]
          if (ctx1$has_seg[i] || ctx2$has_seg[c_idx]) {
            b_sim <- bilingual_title_sim(t1, ctx1$segs[[i]], cand_titles[k], ctx2$segs[[c_idx]])
            if (b_sim > sims[k]) sims[k] <- b_sim
          }
        }
      }

      best_idx <- which.max(sims)
      if (length(best_idx) > 0L) {
        max_sim <- sims[best_idx]
        c_idx <- cand_indices[best_idx]

        eff_thresh <- similarity_threshold
        if (length(sn1) == 0L || length(ctx2$au_surnames[[c_idx]]) == 0L) {
          eff_thresh <- max(eff_thresh, 0.95)
        }

        if (max_sim >= eff_thresh) {
          matched_pairs[[length(matched_pairs) + 1L]] <- c(i, c_idx)
          consumed[c_idx] <- TRUE
          if (!self_mode) matched_in_1[i] <- TRUE
        }
      }
    }
  }
  title_matches_count <- length(matched_pairs) - doi_matches_count

  # Stage 3: Structural fallback (SO >= 0.90 + VL + BP + PY +- 1 + AU) via hash lookup
  structural_matches_count <- 0L
  has_loc_cols <- all(c("SO", "VL", "BP") %in% names(df1)) &&
    all(c("SO", "VL", "BP") %in% names(df2))
  if ("title" %in% match_by && has_loc_cols && any(!consumed)) {
    active_s <- if (self_mode) seq_len(max(0L, n1 - 1L)) else which(!matched_in_1)
    if (length(active_s) > 0L) {
      so1_norm <- normalize_title_str(df1$SO)
      so2_norm <- if (self_mode) so1_norm else normalize_title_str(df2$SO)
      vl1_clean <- clean_bib_locator(df1$VL)
      vl2_clean <- if (self_mode) vl1_clean else clean_bib_locator(df2$VL)
      bp1_clean <- clean_bib_locator(df1$BP)
      bp2_clean <- if (self_mode) bp1_clean else clean_bib_locator(df2$BP)

      valid_loc_j <- which(!consumed & !is.na(vl2_clean) & !is.na(bp2_clean) & nchar(so2_norm) >= 5L)
      if (length(valid_loc_j) > 0L) {
        loc_keys2 <- paste(vl2_clean[valid_loc_j], bp2_clean[valid_loc_j], sep = "|")
        loc_buckets <- split(valid_loc_j, loc_keys2)

        for (i in active_s) {
          if (self_mode && consumed[i]) next
          if (is.na(vl1_clean[i]) || is.na(bp1_clean[i]) || nchar(so1_norm[i]) < 5L) next
          sn1 <- ctx1$au_surnames[[i]]
          if (length(sn1) == 0L) next

          key_i <- paste(vl1_clean[i], bp1_clean[i], sep = "|")
          cand_indices <- loc_buckets[[key_i]]
          if (is.null(cand_indices) || length(cand_indices) == 0L) next
          cand_indices <- if (self_mode) {
            cand_indices[cand_indices > i & !consumed[cand_indices]]
          } else {
            cand_indices[!consumed[cand_indices]]
          }
          if (length(cand_indices) == 0L) next

          cand_indices <- apply_merge_guardrails(
            i = i,
            cand_indices = cand_indices,
            ctx1 = ctx1,
            ctx2 = ctx2,
            check_pt_es = FALSE
          )
          if (length(cand_indices) == 0L) next

          ok_au <- vapply(cand_indices, function(c_idx) {
            sn2 <- ctx2$au_surnames[[c_idx]]
            length(sn2) > 0L && surnames_compatible(sn1, sn2)
          }, logical(1L))
          cand_indices <- cand_indices[ok_au]
          if (length(cand_indices) == 0L) next

          so_dists <- utils::adist(so1_norm[i], so2_norm[cand_indices])[1, ]
          so_sims <- 1 - (so_dists / pmax(nchar(so1_norm[i]), nchar(so2_norm[cand_indices])))
          best_so <- which.max(so_sims)
          if (length(best_so) > 0L && so_sims[best_so] >= 0.90) {
            target_j <- cand_indices[best_so]
            matched_pairs[[length(matched_pairs) + 1L]] <- c(i, target_j)
            consumed[target_j] <- TRUE
            structural_matches_count <- structural_matches_count + 1L
          }
        }
      }
    }
  }

  list(
    matched_pairs = matched_pairs,
    consumed = consumed,
    doi_duplicates = doi_matches_count,
    title_duplicates = title_matches_count,
    structural_duplicates = structural_matches_count,
    total_duplicates = length(matched_pairs),
    candidates_before_len = candidates_before_len,
    length_bound_pruned = pruned_by_len,
    cartesian_length_bound_pruned = total_cartesian_len_pruned
  )
}
