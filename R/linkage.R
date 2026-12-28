# Reusable geographic linkage and village-to-GP aggregation primitives
# for in-rolls repositories.

normalize_geo_name <- function(x) {
  out <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  out <- stringi::stri_trans_tolower(out)
  out <- gsub("[[:punct:]]", " ", out)
  out <- gsub("\\s+", " ", out)
  trimws(out)
}

extract_numeric_tokens <- function(x) {
  ascii <- stringi::stri_trans_general(as.character(x), "Devanagari-Latin")
  vapply(
    regmatches(ascii, gregexpr("[0-9]+", ascii)),
    function(toks) if (length(toks) == 0L) "" else paste(toks, collapse = "-"),
    character(1)
  )
}

# Match source GP rows to target LGD GP rows within exact (district_key, block_key).
# Emits typed edges with method, Jaro distance, runner-up margins in both directions,
# and numeric-sequence agreement (e.g., "GP 45" never fuzzy-matches "GP 44").
match_gram_panchayats <- function(source_df, target_df, max_jaro = 0.15) {
  req_src <- c("source_id", "district_key", "block_key", "gp_name")
  req_tgt <- c("lgd_gp_code", "district_key", "block_key", "gp_name")
  stopifnot(all(req_src %in% names(source_df)), all(req_tgt %in% names(target_df)))
  stopifnot(!anyDuplicated(source_df$source_id), !anyDuplicated(target_df$lgd_gp_code))

  src <- dplyr::mutate(
    source_df,
    gp_norm = normalize_geo_name(gp_name),
    gp_nums = extract_numeric_tokens(gp_name),
    stratum = paste(district_key, block_key, sep = "||")
  )
  tgt <- dplyr::mutate(
    target_df,
    gp_norm = normalize_geo_name(gp_name),
    gp_nums = extract_numeric_tokens(gp_name),
    stratum = paste(district_key, block_key, sep = "||")
  )

  strata <- sort(unique(src$stratum))
  out <- vector("list", length(strata))

  for (idx in seq_along(strata)) {
    st <- strata[idx]
    a <- src[src$stratum == st, , drop = FALSE]
    b <- tgt[tgt$stratum == st, , drop = FALSE]

    if (nrow(b) == 0L) {
      out[[idx]] <- tibble::tibble(
        source_id = a$source_id,
        lgd_gp_code = NA_character_,
        link_method = "unmatched_no_block_candidates",
        jaro_distance = NA_real_,
        source_margin = NA_real_,
        target_margin = NA_real_,
        is_accepted = FALSE
      )
      next
    }

    dmat <- stringdist::stringdistmatrix(a$gp_norm, b$gp_norm, method = "jw", p = 0)
    # Disallow conflicting numeric sequences when both names carry numbers.
    both_num <- outer(a$gp_nums != "", b$gp_nums != "", "&")
    num_mismatch <- both_num & outer(a$gp_nums, b$gp_nums, "!=")
    dmat[num_mismatch] <- Inf

    src_best_d <- apply(dmat, 1L, min)
    src_second_d <- apply(dmat, 1L, function(r) {
      s <- sort(r)
      if (length(s) >= 2L) s[2L] else Inf
    })
    src_best_n <- rowSums(dmat == src_best_d)
    src_best_j <- max.col(-dmat, ties.method = "first")
    src_best_j[src_best_n != 1L | !is.finite(src_best_d)] <- NA_integer_

    tgt_best_d <- apply(dmat, 2L, min)
    tgt_second_d <- apply(dmat, 2L, function(col) {
      s <- sort(col)
      if (length(s) >= 2L) s[2L] else Inf
    })
    tgt_best_n <- colSums(dmat == rep(tgt_best_d, each = nrow(a)))
    tgt_best_i <- max.col(-t(dmat), ties.method = "first")
    tgt_best_i[tgt_best_n != 1L | !is.finite(tgt_best_d)] <- NA_integer_

    n_a <- nrow(a)
    valid_j <- !is.na(src_best_j)
    matched_code <- rep(NA_character_, n_a)
    matched_code[valid_j] <- b$lgd_gp_code[src_best_j[valid_j]]

    s_margin <- ifelse(is.finite(src_second_d) & is.finite(src_best_d), src_second_d - src_best_d, NA_real_)
    s_margin[src_best_n > 1L & is.finite(src_best_d)] <- 0

    t_margin <- rep(NA_real_, n_a)
    t_margin[valid_j] <- ifelse(
      is.finite(tgt_second_d[src_best_j[valid_j]]) & is.finite(tgt_best_d[src_best_j[valid_j]]),
      tgt_second_d[src_best_j[valid_j]] - tgt_best_d[src_best_j[valid_j]],
      NA_real_
    )

    is_mutual <- rep(FALSE, n_a)
    is_mutual[valid_j] <- (tgt_best_i[src_best_j[valid_j]] == seq_len(n_a)[valid_j]) &
      (tgt_best_n[src_best_j[valid_j]] == 1L)

    is_exact <- rep(FALSE, n_a)
    is_exact[valid_j] <- a$gp_norm[valid_j] == b$gp_norm[src_best_j[valid_j]]

    method <- rep("rejected_above_threshold", n_a)
    accepted <- rep(FALSE, n_a)

    ok_mutual <- valid_j & is_mutual & (src_best_d <= max_jaro)
    method[valid_j & !is_mutual & (src_best_d <= max_jaro)] <- "rejected_not_mutual_nearest"
    method[ok_mutual & !is_exact] <- "mutual_nearest_jaro"
    accepted[ok_mutual & !is_exact] <- TRUE
    method[ok_mutual & is_exact] <- "exact_name_within_block"
    accepted[ok_mutual & is_exact] <- TRUE
    method[src_best_n > 1L & is.finite(src_best_d)] <- "rejected_source_tie"
    method[!is.finite(src_best_d)] <- "rejected_numeric_conflict"

    jaro_out <- ifelse(is.finite(src_best_d), src_best_d, NA_real_)
    jaro_out[ok_mutual & is_exact] <- 0
    matched_code[!valid_j] <- NA_character_

    out[[idx]] <- tibble::tibble(
      source_id = a$source_id,
      lgd_gp_code = matched_code,
      link_method = method,
      jaro_distance = jaro_out,
      source_margin = s_margin,
      target_margin = t_margin,
      is_accepted = accepted
    )
  }

  dplyr::bind_rows(out) |>
    dplyr::arrange(source_id)
}

# Standard village-to-GP aggregation contracts (never coerce all-NA to 0).
sum_or_na <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  sum(x, na.rm = TRUE)
}

any_or_na <- function(x) {
  stopifnot(all(is.na(x) | x %in% c(0, 1, FALSE, TRUE)))
  if (any(x == 1, na.rm = TRUE)) return(1L)
  if (anyNA(x)) return(NA_integer_)
  0L
}

weighted_mean_or_na <- function(x, w) {
  keep <- !is.na(x) & !is.na(w) & w > 0
  if (!any(keep)) return(NA_real_)
  stats::weighted.mean(x[keep], w = w[keep])
}

# Run after ranking. Dropping occupied targets before scoring can promote a
# runner-up merely because the strongest match belongs to another source.
reject_reused_targets <- function(links) {
  stopifnot(!anyNA(links$lgd_gp_code[links$is_accepted]))
  fallback <- endsWith(links$link_method, "_district_fallback")
  key <- links[c("state", "year", "lgd_gp_code")]
  occupied <- key[links$is_accepted & !fallback, , drop = FALSE]
  reused <- links$is_accepted & fallback & vctrs::vec_in(key, occupied)
  links$link_method[reused] <- "rejected_target_used_in_block"
  links$is_accepted[reused] <- FALSE
  stopifnot(!anyDuplicated(key[links$is_accepted, , drop = FALSE]))
  links
}

# Compare one spelled-out direction at an edge. Preserve initials, numbers,
# punctuation inside the stem and the order of all other words.
direction_keys <- function(rows, directions) {
  text <- stringi::stri_trans_casefold(stringi::stri_trans_nfc(rows$name))
  text <- stringi::stri_trim_both(stringi::stri_replace_all_regex(text, "\\s+", " "))
  compass <- paste(unique(directions), collapse = "|")
  marker <- paste0("(?<![\\p{L}\\p{M}\\p{N}])(?:", compass, ")(?![\\p{L}\\p{M}\\p{N}])")
  keep <- which(!is.na(rows$district) & !is.na(rows$block) &
                  nzchar(rows$district) & nzchar(rows$block) &
                  !stringi::stri_detect_regex(text, "[()/;+]") &
                  stringi::stri_count_regex(text, marker) == 1L)
  rows <- rows[keep, ]
  text <- text[keep]
  edge <- paste0("(", compass, ")")
  sep <- "(?: | ?, ?)"
  first <- stringi::stri_match_first_regex(text, paste0("^", edge, sep, "([^,]+)$"))
  last <- stringi::stri_match_first_regex(text, paste0("^([^,]+?)", sep, edge, "$"))
  rows$prefix <- !is.na(first[, 2])
  rows$direction <- dplyr::coalesce(first[, 2], last[, 3])
  rows$stem <- dplyr::coalesce(first[, 3], last[, 2])
  rows[which(stringi::stri_detect_regex(rows$stem, "\\p{L}")), ]
}

# One call covers one state and election year. Count distinct identities
# before checking order or availability, including already linked rivals.
link_unique_directions <- function(links, sources, targets, directions) {
  stopifnot(length(unique(links$state)) == 1L, length(unique(links$year)) == 1L,
            !anyDuplicated(links$source_id), setequal(links$source_id, sources$source_id))
  key <- c("district", "block", "stem", "direction")
  left <- direction_keys(sources, directions) |>
    dplyr::filter(dplyr::n_distinct(source_id) == 1L, .by = dplyr::all_of(key))
  right <- direction_keys(targets, directions) |>
    dplyr::filter(dplyr::n_distinct(lgd_gp_code) == 1L, .by = dplyr::all_of(key))
  # Multiple labels can describe the same LGD code. Two sources claiming
  # that code via different labels are still competing claims.
  pairs <- dplyr::inner_join(left, right, by = key, relationship = "many-to-many") |>
    dplyr::filter(prefix.x != prefix.y) |>
    dplyr::distinct(source_id, lgd_gp_code) |>
    dplyr::mutate(
      conflict = duplicated(source_id) | duplicated(source_id, fromLast = TRUE) |
                 duplicated(lgd_gp_code) | duplicated(lgd_gp_code, fromLast = TRUE)
    ) |>
    dplyr::filter(!conflict, !source_id %in% links$source_id[links$is_accepted],
                  !lgd_gp_code %in% links$lgd_gp_code[links$is_accepted])
  if (!nrow(pairs)) return(links)
  i <- match(pairs$source_id, links$source_id)
  links$lgd_gp_code[i] <- pairs$lgd_gp_code
  links$link_method[i] <- "unique_direction_order_within_block"
  links$is_accepted[i] <- TRUE
  # The previous distances describe rejected candidates.
  links[i, c("jaro_distance", "source_margin", "target_margin")] <- NA_real_
  stopifnot(!anyDuplicated(links$lgd_gp_code[links$is_accepted]))
  links
}

# Apply to the selected pair after all passes. Rejecting a weak spelling
# must not free a code for a runner-up or a district fallback.
guard_council_names <- function(links, sources, targets) {
  rows <- which(links$is_accepted &
                  links$link_method != "unique_direction_order_within_block")
  links$name_check <- ifelse(links$is_accepted, "direction_order", "unlinked")
  links$strict_name_match <- links$is_accepted
  if (!length(rows)) return(links)
  left <- sources$gp_name[match(links$source_id[rows], sources$source_id)]
  right <- targets$gp_name[match(links$lgd_gp_code[rows], targets$lgd_gp_code)]
  stopifnot(!anyNA(left), !anyNA(right))
  a <- normalize_geo_name(left)
  b <- normalize_geo_name(right)
  reason <- rep("", length(rows))
  reason[extract_numeric_tokens(left) != extract_numeric_tokens(right)] <- "review_number"
  # A whole-label score can hide a different initial, suffix or short word.
  changed <- which(a != b & reason == "")
  x <- strsplit(a[changed], " ", fixed = TRUE)
  y <- strsplit(b[changed], " ", fixed = TRUE)
  eligible <- lengths(x) == lengths(y)
  reason[changed[!eligible]] <- "review_word_count"
  if (any(eligible)) {
    pos <- changed[eligible]
    names_left <- unlist(x[eligible], use.names = FALSE)
    names_right <- unlist(y[eligible], use.names = FALSE)
    word_id <- rep(pos, lengths(x[eligible]))
    different <- names_left != names_right
    ids <- word_id[different]
    u <- names_left[different]
    v <- names_right[different]
    multiple <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
    letters <- function(z) stringi::stri_count_regex(z, "\\p{L}")
    short <- pmin(letters(u), letters(v)) < 5L
    reason[ids[multiple | stringdist::stringdist(u, v, method = "lv") > 1L]] <- "review_spelling"
    reason[ids[short]] <- "review_short_word"
  }
  hold <- reason != ""
  links$name_check[rows] <- ifelse(a == b, "same", "one_edit")
  links$name_check[rows[hold]] <- reason[hold]
  links$strict_name_match[rows[hold]] <- FALSE
  links
}
