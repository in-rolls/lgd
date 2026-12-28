#!/usr/bin/env Rscript
# Bridge all rural gp_head election records in local_elections/data/master/
# to the 2026-12-08 all-India LGD Gram Panchayat catalog.
#
# Outputs (data/release/):
#   - election_block_lgd_crosswalk.parquet
#   - election_lgd_bridge.parquet

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(purrr)
  library(readr)
  library(stringi)
  library(stringdist)
})

repo_root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(repo_root, "R", "linkage.R"))

local_elections_dir <- Sys.getenv(
  "LOCAL_ELECTIONS_DIR",
  unset = file.path(repo_root, "..", "local_elections")
)
master_dir <- file.path(local_elections_dir, "data", "master")
rel_dir <- file.path(repo_root, "data", "release")

vocabulary <- read_csv(file.path(local_elections_dir, "docs", "council_qualifiers.csv"),
                       show_col_types = FALSE) |>
  filter(code %in% c("north", "south", "east", "west"))
directions <- unique(unlist(strsplit(c(vocabulary$english, vocabulary$local), "|", fixed = TRUE)))
stopifnot(length(directions) > 0L, all(stri_detect_regex(directions, "^[\\p{L}\\p{M}]+$")))

clean_admin_unit <- function(x) {
  y <- normalize_geo_name(x)
  y <- gsub("^(block|taluk|taluka|mandal|tehsil|ps|panchayat samiti|zila|zilla|district)\\s+", "", y)
  y <- gsub("\\s+(block|taluk|taluka|mandal|tehsil|ps|panchayat samiti|zila|zilla|district)$", "", y)
  y <- gsub("^[0-9]+\\s+", "", y)
  trimws(y)
}

nospace <- function(x) gsub("\\s+", "", x)

lgd_all <- read_parquet(file.path(rel_dir, "lgd_gram_panchayats.parquet")) |>
  mutate(
    state_norm = normalize_geo_name(state_name),
    dist_clean = clean_admin_unit(district_name),
    block_clean = clean_admin_unit(block_name),
    dist_ns = nospace(dist_clean),
    block_ns = nospace(block_clean)
  )

aliases <- read_csv(file.path(repo_root, "data", "reference", "district_aliases.csv"), show_col_types = FALSE) |>
  distinct(state_norm, election_district_nospace, .keep_all = TRUE)

# Resolve one state's unique (election_district, election_block) pairs against LGD.
resolve_state_blocks <- function(elex_df, lgd_st, st_norm) {
  lgd_blocks <- lgd_st |>
    filter(!has_missing_block) |>
    distinct(district_code, district_name, dist_ns, block_code, block_name, block_ns)

  lgd_dists <- lgd_blocks |>
    distinct(district_code, district_name, dist_ns)

  # Unique block names within state (for post-election district splits).
  unique_state_blocks <- lgd_blocks |>
    add_count(block_ns, name = "n_in_state") |>
    filter(n_in_state == 1L) |>
    select(block_ns, split_district_code = district_code, split_district_name = district_name,
           split_block_code = block_code, split_block_name = block_name)

  st_aliases <- filter(aliases, state_norm == st_norm)

  eb <- elex_df |>
    summarise(d_raw = first(d_raw), b_raw = first(b_raw), .by = c(d_ns, b_ns)) |>
    left_join(st_aliases |> select(election_district_nospace, lgd_district_nospace),
              by = c("d_ns" = "election_district_nospace")) |>
    mutate(d_ns_aliased = coalesce(lgd_district_nospace, d_ns))

  # Resolve district first (exact or mutual-nearest Jaro < 0.15 within state).
  u_dists <- unique(eb$d_ns_aliased[!is.na(eb$d_ns_aliased) & eb$d_ns_aliased != ""])
  dist_map <- tibble(d_ns_aliased = u_dists, lgd_dist_code_cand = NA_character_, dist_jaro = NA_real_)
  if (length(u_dists) > 0L && nrow(lgd_dists) > 0L) {
    dm <- stringdistmatrix(u_dists, lgd_dists$dist_ns, method = "jw", p = 0)
    best_d <- apply(dm, 1L, min)
    best_j <- max.col(-dm, ties.method = "first")
    best_n <- rowSums(dm == best_d)
    ok <- is.finite(best_d) & best_n == 1L & best_d <= 0.15
    dist_map$lgd_dist_code_cand[ok] <- lgd_dists$district_code[best_j[ok]]
    dist_map$dist_jaro[ok] <- best_d[ok]
  }

  eb <- eb |>
    left_join(dist_map, by = "d_ns_aliased") |>
    left_join(
      lgd_blocks |>
        add_count(district_code, block_ns, name = "n_same_name") |>
        filter(n_same_name == 1L) |>
        select(district_code, block_ns, exact_block_code = block_code, exact_block_name = block_name, exact_dist_name = district_name),
      by = c("lgd_dist_code_cand" = "district_code", "b_ns" = "block_ns"),
      relationship = "many-to-one"
    ) |>
    left_join(unique_state_blocks, by = c("b_ns" = "block_ns"))

  # Pass 3: Jaro block match within resolved district for remaining unmatched blocks.
  eb$jaro_block_code <- NA_character_
  eb$jaro_block_name <- NA_character_
  eb$jaro_block_dist <- NA_real_

  need_jaro <- which(is.na(eb$exact_block_code) & is.na(eb$split_block_code) & !is.na(eb$lgd_dist_code_cand) & !is.na(eb$b_ns) & eb$b_ns != "")
  if (length(need_jaro) > 0L) {
    for (idx in need_jaro) {
      dc <- eb$lgd_dist_code_cand[idx]
      cand_b <- lgd_blocks[lgd_blocks$district_code == dc, , drop = FALSE]
      if (nrow(cand_b) == 0L) next
      dvec <- stringdist(eb$b_ns[idx], cand_b$block_ns, method = "jw", p = 0)
      mn <- min(dvec)
      if (is.finite(mn) && mn <= 0.18 && sum(dvec == mn) == 1L) {
        j <- which.min(dvec)
        eb$jaro_block_code[idx] <- cand_b$block_code[j]
        eb$jaro_block_name[idx] <- cand_b$block_name[j]
        eb$jaro_block_dist[idx] <- mn
      }
    }
  }

  eb |>
    mutate(
      lgd_district_code = case_when(
        !is.na(exact_block_code) ~ lgd_dist_code_cand,
        !is.na(split_block_code) ~ split_district_code,
        !is.na(jaro_block_code) ~ lgd_dist_code_cand,
        !is.na(lgd_dist_code_cand) ~ lgd_dist_code_cand,
        TRUE ~ NA_character_
      ),
      lgd_block_code = coalesce(exact_block_code, split_block_code, jaro_block_code),
      lgd_block_name = coalesce(exact_block_name, split_block_name, jaro_block_name),
      block_match_method = case_when(
        !is.na(exact_block_code) & (is.na(dist_jaro) | dist_jaro == 0) ~ "exact_dist_block",
        !is.na(exact_block_code) ~ "aliased_or_jaro_dist_exact_block",
        !is.na(split_block_code) ~ "unique_block_in_state",
        !is.na(jaro_block_code) ~ "jaro_block_within_district",
        !is.na(lgd_dist_code_cand) ~ "district_only_fallback",
        TRUE ~ "unmatched"
      )
    ) |>
    left_join(lgd_dists |> select(district_code, lgd_district_name = district_name),
              by = c("lgd_district_code" = "district_code")) |>
    select(
      d_raw, b_raw, d_ns, b_ns,
      lgd_district_code, lgd_district_name,
      lgd_block_code, lgd_block_name,
      block_match_method, dist_jaro, jaro_block_dist
    )
}

files <- sort(list.files(master_dir, pattern = "^master_.*[.]parquet$", full.names = TRUE))
files <- files[!grepl("master_extras", files)]

all_block_xwalks <- list()
all_bridges <- list()
summary_rows <- list()

for (f in files) {
  df <- open_dataset(f) |>
    filter(tier == "gp_head") |>
    select(row_id, state, year, district, district_latin, block, block_latin, gram_panchayat, gram_panchayat_latin) |>
    collect()
  if (nrow(df) == 0L) next

  st <- df$state[1]
  st_norm <- normalize_geo_name(st)
  if (st_norm == "jammu kashmir") st_norm <- "jammu and kashmir"
  lgd_st <- filter(lgd_all, state_norm == st_norm)

  elex <- df |>
    transmute(
      source_id = as.character(row_id),
      state = st,
      year = as.integer(year),
      d_raw = coalesce(na_if(district_latin, ""), na_if(district, "")),
      b_raw = coalesce(na_if(block_latin, ""), na_if(block, "")),
      printed_name = gram_panchayat,
      gp_name = coalesce(na_if(gram_panchayat_latin, ""), na_if(gram_panchayat, "")),
      d_ns = nospace(clean_admin_unit(d_raw)),
      b_ns = nospace(clean_admin_unit(b_raw))
    ) |>
    filter(!is.na(gp_name), trimws(gp_name) != "")

  bx <- resolve_state_blocks(elex, lgd_st, st_norm)
  all_block_xwalks[[st]] <- mutate(bx, state = st, .before = 1L)

  elex_j <- elex |>
    left_join(bx |> select(d_ns, b_ns, lgd_district_code, lgd_block_code, block_match_method),
              by = c("d_ns", "b_ns"), relationship = "many-to-one")

  tgt_block <- lgd_st |>
    filter(!has_missing_block) |>
    transmute(lgd_gp_code, district_key = district_code, block_key = block_code, gp_name)

  tgt_dist <- lgd_st |>
    filter(!is.na(district_code)) |>
    transmute(lgd_gp_code, district_key = district_code, block_key = "ALL", gp_name)

  # Both printed fields are evidence. A modeled transliteration is not.
  printed <- lgd_st |>
    filter(!has_missing_block) |>
    transmute(lgd_gp_code, district = district_code, block = block_code,
              name = gp_name, local_name = gp_name_local)
  direction_targets <- bind_rows(select(printed, -local_name),
                                 transmute(printed, lgd_gp_code, district, block, name = local_name)) |>
    distinct()

  st_bridges <- map_dfr(sort(unique(elex_j$year)), function(yr) {
    sub <- filter(elex_j, year == yr)

    # Primary pass: match within resolved (lgd_district_code, lgd_block_code).
    sub_blk <- filter(sub, !is.na(lgd_block_code))
    m_blk <- if (nrow(sub_blk) > 0L) {
      match_gram_panchayats(
        sub_blk |> transmute(source_id, district_key = lgd_district_code, block_key = lgd_block_code, gp_name),
        tgt_block,
        max_jaro = 0.15
      )
    } else {
      tibble(source_id = character(), lgd_gp_code = character(), link_method = character(),
             jaro_distance = numeric(), source_margin = numeric(), target_margin = numeric(), is_accepted = logical())
    }

    # Secondary pass: for rows without block match (or rejected in split blocks),
    # try strict mutual-nearest within resolved LGD district (tighter cutoff 0.10).
    accepted_ids <- m_blk$source_id[m_blk$is_accepted]
    sub_rem <- sub |>
      filter(!(source_id %in% accepted_ids), !is.na(lgd_district_code))
    m_dist <- if (nrow(sub_rem) > 0L) {
      match_gram_panchayats(
        sub_rem |> transmute(source_id, district_key = lgd_district_code, block_key = "ALL", gp_name),
        tgt_dist,
        max_jaro = 0.10
      ) |>
        filter(is_accepted) |>
        mutate(link_method = ifelse(link_method == "exact_name_within_block",
                                    "exact_name_within_district_fallback",
                                    "mutual_nearest_within_district_fallback"))
    } else {
      tibble(source_id = character(), lgd_gp_code = character(), link_method = character(),
             jaro_distance = numeric(), source_margin = numeric(), target_margin = numeric(), is_accepted = logical())
    }

    combined <- bind_rows(
      filter(m_blk, is_accepted),
      m_dist,
      filter(m_blk, !is_accepted, !(source_id %in% m_dist$source_id))
    )
    unmatched_ids <- setdiff(sub$source_id, combined$source_id)
    if (length(unmatched_ids) > 0L) {
      combined <- bind_rows(
        combined,
        tibble(
          source_id = unmatched_ids, lgd_gp_code = NA_character_,
          link_method = "unmatched_no_district", jaro_distance = NA_real_,
          source_margin = NA_real_, target_margin = NA_real_, is_accepted = FALSE
        )
      )
    }

    combined <- combined |>
      left_join(sub |> select(source_id, block_match_method), by = "source_id") |>
      mutate(state = st, year = yr, .before = 1L) |>
      reject_reused_targets() |>
      link_unique_directions(
        transmute(sub, source_id, district = lgd_district_code, block = lgd_block_code,
                  name = printed_name),
        direction_targets, directions
      ) |>
      guard_council_names(sub, lgd_st)

    stopifnot(nrow(combined) == nrow(sub), !anyDuplicated(combined$source_id))
    combined
  })

  all_bridges[[st]] <- st_bridges
  summary_rows[[st]] <- st_bridges |>
    summarise(
      n_rows = n(),
      exact_blk = sum(link_method == "exact_name_within_block"),
      fuzzy_blk = sum(link_method == "mutual_nearest_jaro"),
      dist_fallback = sum(grepl("district_fallback", link_method)),
      direction_order = sum(link_method == "unique_direction_order_within_block"),
      accepted = sum(is_accepted),
      strict = sum(strict_name_match),
      pct_matched = round(100 * mean(is_accepted), 1),
      .by = c(state, year)
    )
  message(sprintf(
    "%-16s: %s / %s matched (%.1f%%)",
    st,
    format(sum(st_bridges$is_accepted), big.mark = ","),
    format(nrow(st_bridges), big.mark = ","),
    100 * mean(st_bridges$is_accepted)
  ))
}

block_xwalk_df <- bind_rows(all_block_xwalks)
bridge_df <- bind_rows(all_bridges) |>
  rename(row_id = source_id)

write_parquet(block_xwalk_df, file.path(rel_dir, "election_block_lgd_crosswalk.parquet"))
write_parquet(bridge_df, file.path(rel_dir, "election_lgd_bridge.parquet"))

summary_df <- bind_rows(summary_rows)
cat("\n=== ALL-12-STATE ELECTION -> LGD BRIDGE SUMMARY ===\n")
print(summary_df, n = 60, width = 120)
cat(sprintf(
  "\nTOTAL: %s / %s (%.1f%%) matched across 12 states (%s exact-in-block, %s fuzzy-in-block, %s district-fallback, %s direction-order)\n",
  format(sum(bridge_df$is_accepted), big.mark = ","),
  format(nrow(bridge_df), big.mark = ","),
  100 * mean(bridge_df$is_accepted),
  format(sum(bridge_df$link_method == "exact_name_within_block"), big.mark = ","),
  format(sum(bridge_df$link_method == "mutual_nearest_jaro"), big.mark = ","),
  format(sum(grepl("district_fallback", bridge_df$link_method)), big.mark = ","),
  format(sum(bridge_df$link_method == "unique_direction_order_within_block"), big.mark = ",")
))
