library(testthat)
library(arrow)
library(dplyr)

repo_root <- normalizePath(file.path(getwd(), "..", ".."), mustWork = TRUE)
source(file.path(repo_root, "R", "linkage.R"))

test_that("release tables exist and satisfy key invariants", {
  gps <- read_parquet(file.path(repo_root, "data", "release", "lgd_gram_panchayats.parquet"))
  xwalk <- read_parquet(file.path(repo_root, "data", "release", "lgd_village_gp_crosswalk.parquet"))
  chg <- read_parquet(file.path(repo_root, "data", "release", "lgd_pri_changes.parquet"))

  expect_gt(nrow(gps), 250000L)
  expect_false(anyDuplicated(gps$lgd_gp_code) > 0L)
  expect_gt(nrow(xwalk), 600000L)
  expect_equal(nrow(distinct(xwalk, state_code, village_code, lgd_gp_code)), nrow(xwalk))
  expect_gt(nrow(chg), 100000L)

  shrid_path <- file.path(repo_root, "data", "release", "lgd_shrid_crosswalk.parquet")
  if (file.exists(shrid_path)) {
    sh <- read_parquet(shrid_path)
    expect_gt(nrow(sh), 550000L)
    resolved <- sh |>
      filter(geography_status == "resolved", !is_gp_withheld) |>
      distinct(shrid2, lgd_gp_code)
    expect_false(anyDuplicated(resolved$shrid2) > 0L)
  }

  bridge_path <- file.path(repo_root, "data", "release", "election_lgd_bridge.parquet")
  if (file.exists(bridge_path)) {
    br <- read_parquet(bridge_path)
    expect_gt(nrow(br), 400000L)
    expect_false(any(br$strict_name_match & !br$is_accepted))
    expect_equal(br$strict_name_match, br$name_check %in% c("same", "one_edit", "direction_order"))
    expect_equal(br$name_check[br$row_id == "c7405cc9bd8a"], "direction_order")
    expect_false(anyDuplicated(br$row_id) > 0L)
    accepted <- br[br$is_accepted, c("state", "year", "lgd_gp_code")]
    expect_equal(anyDuplicated(accepted), 0L)
    by_order <- filter(br, link_method == "unique_direction_order_within_block")
    expect_true(all(by_order$is_accepted))
    expect_true(all(is.na(by_order[c("jaro_distance", "source_margin", "target_margin")])))
    # West Gudladona is printed as Gudladona West in the LGD register.
    expect_equal(by_order$lgd_gp_code[by_order$row_id == "c7405cc9bd8a"], "208591")
    expect_false(any(by_order$lgd_gp_code %in% c("96727", "96740")))
  }

  lc_path <- file.path(repo_root, "data", "release", "lgd_gp_lifecycle.parquet")
  if (file.exists(lc_path)) {
    lc <- read_parquet(lc_path)
    expect_equal(nrow(lc), nrow(gps))
    expect_false(anyDuplicated(lc$lgd_gp_code) > 0L)
  }

  rn_path <- file.path(repo_root, "data", "release", "lgd_gp_renames.parquet")
  if (file.exists(rn_path)) {
    rn <- read_parquet(rn_path)
    expect_gt(nrow(rn), 2000L)
    expect_true(all(rn$old_name_norm != rn$new_name_norm))
  }
})

test_that("match_gram_panchayats rejects numeric conflicts, ties, and preserves order invariance", {
  src <- tibble::tibble(
    source_id = c("s1", "s2", "s3", "s4"),
    district_key = "jaipur",
    block_key = "amber",
    gp_name = c("Rampura", "Chak 45", "Kheri", "Unknown Village")
  )
  tgt <- tibble::tibble(
    lgd_gp_code = c("101", "102", "103", "104"),
    district_key = "jaipur",
    block_key = "amber",
    gp_name = c("Rampura", "Chak 44", "Kheri A", "Kheri B")
  )

  m1 <- match_gram_panchayats(src, tgt, max_jaro = 0.15)
  m2 <- match_gram_panchayats(src[rev(seq_len(nrow(src))), ], tgt[rev(seq_len(nrow(tgt))), ], max_jaro = 0.15)

  expect_equal(m1, m2)
  expect_equal(m1$link_method[m1$source_id == "s1"], "exact_name_within_block")
  expect_true(m1$is_accepted[m1$source_id == "s1"])
  expect_false(m1$is_accepted[m1$source_id == "s2"])
  expect_equal(m1$link_method[m1$source_id == "s3"], "rejected_source_tie")
  expect_false(m1$is_accepted[m1$source_id == "s4"])
})

test_that("aggregation helpers never coerce all-NA to zero", {
  expect_true(is.na(sum_or_na(c(NA_real_, NA_real_))))
  expect_equal(sum_or_na(c(2, NA_real_, 3)), 5)
  expect_equal(any_or_na(c(0, 1, NA)), 1L)
  expect_true(is.na(any_or_na(c(0, NA))))
  expect_equal(any_or_na(c(0, 0)), 0L)
  expect_true(is.na(weighted_mean_or_na(c(NA_real_, NA_real_), c(10, 20))))
})

test_that("a district fallback cannot reuse a block match in the same year", {
  # Haryana 2010, Kairu-I and Kairu-II both claimed LGD 28495.
  links <- tibble(
    state = "Haryana", year = c(2010, 2010, 2016, 2010, 2010),
    lgd_gp_code = c("28495", "28495", "28495", "28494", "28494"),
    link_method = c("mutual_nearest_within_district_fallback", "exact_name_within_block",
                    "exact_name_within_district_fallback", "rejected_source_tie",
                    "exact_name_within_district_fallback"),
    is_accepted = c(TRUE, TRUE, TRUE, FALSE, TRUE)
  )
  result <- reject_reused_targets(links)
  expect_equal(result$is_accepted, c(FALSE, TRUE, TRUE, FALSE, TRUE))
  expect_identical(result$lgd_gp_code, links$lgd_gp_code)
  expect_equal(result$link_method[1], "rejected_target_used_in_block")
  expect_identical(reject_reused_targets(result), result)
  expect_identical(reject_reused_targets(links[5:1, ]), result[5:1, ])
})

test_that("direction fallback requires a unique name and two free endpoints", {
  directions <- c("north", "south", "east", "west", "उत्तर")
  trial <- function(from, to, codes = seq_along(to), occupied = NULL) {
    sources <- tibble(source_id = seq_along(from), name = from, district = 1L, block = 1L)
    targets <- tibble(lgd_gp_code = as.character(codes), name = to, district = 1L, block = 1L)
    links <- tibble(
      state = "Bihar", year = 2021, source_id = sources$source_id,
      is_accepted = FALSE, link_method = "rejected_source_tie",
      lgd_gp_code = NA_character_, jaro_distance = 0.1,
      source_margin = 0.02, target_margin = 0.03
    )
    if (!is.null(occupied)) {
      links$is_accepted[1] <- TRUE
      links$link_method[1] <- "exact_name_within_block"
      links$lgd_gp_code[1] <- occupied
    }
    link_unique_directions(links, sources, targets, directions)
  }

  resolved <- trial("South, Delhi", c("Delhi South", "Delhi, South"), c(7, 7))
  expect_true(resolved$is_accepted)
  expect_equal(resolved$lgd_gp_code, "7")
  expect_true(all(is.na(resolved[c("jaro_distance", "source_margin", "target_margin")])))
  expect_true(trial("Delhi, South", "South Delhi")$is_accepted)
  expect_false(trial("उत्तर मरर", c("मरर उत्तर", "उत्तर मरर"), c(96727, 96740))$is_accepted)
  expect_false(trial("Delhi South", c("South Delhi", "South, Delhi"))$is_accepted)
  expect_false(trial("Delhi North", "South Delhi")$is_accepted)
  expect_false(trial("A. Kodur South", "South B. Kodur")$is_accepted)
  expect_false(trial("Delhi 1 South", "South Delhi 2")$is_accepted)
  expect_false(trial("Delhi (S)", "South Delhi")$is_accepted)
  expect_false(trial("West Delhi South", "South West Delhi")$is_accepted)

  rival <- trial(c("South Delhi", "Delhi South"), "South Delhi", occupied = "8")
  expect_equal(rival$is_accepted, c(TRUE, FALSE))
  expect_equal(rival$lgd_gp_code, c("8", NA_character_))
  used <- trial(c("Other", "Delhi South"), "South Delhi", occupied = "1")
  expect_equal(used$is_accepted, c(TRUE, FALSE))
  aliases <- trial(c("South Delhi", "North City"), c("Delhi South", "City North"), c(1, 1))
  expect_false(any(aliases$is_accepted))
})

test_that("a near spelling cannot erase a section or change a short word", {
  a <- c("Chikhli Bu", "Mor East", "A. Kodur", "Rampur 2", "Chikhli Budruk",
         "Shahbazpur", "Delhi (S)", "Ram Lal", "Pune I", "West Gudladona")
  b <- c("Chikhli Kh", "More East", "B. Kodur", "Rampur", "Chikhali Budruk",
         "Shahbaazpur", "Delhi (N)", "Ramlal", "Pune II", "Gudladona West")
  src <- data.frame(source_id = seq_along(a), gp_name = a)
  tgt <- data.frame(lgd_gp_code = seq_along(b), gp_name = b)
  links <- data.frame(source_id = src$source_id, lgd_gp_code = tgt$lgd_gp_code,
                      is_accepted = TRUE, link_method = "mutual_nearest_jaro")
  links$link_method[10] <- "unique_direction_order_within_block"
  out <- guard_council_names(links, src, tgt)
  expect_equal(which(out$strict_name_match), c(5L, 6L, 10L))
  expect_equal(out$is_accepted, links$is_accepted)
  expect_equal(out$name_check[c(1, 4, 8)], c("review_short_word", "review_number", "review_word_count"))
  expect_equal(out$lgd_gp_code, links$lgd_gp_code)
})
