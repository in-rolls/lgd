#!/usr/bin/env Rscript
# Build all-India canonical LGD release tables from the 2026-12-08 raw snapshot.
#
# Outputs (data/release/):
#   - lgd_gram_panchayats.parquet
#   - lgd_village_gp_crosswalk.parquet
#   - lgd_pri_changes.parquet

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(stringi)
})

repo_root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(repo_root, "R", "linkage.R"))
source(file.path(repo_root, "R", "release.R"))

raw_dir <- file.path(repo_root, "data", "raw", "lgd")
rel_dir <- file.path(repo_root, "data", "release")
dir.create(rel_dir, recursive = TRUE, showWarnings = FALSE)

find_raw <- function(prefix) {
  hits <- list.files(raw_dir, pattern = paste0("^", prefix, "\\.[0-9]{4}-[0-9]{2}-[0-9]{2}\\..*\\.parquet$"), full.names = TRUE)
  if (length(hits) != 1L) stop("Expected 1 raw file for ", prefix, ", found ", length(hits), call. = FALSE)
  hits
}

message("Reading raw LGD Parquet files from ", raw_dir)
states <- read_parquet(find_raw("states"))
districts <- read_parquet(find_raw("districts"))
blocks <- read_parquet(find_raw("blocks"))
pri <- read_parquet(find_raw("pri_local_bodies"))
gp_map <- read_parquet(find_raw("gp_mapping"))
v_blocks <- read_parquet(find_raw("villages_by_blocks"))
villages <- read_parquet(find_raw("villages"))
inv_villages <- read_parquet(find_raw("invalidated_census_villages"))
changes <- read_parquet(find_raw("changes"))
txns <- read_parquet(find_raw("transactions"))

# 1. Canonical all-India village <-> GP crosswalk ------------------------------

clean_census_code <- function(x) {
  x <- trimws(as.character(x))
  ifelse(is.na(x) | x == "" | grepl("^0+$", x), NA_character_, x)
}

inv_codes <- unique(inv_villages$village_code)

block_lookup <- v_blocks |>
  select(
    state_code, district_code, subdistrict_code,
    block_code, block_name, local_body_code, village_code
  ) |>
  distinct()

gp_pri <- pri |>
  filter(local_body_type_code == "3") |>
  transmute(
    lgd_gp_code = as.character(local_body_code),
    local_body_version = as.integer(local_body_version),
    gp_name_pri = as.character(local_body_name),
    gp_name_local = na_if(trimws(as.character(local_body_name_local)), ""),
    local_body_type_name = as.character(local_body_type_name),
    parent_local_body_code = as.character(parent_local_body_code),
    state_code_pri = as.character(state_code),
    state_name_pri = as.character(state_name)
  )

# Retain all unique (state_code, village_code, local_body_code) edges with
# explicit multi-GP and invalidated-village flags.
village_gp <- gp_map |>
  transmute(
    state_code = as.character(state_code),
    state_name = as.character(state_name),
    district_code = as.character(district_code),
    district_name = as.character(district_name),
    subdistrict_code = as.character(subdistrict_code),
    subdistrict_name = as.character(subdistrict_name),
    source_local_body_code = as.character(local_body_code),
    gp_name = as.character(local_body_name),
    village_code = as.character(village_code),
    village_name = as.character(village_name),
    pc11_district_id = clean_census_code(district_census_2011_code),
    pc11_subdistrict_id = clean_census_code(subdistrict_census_2011_code),
    pc11_village_id = clean_census_code(village_census_2011_code),
    pc01_village_id = clean_census_code(village_census_2001_code)
  ) |>
  distinct(state_code, village_code, source_local_body_code, .keep_all = TRUE) |>
  left_join(
    block_lookup |>
      summarise(
        block_code = first(na.omit(block_code)),
        block_name = first(na.omit(block_name)),
        n_blocks_for_edge = n_distinct(block_code, na.rm = TRUE),
        .by = c(state_code, village_code, local_body_code)
      ),
    by = c("state_code", "village_code", "source_local_body_code" = "local_body_code"),
    na_matches = "never"
  ) |>
  left_join(
    states |> transmute(state_code = as.character(state_code), pc11_state_id = clean_census_code(state_census_2011_code)),
    by = "state_code"
  ) |>
  mutate(
    is_invalidated_census_village = village_code %in% inv_codes
  ) |>
  link_registered_gps(gp_pri) |>
  arrange(state_code, district_code, lgd_gp_code, village_code)

stopifnot(nrow(village_gp) == nrow(gp_map))
write_parquet(village_gp, file.path(rel_dir, "lgd_village_gp_crosswalk.parquet"))
message(
  "Wrote lgd_village_gp_crosswalk.parquet: ",
  format(nrow(village_gp), big.mark = ","), " rows | ",
  format(sum(is.na(village_gp$lgd_gp_code)), big.mark = ","), " unresolved | ",
  format(n_distinct(village_gp$lgd_gp_code, na.rm = TRUE), big.mark = ","), " GPs | ",
  format(sum(village_gp$is_multi_gp_village), big.mark = ","), " multi-GP village edges"
)

# 2. Canonical all-India Gram Panchayat catalog --------------------------------

gp_from_villages <- village_gp |>
  filter(!is.na(lgd_gp_code)) |>
  summarise(
    state_code = first(state_code),
    state_name = first(state_name),
    n_districts = n_distinct(district_code, na.rm = TRUE),
    n_blocks = n_distinct(block_code, na.rm = TRUE),
    district_code = first(district_code),
    district_name = first(district_name),
    block_code = first(na.omit(block_code)),
    block_name = first(na.omit(block_name)),
    gp_name = first(gp_name),
    n_villages = n_distinct(village_code),
    n_census_2011_villages = sum(!is.na(pc11_village_id)),
    n_multi_gp_villages = sum(is_multi_gp_village),
    .by = lgd_gp_code
  )

gp_catalog <- left_join(gp_pri, gp_from_villages, by = "lgd_gp_code",
                        relationship = "one-to-one", na_matches = "never") |>
  transmute(
    lgd_gp_code,
    state_code = coalesce(state_code, state_code_pri),
    state_name = coalesce(state_name, state_name_pri),
    district_code,
    district_name,
    block_code,
    block_name,
    gp_name = coalesce(gp_name_pri, gp_name),
    gp_name_local,
    local_body_type_name,
    parent_local_body_code,
    local_body_version,
    district_norm = normalize_geo_name(district_name),
    block_norm = normalize_geo_name(block_name),
    gp_name_norm = normalize_geo_name(coalesce(gp_name_pri, gp_name)),
    n_districts = coalesce(n_districts, 0L),
    n_blocks = coalesce(n_blocks, 0L),
    n_villages = coalesce(n_villages, 0L),
    n_census_2011_villages = coalesce(n_census_2011_villages, 0L),
    n_multi_gp_villages = coalesce(n_multi_gp_villages, 0L),
    has_missing_block = is.na(block_code) | trimws(block_code) == ""
  ) |>
  arrange(state_code, district_code, block_code, lgd_gp_code)

stopifnot(!anyDuplicated(gp_catalog$lgd_gp_code),
          sum(gp_catalog$n_villages) == sum(!is.na(village_gp$lgd_gp_code)))
write_parquet(gp_catalog, file.path(rel_dir, "lgd_gram_panchayats.parquet"))
message(
  "Wrote lgd_gram_panchayats.parquet: ",
  format(nrow(gp_catalog), big.mark = ","), " unique GPs across ",
  n_distinct(gp_catalog$state_code), " states/UTs"
)

# 3. Official PRI delimitation / change & transaction log ----------------------

pri_changes <- changes |>
  filter(entity_type == "Localbody") |>
  transmute(
    record_source = "lgd_changes",
    entity_code = as.character(entity_code),
    entity_version = as.integer(entity_version),
    entity_name = as.character(entity_name),
    operation_name = as.character(operation_name),
    event_date = as.Date(report_date),
    state_code = NA_character_,
    state_name = NA_character_,
    description = NA_character_
  ) |>
  distinct()

pri_txns <- txns |>
  filter(grepl("PRI|Localbody|Panchayat|Village", operation_name, ignore.case = TRUE) |
           grepl("PRI|Localbody|Panchayat", description, ignore.case = TRUE)) |>
  transmute(
    record_source = "lgd_transactions",
    entity_code = as.character(transaction_id),
    entity_version = NA_integer_,
    entity_name = NA_character_,
    operation_name = as.character(operation_name),
    event_date = as.Date(transaction_date),
    state_code = as.character(state_code),
    state_name = as.character(state_name),
    description = as.character(description)
  )

lgd_pri_changes <- bind_rows(pri_changes, pri_txns) |>
  arrange(event_date, record_source, entity_code)

write_parquet(lgd_pri_changes, file.path(rel_dir, "lgd_pri_changes.parquet"))
message(
  "Wrote lgd_pri_changes.parquet: ",
  format(nrow(lgd_pri_changes), big.mark = ","), " PRI change/transaction records"
)
