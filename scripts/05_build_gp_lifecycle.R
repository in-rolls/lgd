#!/usr/bin/env Rscript
# Build all-India GP delimitation lifecycle summary and official rename table
# from data/release/lgd_pri_changes.parquet and lgd_gram_panchayats.parquet.
#
# Outputs (data/release/):
#   - lgd_gp_lifecycle.parquet
#   - lgd_gp_renames.parquet

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(lubridate)
  library(stringr)
})

repo_root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(repo_root, "R", "linkage.R"))
rel_dir <- file.path(repo_root, "data", "release")

gps <- read_parquet(file.path(rel_dir, "lgd_gram_panchayats.parquet")) |>
  select(lgd_gp_code, state_code, state_name, district_code, district_name, block_code, block_name, gp_name)

chg <- read_parquet(file.path(rel_dir, "lgd_pri_changes.parquet"))

# 1. GP-level change events (keyed directly on lgd_gp_code in lgd_changes) -----
gp_events <- chg |>
  filter(record_source == "lgd_changes", entity_code %in% gps$lgd_gp_code) |>
  mutate(
    yr = year(event_date),
    is_created = grepl("New PRI Created", operation_name, ignore.case = TRUE),
    is_split_parent = grepl("contributed partly", operation_name, ignore.case = TRUE),
    is_coverage_changed = grepl("Coverage of Localbody has Changed", operation_name, ignore.case = TRUE),
    is_renamed = grepl("Modify Name", operation_name, ignore.case = TRUE),
    is_hierarchy_changed = grepl("Modify Top|Upper hierarchy", operation_name, ignore.case = TRUE),
    is_invalidated = grepl("Invalidated|Merged into", operation_name, ignore.case = TRUE),
    is_boundary_event = is_created | is_split_parent | is_coverage_changed | is_invalidated
  )

lifecycle_agg <- gp_events |>
  summarise(
    first_event_date = min(event_date, na.rm = TRUE),
    last_event_date = max(event_date, na.rm = TRUE),
    created_date = if (any(is_created)) min(event_date[is_created], na.rm = TRUE) else as.Date(NA),
    is_ever_created_post_2012 = any(is_created),
    is_ever_split_parent = any(is_split_parent),
    is_ever_coverage_changed = any(is_coverage_changed),
    is_ever_renamed = any(is_renamed),
    is_ever_hierarchy_changed = any(is_hierarchy_changed),
    is_ever_invalidated = any(is_invalidated),
    n_total_events = n(),
    n_boundary_events = sum(is_boundary_event),
    n_boundary_events_2013_2017 = sum(is_boundary_event & yr >= 2013 & yr <= 2017),
    n_boundary_events_2018_2022 = sum(is_boundary_event & yr >= 2018 & yr <= 2022),
    n_boundary_events_2023_2026 = sum(is_boundary_event & yr >= 2023 & yr <= 2026),
    .by = entity_code
  ) |>
  rename(lgd_gp_code = entity_code)

lifecycle <- gps |>
  left_join(lifecycle_agg, by = "lgd_gp_code", relationship = "one-to-one") |>
  mutate(
    across(starts_with("is_ever_"), \(x) coalesce(x, FALSE)),
    across(starts_with("n_"), \(x) coalesce(x, 0L)),
    is_boundary_unchanged_2013_2026 = (n_boundary_events == 0L)
  ) |>
  arrange(state_code, district_code, lgd_gp_code)

stopifnot(nrow(lifecycle) == nrow(gps), !anyDuplicated(lifecycle$lgd_gp_code))
write_parquet(lifecycle, file.path(rel_dir, "lgd_gp_lifecycle.parquet"))

# 2. Official GP rename table (from consecutive entity_version transitions) ----
renames_from_versions <- gp_events |>
  filter(!is.na(entity_name), trimws(entity_name) != "") |>
  arrange(entity_code, entity_version, event_date) |>
  distinct(entity_code, entity_version, .keep_all = TRUE) |>
  group_by(entity_code) |>
  mutate(
    old_name = lag(entity_name),
    new_name = entity_name,
    old_name_norm = normalize_geo_name(old_name),
    new_name_norm = normalize_geo_name(new_name)
  ) |>
  ungroup() |>
  filter(!is.na(old_name), old_name_norm != "", new_name_norm != "", old_name_norm != new_name_norm) |>
  transmute(
    lgd_gp_code = entity_code,
    event_date,
    old_name,
    new_name,
    old_name_norm,
    new_name_norm,
    rename_source = "lgd_changes_version"
  ) |>
  left_join(gps |> select(lgd_gp_code, state_code, state_name, district_code, district_name),
            by = "lgd_gp_code", relationship = "many-to-one") |>
  distinct(lgd_gp_code, old_name_norm, new_name_norm, .keep_all = TRUE) |>
  arrange(state_code, lgd_gp_code, event_date)

write_parquet(renames_from_versions, file.path(rel_dir, "lgd_gp_renames.parquet"))

message(
  "Wrote lgd_gp_lifecycle.parquet: ", format(nrow(lifecycle), big.mark = ","), " GPs | ",
  format(sum(lifecycle$is_boundary_unchanged_2013_2026), big.mark = ","), " (",
  sprintf("%.1f%%", 100 * mean(lifecycle$is_boundary_unchanged_2013_2026)), ") boundary-unchanged 2013-2026"
)
message(
  "Wrote lgd_gp_renames.parquet: ", format(nrow(renames_from_versions), big.mark = ","),
  " distinct GP rename transitions across ", n_distinct(renames_from_versions$state_code), " states/UTs"
)

cat("\n=== BOUNDARY-UNCHANGED SHARE BY KEY RURAL STATE (2013-2026) ===\n")
lifecycle |>
  filter(state_name %in% c("Uttar Pradesh", "Rajasthan", "Haryana", "West Bengal", "Bihar", "Tamil Nadu", "Telangana", "Uttarakhand", "Karnataka", "Andhra Pradesh", "Jharkhand")) |>
  summarise(
    gps = n(),
    pct_unchanged_all = round(100 * mean(is_boundary_unchanged_2013_2026), 1),
    pct_changed_13_17 = round(100 * mean(n_boundary_events_2013_2017 > 0L), 1),
    pct_changed_18_22 = round(100 * mean(n_boundary_events_2018_2022 > 0L), 1),
    pct_changed_23_26 = round(100 * mean(n_boundary_events_2023_2026 > 0L), 1),
    renamed_gps = sum(is_ever_renamed),
    .by = state_name
  ) |>
  arrange(desc(gps)) |>
  print(n = 15, width = 120)
