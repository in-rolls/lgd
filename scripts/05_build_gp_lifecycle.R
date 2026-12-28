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
source(file.path(repo_root, "R", "release.R"))
rel_dir <- file.path(repo_root, "data", "release")

gps <- read_parquet(file.path(rel_dir, "lgd_gram_panchayats.parquet")) |>
  select(lgd_gp_code, state_code, state_name, district_code, district_name, block_code, block_name, gp_name)

stopifnot(!any(gps$lgd_gp_code %in% c(NA_character_, "", "0")))
chg <- read_parquet(file.path(rel_dir, "lgd_pri_changes.parquet")) |>
  filter(record_source == "lgd_changes")
stopifnot(nrow(chg) > 0L, !anyNA(chg$event_date), !anyNA(chg$operation_name))
log_through <- max(chg$event_date)
stopifnot(year(log_through) == 2026L)

# 1. GP-level change events (keyed directly on lgd_gp_code in lgd_changes) -----
gp_events <- chg |>
  filter(entity_code %in% gps$lgd_gp_code) |>
  classify_gp_events()

lifecycle_agg <- gp_events |>
  summarise(
    first_event_date = min(event_date, na.rm = TRUE),
    last_event_date = max(event_date, na.rm = TRUE),
    created_date = if (any(is_created)) min(event_date[is_created], na.rm = TRUE) else as.Date(NA),
    is_ever_created_post_2012 = any(is_created & yr >= 2013L),
    is_ever_split_parent = any(is_split_parent),
    is_ever_coverage_changed = any(is_coverage_changed),
    is_ever_renamed = any(is_renamed),
    is_ever_hierarchy_changed = any(is_hierarchy_changed),
    is_ever_invalidated = any(is_invalidated),
    is_ever_ulb_conversion = any(is_ulb_conversion),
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
    change_log_through = log_through,
    no_recorded_boundary_event_since_2013 =
      n_boundary_events_2013_2017 + n_boundary_events_2018_2022 + n_boundary_events_2023_2026 == 0L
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
  format(sum(lifecycle$no_recorded_boundary_event_since_2013), big.mark = ","), " (",
  sprintf("%.1f%%", 100 * mean(lifecycle$no_recorded_boundary_event_since_2013)), ") with no recorded boundary event from 2013 through ", log_through
)
message(
  "Wrote lgd_gp_renames.parquet: ", format(nrow(renames_from_versions), big.mark = ","),
  " distinct GP rename transitions across ", n_distinct(renames_from_versions$state_code), " states/UTs"
)

cat("\n=== RECORDED BOUNDARY EVENTS BY KEY RURAL STATE THROUGH ", as.character(log_through), " ===\n")
lifecycle |>
  filter(state_name %in% c("Uttar Pradesh", "Rajasthan", "Haryana", "West Bengal", "Bihar", "Tamil Nadu", "Telangana", "Uttarakhand", "Karnataka", "Andhra Pradesh", "Jharkhand")) |>
  summarise(
    gps = n(),
    pct_no_event_since_13 = round(100 * mean(no_recorded_boundary_event_since_2013), 1),
    pct_event_13_17 = round(100 * mean(n_boundary_events_2013_2017 > 0L), 1),
    pct_event_18_22 = round(100 * mean(n_boundary_events_2018_2022 > 0L), 1),
    pct_event_23_26 = round(100 * mean(n_boundary_events_2023_2026 > 0L), 1),
    renamed_gps = sum(is_ever_renamed),
    .by = state_name
  ) |>
  arrange(desc(gps)) |>
  print(n = 15, width = 120)
