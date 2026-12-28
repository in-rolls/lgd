#!/usr/bin/env Rscript
# Build all-India SHRUG (shrid2) <-> LGD Gram Panchayat crosswalk from
# data/release/lgd_village_gp_crosswalk.parquet and SHRUG pc11r_shrid_key.dta.
#
# Output:
#   - data/release/lgd_shrid_crosswalk.parquet

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(haven)
})

repo_root <- normalizePath(getwd(), mustWork = TRUE)
data_root <- Sys.getenv("INDIA_DATA_HOME", unset = normalizePath(file.path(repo_root, "..", "data"), mustWork = FALSE))
shrug_key_path <- file.path(data_root, "shrug", "2.0", "shrug-pc-keys-dta", "pc11r_shrid_key.dta")
if (!file.exists(shrug_key_path)) {
  stop("SHRUG pc11r_shrid_key.dta not found at: ", shrug_key_path, call. = FALSE)
}

pad_int_code <- function(x, width) {
  x <- trimws(as.character(x))
  is_num <- !is.na(x) & grepl("^[0-9]+$", x)
  out <- rep(NA_character_, length(x))
  out[is_num] <- sprintf(paste0("%0", width, "d"), as.integer(x[is_num]))
  out
}

message("Reading SHRUG pc11r_shrid_key.dta ...")
pc11_keys <- read_dta(shrug_key_path) |>
  transmute(
    shrid2 = as.character(shrid2),
    pc11_state_id = pad_int_code(pc11_state_id, 2L),
    pc11_district_id = pad_int_code(pc11_district_id, 3L),
    pc11_subdistrict_id = pad_int_code(pc11_subdistrict_id, 5L),
    pc11_village_id = pad_int_code(pc11_village_id, 6L),
    pc11_pca_tot_p = as.numeric(pc11_pca_tot_p)
  )
stopifnot(!anyDuplicated(pc11_keys[c("pc11_state_id", "pc11_village_id")]))

message("Reading lgd_village_gp_crosswalk.parquet ...")
lgd_v <- read_parquet(file.path(repo_root, "data", "release", "lgd_village_gp_crosswalk.parquet")) |>
  mutate(
    # Post-2011 state splits: Telangana (LGD 36) was Census 2011 state 28 (AP);
    # Ladakh (LGD 37) was Census 2011 state 01 (J&K).
    pc11_state_id = case_when(
      state_code == "36" ~ "28",
      state_code == "37" ~ "01",
      TRUE ~ pad_int_code(pc11_state_id, 2L)
    ),
    pc11_village_id = pad_int_code(pc11_village_id, 6L)
  ) |>
  filter(!is.na(pc11_state_id), !is.na(pc11_village_id)) |>
  select(
    pc11_state_id, pc11_village_id,
    state_code, state_name, district_code, district_name,
    block_code, block_name, source_local_body_code, lgd_gp_code, gp_name,
    is_invalidated_census_village
  ) |>
  distinct(pc11_state_id, pc11_village_id, source_local_body_code, .keep_all = TRUE)

# Join all rural Census 2011 villages in SHRUG to LGD GPs, preserving every
# village edge so missing or conflicting constituent mappings are explicit.
joined <- pc11_keys |>
  left_join(lgd_v, by = c("pc11_state_id", "pc11_village_id"), relationship = "many-to-many", na_matches = "never")

shrid_status <- joined |>
  summarise(
    n_villages_in_shrid = n_distinct(pc11_village_id),
    n_missing_gp = sum(is.na(lgd_gp_code)),
    n_distinct_gps = n_distinct(lgd_gp_code, na.rm = TRUE),
    geography_status = case_when(
      n_missing_gp > 0L ~ "missing_constituent_gp",
      n_distinct_gps > 1L ~ "multiple_constituent_gps",
      TRUE ~ "resolved"
    ),
    .by = shrid2
  )

joined <- joined |>
  left_join(shrid_status, by = "shrid2")

withheld_gps <- joined |>
  filter(geography_status != "resolved", !is.na(lgd_gp_code)) |>
  distinct(lgd_gp_code)

crosswalk <- joined |>
  mutate(is_gp_withheld = !is.na(lgd_gp_code) & (lgd_gp_code %in% withheld_gps$lgd_gp_code)) |>
  arrange(pc11_state_id, shrid2, pc11_village_id, lgd_gp_code)

out_path <- file.path(repo_root, "data", "release", "lgd_shrid_crosswalk.parquet")
write_parquet(crosswalk, out_path)

resolved_shrids <- crosswalk |>
  filter(geography_status == "resolved", !is_gp_withheld) |>
  distinct(shrid2, lgd_gp_code)
stopifnot(!anyDuplicated(resolved_shrids$shrid2))

message(
  "Wrote lgd_shrid_crosswalk.parquet: ",
  format(nrow(crosswalk), big.mark = ","), " village-edge rows | ",
  format(n_distinct(crosswalk$shrid2), big.mark = ","), " total rural SHRIDs | ",
  format(nrow(resolved_shrids), big.mark = ","), " cleanly resolved SHRIDs across ",
  format(n_distinct(resolved_shrids$lgd_gp_code), big.mark = ","), " non-withheld GPs"
)
