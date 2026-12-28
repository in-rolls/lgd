# Local Government Directory (LGD) Geography & Crosswalks

Canonical all-India Local Government Directory (LGD) Gram Panchayat catalog, village-to-GP crosswalk, PRI delimitation/change log, and reusable geographic linkage and aggregation primitives for `in-rolls` repositories.

## Upstream source

Raw Parquet snapshots are pulled from [`ramSeraph/opendata`](https://github.com/ramSeraph/opendata) (`lgd-parquet-latest`, official `lgdirectory.gov.in` dump dated **2026-12-08**; invalidated Census villages dated **2026-12-12**; change log dated **2026-03-23**).

## Release tables (`data/release/`)

| File | Row unit | Rows | Description |
|---|---|---:|---|
| `lgd_gram_panchayats.parquet` | Unique `lgd_gp_code` | 258,778 | All-India active Gram Panchayat catalog (31 states/UTs) with district, block, normalized Latin keys, village counts, and missing-block flag |
| `lgd_village_gp_crosswalk.parquet` | Unique `(state_code, village_code, lgd_gp_code)` | 694,995 | Village-to-GP crosswalk carrying Census 2011 & 2001 village codes, block codes, `is_invalidated_census_village`, and `is_multi_gp_village` flags (29,680 multi-GP village edges) |
| `lgd_pri_changes.parquet` | Change / transaction event | 1,329,505 | Official LGD PRI/Localbody renames, splits, merges, ULB conversions, and covered-area changes |
| `lgd_shrid_crosswalk.parquet` | `(pc11_state_id, shrid2, pc11_village_id, lgd_gp_code)` | 613,709 | All-India SHRUG 2.0 rural Census 2011 village → LGD GP crosswalk (526,568 cleanly resolved SHRIDs across 225,387 non-withheld GPs, handling post-2011 Telangana/Ladakh state splits) |
| `election_block_lgd_crosswalk.parquet` | `(state, d_ns, b_ns)` | — | Resolved `(district, block)` crosswalk from `local_elections/data/master/` to 2026-12-08 LGD codes with `block_match_method` |
| `election_lgd_bridge.parquet` | Unique election `row_id` | 446,471 | All-12-state rural GP-head `row_id → lgd_gp_code` bridge (**324,626 / 72.7%** matched: 157,440 exact-in-block, 134,419 fuzzy-in-block, 32,767 district-fallback), with `link_method`, `jaro_distance`, `source_margin`, and `target_margin` |
| `lgd_gp_lifecycle.parquet` | Unique `lgd_gp_code` | 258,778 | Official LGD delimitation & boundary-change flags per GP across 2013–2017, 2018–2022, and 2023–2026 (`183,116 / 70.8%` boundary-unchanged 2013–2026) |
| `lgd_gp_renames.parquet` | `(lgd_gp_code, old_name_norm, new_name_norm)` | 3,183 | Official GP rename transitions across 27 states/UTs parsed from LGD version history |

Use only rows with `is_accepted` when joining elections to councils.
A district fallback can propose a code already assigned within a block
that year. The bridge retains 3,984 such proposals for review under
`rejected_target_used_in_block`. It preserves their scores and does
not promote the next candidate. For example, in Bhiwani in 2010,
Kairu-II matched code 28495 exactly. The fallback also proposed 28495
for Kairu-I. That second link remains unresolved.

## Reusable R primitives (`R/linkage.R`)

- `normalize_geo_name(x)` — Latin-ASCII lowercase punctuation-free normalization preserving numbers.
- `match_gram_panchayats(source_df, target_df, max_jaro = 0.15)` — exact `(district_key, block_key)` blocking + typed GP edges (`exact_name_within_block` vs. `mutual_nearest_jaro`), rejecting numeric conflicts (e.g., `Chak 45` vs. `Chak 44`) and reporting `jaro_distance`, `source_margin`, and `target_margin`.
- `sum_or_na()`, `any_or_na()`, `weighted_mean_or_na()` — village-to-GP aggregation helpers that never coerce all-NA groups to zero.

## Reproduce

```sh
make fetch   # download pinned 2026-12-08 LGD Parquet snapshot into data/raw/lgd/
make build   # build data/release/*.parquet
LOCAL_ELECTIONS_DIR=../local_elections make build-bridge
make test    # run testthat suite
```
