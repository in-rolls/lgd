# Local Government Directory (LGD) Geography & Crosswalks

Canonical all-India Local Government Directory (LGD) Gram Panchayat catalog, village-to-GP crosswalk, PRI delimitation/change log, and reusable geographic linkage and aggregation primitives for `in-rolls` repositories.

## Upstream source

Raw Parquet snapshots are pulled from [`ramSeraph/opendata`](https://github.com/ramSeraph/opendata) (`lgd-parquet-latest`, official `lgdirectory.gov.in` dump dated **2026-12-08**; invalidated Census villages dated **2026-12-12**; change log dated **2026-03-23**).

## Release tables (`data/release/`)

| File | Row unit | Rows | Description |
|---|---|---:|---|
| `lgd_gram_panchayats.parquet` | Unique `lgd_gp_code` | 258,777 | All-India active Gram Panchayat catalog (31 states/UTs) with district, block, normalized Latin keys, village counts, and missing-block flag |
| `lgd_village_gp_crosswalk.parquet` | Unique `(state_code, village_code, source_local_body_code)` | 694,995 | 640,075 registered GP links and 54,920 unresolved records with Census 2011 & 2001 village codes, block codes, `is_invalidated_census_village`, and `is_multi_gp_village` flags (29,680 multi-GP village edges) |
| `lgd_pri_changes.parquet` | Change / transaction report | 1,329,505 | Official LGD PRI/Localbody renames, splits, merges, ULB conversions, and covered-area changes |
| `lgd_shrid_crosswalk.parquet` | `(pc11_state_id, shrid2, pc11_village_id, source_local_body_code)` | 613,709 | All-India SHRUG 2.0 rural Census 2011 village → LGD GP crosswalk (526,568 cleanly resolved SHRIDs across 225,387 non-withheld GPs, handling post-2011 Telangana/Ladakh state splits) |
| `election_block_lgd_crosswalk.parquet` | `(state, d_ns, b_ns)` | 5,600 | Election `(district, block)` crosswalk from `local_elections/data/master/` to 2026-12-08 LGD codes with `block_match_method` |
| `election_lgd_bridge.parquet` | Unique election `row_id` | 446,471 | All-12-state rural GP-head `row_id → lgd_gp_code` bridge (**324,656 / 72.7%** matched: 157,440 exact-in-block, 134,419 fuzzy-in-block, 32,767 district-fallback, 30 direction-order), with `link_method`, `jaro_distance`, `source_margin`, and `target_margin` |
| `lgd_gp_lifecycle.parquet` | Unique `lgd_gp_code` | 258,777 | LGD boundary reports by GP in 2013–2017, 2018–2022, and 2023 through March 23, 2026 |
| `lgd_gp_renames.parquet` | `(lgd_gp_code, old_name_norm, new_name_norm)` | 3,183 | Distinct name changes between observed versions across 27 states/UTs |

### Village links and council coverage

The catalog includes all type 3 councils in the December 8 register, including
two without village links. The village crosswalk preserves the directory's
`source_local_body_code`. For 54,920 villages in 33 states and territories,
that code is zero and the council name is blank. The mapping file does not
say why the link is missing.

Use `gp_link_status == "registered"` for council totals. Only codes in the
same state's register populate `lgd_gp_code` and count toward
`n_gps_for_village`. Unresolved rows have a missing `lgd_gp_code`.
For SHRUG, use both `geography_status == "resolved"` and `!is_gp_withheld`.

The catalog displays the first district and the first available block among
linked villages. Check `n_districts` and `n_blocks` before assuming unique
coverage. The village records list multiple districts for 139 councils and
multiple blocks for 496. Use the crosswalk for the full set of links.

### Council histories

Of the December councils, 183,048 (70.7%) have no qualifying report from
January 1, 2013 through March 23, 2026 (`change_log_through`). This includes
101,665 with no matching local-body reports at any date (`n_total_events == 0`).
Use `no_recorded_boundary_event_since_2013` in place of
`is_boundary_unchanged_2013_2026`. Gaps in the log, blank operation names
and changes after March leave territorial continuity uncertain.

The boundary counts include reports of creation, partial contribution to a new
council, coverage change, invalidation, and conversion or merger into an urban
local body. Urban conversions and mergers have a separate flag,
`is_ever_ulb_conversion`. Reactivation alone does not count as invalidation.
Counts refer to reports. The same version and operation can appear on
successive days. The rename table compares names in the available versions.

### Election links

Within each state and normalized district and block, the crosswalk displays
the most frequent observed pair of spellings. Ties use C locale sort order.
Of the 5,600 pairs, 947 lack a resolved block and 330 lack a resolved district.

Use only rows with `is_accepted` when joining elections to councils.
A district fallback can propose a code already assigned within a block
that year. The bridge retains 3,984 such proposals for review under
`rejected_target_used_in_block`. It preserves their scores and does
not promote the next candidate. For example, in Bhiwani in 2010,
Kairu-II matched code 28495 exactly. The fallback also proposed 28495
for Kairu-I. That second link remains unresolved.

### Checking the names behind accepted links

For a conservative subset, filter on `strict_name_match`. This preserves
248,587 of the 324,656 accepted proposals across the twelve states.
The original `is_accepted`, scores and proposed codes stay available.
The check follows selection, so it cannot promote another proposal.
It compares the names used by the matcher, including Latin transliterations
where available. It cannot establish geographic identity.

| `name_check` | Rows | What the check found |
| --- | ---: | --- |
| same | 177,407 | Same normalized label |
| one_edit | 71,150 | One insertion, deletion or substitution in a single aligned word with at least five letters on both sides |
| direction_order | 30 | One uniquely supported reversal, as described below |
| review_number | 4,520 | Numeric sequences differ, including one missing sequence |
| review_word_count | 31,177 | Different word counts after punctuation and space normalization |
| review_short_word | 6,651 | At least one changed word under five letters on either side |
| review_spelling | 33,721 | Several edits or several changed words |
| unlinked | 121,815 | Outside the original accepted set |

The first three categories pass. `M.Mallepally` and `G.Mallepally` in
Telangana illustrate why initials matter. A number may also be a list
position, as in Bihar's `13 - SIRISIYA` compared with `Sirisiya`.
Splitting `Basburja` into `Bas Burja` in Rajasthan creates a word-count
difference. Treat review counts as sensitivity checks. The national
[printed-label comparison](https://github.com/in-rolls/local_elections/pull/44)
uses a separately pinned bridge and excludes modeled transliterations.
Its counts answer a different question.

### Matching a direction at the other end of a name

The last pass accepts `West Gudladona` and `Gudladona West` (Andhra
Pradesh, 2020, code 208591). The stem and one fully spelled direction
must agree exactly after case, spacing and Unicode normalization. An
optional comma can separate the two. The pass uses the printed election
name and both directory labels. It keeps initials and numbers intact.

Count distinct IDs before dropping occupied records. Require one election
row in the mapped block and year and one LGD code across both directory
labels. Hold back competing claims on either side, including an otherwise
unique name claimed through two different labels. Preserve earlier links.
In Khagaria, Bihar, मरर उत्तर and उत्तर मरर identify separate directory
codes (96727 and 96740), so this rule accepts neither.

The [national comparison table](https://github.com/in-rolls/local_elections/blob/7ab18808104b1f86bdc3f2986315df32aba48c6a/docs/direction_pairs.csv)
lists the same 30 election-to-directory pairs across 19 codes. For these
rows `link_method` is `unique_direction_order_within_block`. Distances
and margins are empty because they described earlier rejected proposals.
Fifteen rows depend on approximate block names. Use `block_match_method`
to exclude those cases for a sensitivity check.

## Reusable R primitives (`R/linkage.R`)

- `normalize_geo_name(x)` — Latin-ASCII lowercase punctuation-free normalization preserving numbers.
- `match_gram_panchayats(source_df, target_df, max_jaro = 0.15)` — exact `(district_key, block_key)` blocking + typed GP edges (`exact_name_within_block` vs. `mutual_nearest_jaro`), rejecting numeric conflicts (e.g., `Chak 45` vs. `Chak 44`) and reporting `jaro_distance`, `source_margin`, and `target_margin`.
- `sum_or_na()`, `any_or_na()`, `weighted_mean_or_na()` — village-to-GP aggregation helpers that never coerce all-NA groups to zero.

## Reproduce

For the election bridge use the [national election checkout](https://github.com/in-rolls/local_elections/tree/7ab18808104b1f86bdc3f2986315df32aba48c6a)
with `data/master/` and `docs/council_qualifiers.csv` present. The latter
supplies the English, Hindi and Tamil direction vocabulary.

For the SHRUG crosswalk, place the SHRUG 2.0 rural Census key at
`$INDIA_DATA_HOME/shrug/2.0/shrug-pc-keys-dta/pc11r_shrid_key.dta`.
The commands below use the sibling `data` directory.

```sh
make fetch   # download pinned 2026-12-08 LGD Parquet snapshot into data/raw/lgd/
make build   # village crosswalk, council catalog and change log
make build-lifecycle
INDIA_DATA_HOME=../data make build-shrug
LOCAL_ELECTIONS_DIR=../local_elections make build-bridge
make test    # run testthat suite
```
