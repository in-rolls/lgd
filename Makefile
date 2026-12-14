.PHONY: fetch build build-shrug build-bridge build-lifecycle test

fetch:
	gh release download lgd-parquet-latest --repo ramSeraph/opendata \
	  --dir data/raw/lgd \
	  -p 'states.2026-12-08.*.parquet' \
	  -p 'districts.2026-12-08.*.parquet' \
	  -p 'subdistricts.2026-12-08.*.parquet' \
	  -p 'blocks.2026-12-08.*.parquet' \
	  -p 'pri_local_bodies.2026-12-08.*.parquet' \
	  -p 'gp_mapping.2026-12-08.*.parquet' \
	  -p 'villages.2026-12-08.*.parquet' \
	  -p 'villages_by_blocks.2026-12-08.*.parquet' \
	  -p 'invalidated_census_villages.2026-12-12.*.parquet' \
	  -p 'changes.2026-03-23.*.parquet' \
	  -p 'transactions.2026-12-08.*.parquet' \
	  -p 'metadata.json'

build:
	Rscript --vanilla scripts/02_build_release.R

build-shrug:
	Rscript --vanilla scripts/03_build_shrug_crosswalk.R

build-bridge:
	Rscript --vanilla scripts/04_bridge_local_elections.R

build-lifecycle:
	Rscript --vanilla scripts/05_build_gp_lifecycle.R

test:
	Rscript --vanilla -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'
