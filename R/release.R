# A village record can exist without a council in the state register.
link_registered_gps <- function(villages, registry) {
  keys <- registry |>
    transmute(state_code = state_code_pri, lgd_gp_code,
              source_key = trimws(lgd_gp_code))
  stopifnot(
    !anyNA(keys), !anyDuplicated(keys$source_key),
    !any(keys$source_key %in% c("", "0"))
  )

  villages |>
    mutate(source_key = trimws(source_local_body_code)) |>
    left_join(keys, by = c("state_code", "source_key"),
              relationship = "many-to-one", na_matches = "never") |>
    select(-source_key) |>
    mutate(
      gp_link_status = if_else(is.na(lgd_gp_code), "unresolved", "registered"),
      n_gps_for_village = n_distinct(lgd_gp_code, na.rm = TRUE),
      is_multi_gp_village = n_gps_for_village > 1L,
      .by = c(state_code, village_code)
    )
}

# Operation names describe the action and sometimes also a previous action.
# For example, "Reactivate an Invalidated Localbody" records a reactivation.
classify_gp_events <- function(events) {
  events |>
    mutate(
      yr = lubridate::year(event_date),
      is_created = startsWith(operation_name, "New PRI Created"),
      is_split_parent = grepl("contributed partly|contributing partly", operation_name),
      is_coverage_changed = grepl("^Coverage of Localbody has Changed|^Change in coverage of PRI", operation_name),
      is_renamed = startsWith(operation_name, "Modify Name"),
      is_hierarchy_changed = grepl("Modify Top|Upper hierarchy", operation_name, ignore.case = TRUE),
      is_invalidated = grepl("^(Invalidate PRI Localbody|((Village Level )?PRI )?Localbody Invalidated)", operation_name),
      is_ulb_conversion = operation_name %in% c("Converted into New Ulb", "Merged into Existing Ulb"),
      is_boundary_event = is_created | is_split_parent | is_coverage_changed |
        is_invalidated | is_ulb_conversion
    )
}

# One observed spelling pair per normalized district and block. Arrow can
# deliver the same input in different orders across parallel scans.
election_block_labels <- function(elections) {
  elections |>
    count(d_ns, b_ns, d_raw, b_raw) |>
    arrange(d_ns, b_ns, desc(n), d_raw, b_raw, .locale = "C") |>
    distinct(d_ns, b_ns, .keep_all = TRUE) |>
    select(-n)
}
