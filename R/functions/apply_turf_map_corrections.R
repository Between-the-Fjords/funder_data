apply_turf_map_corrections <- function(community_clean, turf_map_corrections_fixed, fun_gr = NULL) {
  
  # Start with the community data
  community_corrected <- community_clean
  
  # Rule 4: Handle deletions first (if "delete" in comment)
  # Note: year_expanded contains individual years (one per row after unnest in fix_turf_map_corrections)
  # So each year gets its own row, and the join by year applies corrections to all years in year_expanded
  # Use formatted species names (from_species, to_species) to match community_clean format
  # If to_species is NA because "delete" was removed, use from_species
  deletions <- turf_map_corrections_fixed |>
    filter(str_detect(comment, regex("delete", ignore_case = TRUE))) |>
    filter(!is.na(from_species) | !is.na(to_species)) |>
    select(siteID, blockID, plotID, treatment, year_expanded, from_species, to_species) |>
    # Create a species column (use to_species if from_species is NA, otherwise from_species)
    # This handles cases where to_species became NA when "delete" was moved to comment
    mutate(species_to_delete = coalesce(from_species, to_species)) |>
    # Rename year_expanded to year for joining with community_clean
    select(siteID, blockID, plotID, treatment, year = year_expanded, species = species_to_delete) |>
    filter(!is.na(species))  # Remove any rows where species is still NA
  
  # Remove deleted species
  if (nrow(deletions) > 0) {
    # Check which deletions actually match existing species
    deletion_matches <- community_corrected |>
      semi_join(deletions, by = c("siteID", "blockID", "plotID", "treatment", "year", "species"))
    
    # Check for deletions that don't match any existing species
    deletion_non_matches <- deletions |>
      anti_join(community_corrected, by = c("siteID", "blockID", "plotID", "treatment", "year", "species"))
    
    if (nrow(deletion_non_matches) > 0) {
      warning(
        "Found ", nrow(deletion_non_matches), 
        " deletion instruction(s) for species that don't exist in the data. ",
        "These will be ignored. Use attr(result, 'deletion_non_matches') to review."
      )
      attr(community_corrected, "deletion_non_matches") <- deletion_non_matches
    }
    
    # Remove deleted species (only affects species that actually exist)
    community_corrected <- community_corrected |>
      tidylog::anti_join(deletions, by = c("siteID", "blockID", "plotID", "treatment", "year", "species"))
  }
  
  # Initialize tracking columns
  community_corrected <- community_corrected |>
    mutate(
      is_merged_species = FALSE,
      is_added_increase_row = FALSE
    )
  
  # Rule 1: Change species name (both from_species and to_species exist)
  # year_expanded: Each year from the original year range gets its own row, so corrections apply to all years
  species_changes <- turf_map_corrections_fixed |> 
    filter(!is.na(from_species) & !is.na(to_species)) |> 
    # Exclude deletions: handle NA comments properly (str_detect returns NA for NA values)
    filter(!coalesce(str_detect(comment, regex("delete", ignore_case = TRUE)), FALSE)) |>  
    select(siteID, blockID, plotID, treatment, year = year_expanded, from_species, to_species, is_merge_case) |>
    distinct()
  
  # Apply species name changes
  if (nrow(species_changes) > 0) {
    community_corrected <- community_corrected |>
      # Store original species name before join (for comment tracking)
      mutate(original_species = species) |>
      left_join(species_changes, by = c("siteID", "blockID", "plotID", "treatment", "year", "species" = "from_species")) |>
      mutate(
        # Change species name if to_species is present (join matched)
        species = if_else(!is.na(to_species), to_species, species),
        # Track merge cases: mark rows where species name was changed from a merge case
        is_merged_species = if_else(!is.na(to_species) & coalesce(is_merge_case, FALSE), TRUE, is_merged_species),
        # Add comment tracking species name change (preserve existing comments)
        # Use original_species (before change) and to_species (new name) for the comment
        comments = if_else(
          !is.na(to_species),
          if_else(
            is.na(comments) | comments == "",
            paste0("Species name changed from ", original_species, " to ", to_species, " (turf map correction)"),
            paste0(comments, "; Species name changed from ", original_species, " to ", to_species, " (turf map correction)")
          ),
          comments
        )
      ) |>
      select(-to_species, -is_merge_case, -original_species)
    
    # Merge duplicate species created by renaming
    # (when species A is renamed to species B, but species B already exists)
    key_cols <- c("siteID", "blockID", "plotID", "treatment", "year", "species")
    
    # Find duplicates
    duplicate_keys <- community_corrected |>
      group_by(across(all_of(key_cols))) |>
      filter(n() > 1) |>
      ungroup() |>
      select(all_of(key_cols)) |>
      distinct()
    
    if (nrow(duplicate_keys) > 0) {
      message("Merging ", nrow(duplicate_keys), " duplicate species groups created by renaming")
      
      # Separate duplicates from non-duplicates
      duplicates <- community_corrected |>
        semi_join(duplicate_keys, by = key_cols)
      
      non_duplicates <- community_corrected |>
        anti_join(duplicate_keys, by = key_cols)
      
      # Merge duplicates: sum cover, combine comments, take first value of other columns
      # Get all column names except the ones we handle specially
      other_cols <- setdiff(names(community_corrected), c(key_cols, "cover", "comments", "is_merged_species"))
      
      merged_duplicates <- duplicates |>
        group_by(across(all_of(key_cols))) |>
        summarise(
          cover = sum(cover, na.rm = TRUE),
          # Combine unique non-NA comments, then add merge note
          comments = {
            unique_comments <- unique(na.omit(comments))
            unique_comments <- unique_comments[unique_comments != ""]
            combined <- if (length(unique_comments) > 0) paste(unique_comments, collapse = "; ") else ""
            # Add merge note
            merge_note <- "Species merged (duplicate after renaming, covers summed)"
            if (combined != "") paste0(combined, "; ", merge_note) else merge_note
          },
          is_merged_species = TRUE,
          # Take first non-NA value for all other columns
          across(all_of(other_cols), ~ first(na.omit(.x))),
          .groups = "drop"
        )
      
      # Recombine
      community_corrected <- bind_rows(non_duplicates, merged_duplicates)
    }
  }

  # Global and site-wide taxonomic rules:
  # 1) All Tof.* species should always be Tof.pus across all sites and years
  # 2) Ver.ser should always be Ver.alp at Skjelingahaugen across all years
  community_corrected <- community_corrected |>
    mutate(
      global_rule_old = species,
      species = case_when(
        str_detect(species, "^Tof\\.") & species != "Tof.pus" ~ "Tof.pus",
        siteID == "Skjelingahaugen" & species == "Ver.ser" ~ "Ver.alp",
        TRUE ~ species
      ),
      comments = case_when(
        global_rule_old != species & species == "Tof.pus" ~ if_else(
          is.na(comments) | comments == "",
          paste0("Species name changed from ", global_rule_old, " to Tof.pus (global rule)"),
          paste0(comments, "; Species name changed from ", global_rule_old, " to Tof.pus (global rule)")
        ),
        global_rule_old != species & species == "Ver.alp" ~ if_else(
          is.na(comments) | comments == "",
          "Species name changed from Ver.ser to Ver.alp (site-wide rule at Skjelingahaugen)",
          paste0(comments, "; Species name changed from Ver.ser to Ver.alp (site-wide rule at Skjelingahaugen)")
        ),
        TRUE ~ comments
      )
    ) |>
    select(-global_rule_old)

  # Merge any duplicate species created by global/site-wide rules
  key_cols <- c("siteID", "blockID", "plotID", "treatment", "year", "species")
  global_dup_keys <- community_corrected |>
    group_by(across(all_of(key_cols))) |>
    filter(n() > 1) |>
    ungroup() |>
    select(all_of(key_cols)) |>
    distinct()

  if (nrow(global_dup_keys) > 0) {
    message("Merging ", nrow(global_dup_keys), " duplicate species groups created by global/site-wide rules")
    other_cols <- setdiff(names(community_corrected), c(key_cols, "cover", "comments", "is_merged_species"))

    merged_global_dups <- community_corrected |>
      semi_join(global_dup_keys, by = key_cols) |>
      group_by(across(all_of(key_cols))) |>
      summarise(
        cover = sum(cover, na.rm = TRUE),
        comments = {
          unique_comments <- unique(na.omit(comments))
          unique_comments <- unique_comments[unique_comments != ""]
          combined <- if (length(unique_comments) > 0) paste(unique_comments, collapse = "; ") else ""
          merge_note <- "Species merged (duplicate after global/site-wide rule, covers summed)"
          if (combined != "") paste0(combined, "; ", merge_note) else merge_note
        },
        is_merged_species = TRUE,
        across(all_of(other_cols), ~ first(na.omit(.x))),
        .groups = "drop"
      )

    community_corrected <- bind_rows(
      community_corrected |> anti_join(global_dup_keys, by = key_cols),
      merged_global_dups
    )
  }

  # Rule 2: Adjust cover for to_species (increase or decrease)
  # year_expanded: Each year from the original year range gets its own row, so corrections apply to all years
  cover_adjustments_to <- turf_map_corrections_fixed |>
    # Exclude deletions; keep rows with NA comments
    filter(!coalesce(str_detect(comment, regex("delete", ignore_case = TRUE)), FALSE)) |>  # Exclude deletions
    filter(!(is.na(increase_to_cover) & is.na(decrease_to_cover))) |>  # Both NA = skip
    mutate(
      # Determine which species to adjust:
      # - Prefer to_species when present
      # - Fall back to from_species when to_species is missing but we still have a decrease_to_cover
      species_target = case_when(
        !is.na(to_species) ~ to_species,
        is.na(to_species) & !is.na(decrease_to_cover) & !is.na(from_species) ~ from_species,
        TRUE ~ NA_character_
      )
    ) |>
    # Drop rows where we still don't know which species to adjust
    filter(!is.na(species_target)) |>
    select(siteID, blockID, plotID, treatment, year = year_expanded,
           species_target, increase_to_cover, decrease_to_cover) |>
    mutate(
      # Target value for decreases; additive adjustment for increases
      cover_target = decrease_to_cover,
      cover_adjustment = case_when(
        !is.na(increase_to_cover) ~ increase_to_cover,
        !is.na(decrease_to_cover) ~ -decrease_to_cover,
        TRUE ~ NA_real_
      )
    ) |>
    select(siteID, blockID, plotID, treatment, year,
           species = species_target, cover_adjustment, cover_target, increase_to_cover) |>
    distinct()
  
  # For increase_to_cover or cover_target (plain X%): add missing species rows (species absent in that year)
  if (nrow(cover_adjustments_to) > 0) {
    keys <- c("siteID", "blockID", "plotID", "treatment", "year", "species")
    
    existing_keys <- community_corrected |>
      select(all_of(keys)) |>
      distinct()
    
    missing_additions <- cover_adjustments_to |>
      filter(!is.na(increase_to_cover) | !is.na(cover_target)) |>
      select(all_of(keys)) |>
      distinct() |>
      anti_join(existing_keys, by = keys)
    
    if (nrow(missing_additions) > 0) {
      # Create new rows with cover starting at 0; Rule 2 below will then set cover_target or add increase_to_cover
      new_rows <- missing_additions |>
        transmute(
          siteID,
          blockID,
          plotID,
          treatment,
          year,
          species,
          cover = 0,
          is_merged_species = FALSE,
          is_added_increase_row = TRUE
        )
      
      community_corrected <- bind_rows(community_corrected, new_rows)
    }
  }
  
  # Track cases where cover would go below 0
  negative_cover_cases_to <- NULL
  
  # Apply cover adjustments for to_species
  if (nrow(cover_adjustments_to) > 0) {
    community_corrected <- community_corrected |>
      left_join(cover_adjustments_to, by = c("siteID", "blockID", "plotID", "treatment", "year", "species")) |>
      mutate(
        cover_original = cover,
        cover = case_when(
          !is.na(cover_target) ~ cover_target,
          !is.na(cover_adjustment) ~ cover + cover_adjustment,
          TRUE ~ cover
        ),
        comments = case_when(
          # Newly added species/year rows for cover_target (plain X%)
          !is.na(cover_target) & is_added_increase_row ~ if_else(
            is.na(comments) | comments == "",
            paste0("Species/year added and cover set to ", cover_target, "% (turf map correction)"),
            paste0(comments, "; Species/year added and cover set to ", cover_target, "% (turf map correction)")
          ),
          # Existing species with cover_target
          !is.na(cover_target) ~ if_else(
            is.na(comments) | comments == "",
            paste0("Cover set to ", cover_target, "% (from ", cover_original, "%) (turf map correction)"),
            paste0(comments, "; Cover set to ", cover_target, "% (from ", cover_original, "%) (turf map correction)")
          ),
          # Newly added species/year rows for increase_to_cover
          !is.na(cover_adjustment) & is_added_increase_row ~ if_else(
            is.na(comments) | comments == "",
            paste0("Species/year added and cover set to ", cover, "% (turf map correction)"),
            paste0(comments, "; Species/year added and cover set to ", cover, "% (turf map correction)")
          ),
          # Existing species with increase_to_cover
          !is.na(cover_adjustment) ~ if_else(
            is.na(comments) | comments == "",
            paste0("Cover adjusted by ", cover_adjustment, "% (from ", cover_original, "%) (turf map correction)"),
            paste0(comments, "; Cover adjusted by ", cover_adjustment, "% (from ", cover_original, "%) (turf map correction)")
          ),
          TRUE ~ comments
        )
      )
    
    # Track cases where cover goes below 0
    negative_cover_cases_to <- community_corrected |>
      filter((!is.na(cover_adjustment) | !is.na(cover_target)) & cover < 0) |>
      select(siteID, blockID, plotID, treatment, year, species, cover_original, cover_adjustment, cover_target, cover_new = cover) |>
      mutate(rule = "Rule 2 (to_species cover adjustment)")
    
    # Set cover to 0 if it goes below 0 (temporary - user will review)
    community_corrected <- community_corrected |>
      mutate(cover = if_else(cover < 0, 0, cover)) |>
      select(-cover_original, -cover_adjustment, -cover_target, -increase_to_cover)
  }

  # Cover split rule for Ulv2B:
  # - 2019: Agr.cap has 20%, Ant.odo missing -> split Agr.cap cover equally between Agr.cap and Ant.odo
  # - 2022: Ant.odo has 30%, Agr.cap missing -> split Ant.odo cover equally between Ant.odo and Agr.cap
  cover_splits <- tibble::tribble(
    ~plotID, ~year, ~source_species, ~added_species,
    "Ulv2B", 2019, "Agr.cap", "Ant.odo",
    "Ulv2B", 2022, "Ant.odo", "Agr.cap"
  )

  for (i in seq_len(nrow(cover_splits))) {
    sp_plot <- cover_splits$plotID[i]
    sp_year <- cover_splits$year[i]
    sp_src <- cover_splits$source_species[i]
    sp_add <- cover_splits$added_species[i]

    src_row <- community_corrected |>
      filter(plotID == sp_plot, year == sp_year, species == sp_src)
    add_exists <- community_corrected |>
      filter(plotID == sp_plot, year == sp_year, species == sp_add) |>
      nrow() > 0

    if (nrow(src_row) == 1 && !add_exists && !is.na(src_row$cover)) {
      orig_cover <- src_row$cover
      half_cover <- orig_cover / 2

      community_corrected <- community_corrected |>
        mutate(
          cover = if_else(
            plotID == sp_plot & year == sp_year & species == sp_src,
            half_cover,
            cover
          ),
          comments = if_else(
            plotID == sp_plot & year == sp_year & species == sp_src,
            if_else(
              is.na(comments) | comments == "",
              paste0("Cover split equally with ", sp_add, " (from ", orig_cover, "% to ", half_cover, "%) (turf map correction)"),
              paste0(comments, "; Cover split equally with ", sp_add, " (from ", orig_cover, "% to ", half_cover, "%) (turf map correction)")
            ),
            comments
          )
        ) |>
        bind_rows(
          tibble::tibble(
            siteID = src_row$siteID,
            blockID = src_row$blockID,
            plotID = sp_plot,
            treatment = src_row$treatment,
            year = sp_year,
            species = sp_add,
            cover = half_cover,
            comments = paste0(
              "Species/year added with cover ", half_cover,
              "% (split equally from ", sp_src, " ", orig_cover, "%) (turf map correction)"
            ),
            is_merged_species = FALSE,
            is_added_increase_row = TRUE
          )
        )
    }
  }

  # Rule: Add missing species where no cover percentage is specified
  # Impute cover as the mean of the 2 closest years for that species in that plot
  # (preferably 1 year before and 1 year after; if first/last year, 2 years after/before)
  additions_no_cover <- turf_map_corrections_fixed |>
    filter(is.na(from_species) & !is.na(to_species)) |>
    filter(is.na(increase_to_cover) & is.na(decrease_to_cover)) |>
    filter(!coalesce(str_detect(comment, regex("delete", ignore_case = TRUE)), FALSE)) |>
    select(siteID, blockID, plotID, treatment, year = year_expanded, species = to_species) |>
    distinct()

  if (nrow(additions_no_cover) > 0) {
    keys <- c("siteID", "blockID", "plotID", "treatment", "year", "species")

    existing_keys <- community_corrected |>
      select(all_of(keys)) |>
      distinct()

    missing_no_cover <- additions_no_cover |>
      anti_join(existing_keys, by = keys)

    if (nrow(missing_no_cover) > 0) {
      # Use pre-addition observed covers per plot and species
      obs_covers <- community_corrected |>
        filter(!is.na(cover)) |>
        group_by(plotID, species, year) |>
        summarise(cover = mean(cover, na.rm = TRUE), .groups = "drop")

      imputed_rows <- missing_no_cover |>
        rowwise() |>
        mutate(
          imputed = list({
            cur_plot <- plotID
            cur_sp <- species
            cur_yr <- year

            sp_obs <- obs_covers |>
              filter(plotID == cur_plot, species == cur_sp, year != cur_yr)

            before <- sp_obs |>
              filter(year < cur_yr) |>
              arrange(desc(year))
            after <- sp_obs |>
              filter(year > cur_yr) |>
              arrange(year)

            ref <- if (nrow(before) >= 1 && nrow(after) >= 1) {
              bind_rows(slice(before, 1), slice(after, 1))
            } else if (nrow(before) >= 1) {
              slice_head(before, n = 2)
            } else if (nrow(after) >= 1) {
              slice_head(after, n = 2)
            } else {
              sp_obs[0, ]
            }

            if (nrow(ref) > 0) {
              list(
                cover = round(mean(ref$cover), 1),
                ref_years = paste(sort(ref$year), collapse = ", ")
              )
            } else {
              list(cover = NA_real_, ref_years = NA_character_)
            }
          }),
          cover = imputed$cover,
          ref_years = imputed$ref_years
        ) |>
        ungroup() |>
        select(-imputed)

      unmatched_imputations <- imputed_rows |>
        filter(is.na(cover)) |>
        select(-cover, -ref_years)

      if (nrow(unmatched_imputations) > 0) {
        warning(
          "Found ", nrow(unmatched_imputations),
          " added species without cover that have no observations in any other year of that plot. ",
          "These were skipped. Use attr(result, 'unmatched_imputations') to review."
        )
        attr(community_corrected, "unmatched_imputations") <- unmatched_imputations
      }

      new_imputed_rows <- imputed_rows |>
        filter(!is.na(cover)) |>
        transmute(
          siteID,
          blockID,
          plotID,
          treatment,
          year,
          species,
          cover,
          comments = paste0(
            "Species/year added with imputed cover ", cover,
            "% (mean of ", ref_years, ") (turf map correction)"
          ),
          is_merged_species = FALSE,
          is_added_increase_row = TRUE
        )

      if (nrow(new_imputed_rows) > 0) {
        community_corrected <- bind_rows(community_corrected, new_imputed_rows)
      }
    }
  }
  
  # Rule 3: Decrease cover from from_species (only if decrease_from_cover is not NA)
  # year_expanded: Each year from the original year range gets its own row, so corrections apply to all years
  cover_adjustments_from <- turf_map_corrections_fixed |>
    filter(!is.na(from_species) & is.na(to_species)) |>
    filter(!is.na(decrease_from_cover)) |>  # Only if decrease_from_cover has a value
    # Exclude deletions: handle NA comments properly (str_detect returns NA for NA values)
    filter(!coalesce(str_detect(comment, regex("delete", ignore_case = TRUE)), FALSE)) |>
    select(siteID, blockID, plotID, treatment, year = year_expanded, from_species, decrease_from_cover) |>
    # Set explicit target cover (not a delta)
    mutate(cover_target = decrease_from_cover) |>
    select(siteID, blockID, plotID, treatment, year, species = from_species, cover_target) |>
    distinct()
  
  # Track cases where cover would go below 0
  negative_cover_cases_from <- NULL
  
  # Apply cover adjustments for from_species
  if (nrow(cover_adjustments_from) > 0) {
    community_corrected <- community_corrected |>
      left_join(cover_adjustments_from, by = c("siteID", "blockID", "plotID", "treatment", "year", "species")) |>
      mutate(
        cover_original = cover,
        cover = if_else(!is.na(cover_target), cover_target, cover),
        # Add comment tracking cover set action (preserve existing comments)
        comments = if_else(
          !is.na(cover_target),
          if_else(
            is.na(comments) | comments == "",
            paste0("Cover set to ", cover_target, "% (from ", cover_original, "%) (turf map correction)"),
            paste0(comments, "; Cover set to ", cover_target, "% (from ", cover_original, "%) (turf map correction)")
          ),
          comments
        )
      )
    
    # Track cases where cover goes below 0
    negative_cover_cases_from <- community_corrected |>
      filter(!is.na(cover_target) & cover < 0) |>
      select(siteID, blockID, plotID, treatment, year, species, cover_original, cover_target, cover_new = cover) |>
      mutate(rule = "Rule 3 (from_species cover set to target)")
    
    # Set cover to 0 if it goes below 0 (temporary - user will review)
    community_corrected <- community_corrected |>
      mutate(cover = if_else(cover < 0, 0, cover)) |>
      select(-cover_original, -cover_target)
  }
  
  # Combine and report negative cover cases
  negative_cover_cases <- bind_rows(
    negative_cover_cases_to,
    negative_cover_cases_from
  )

  # For rows added for increase_to_cover, rescue plot/year-level info
  # from other species in the same siteID/blockID/plotID/treatment/year
  plot_year_keys <- c("siteID", "blockID", "plotID", "treatment", "year")
  fill_cols <- c(
    "removal", "total_graminoids", "total_forbs", "total_bryophytes",
    "vegetation_height", "moss_height", "litter", "sumcover", "recorder",
    "turfID", "total_lichen", "total_rock", "total_soil", "weather"
  )
  
  # Build a template of non-added rows with plot/year-level information
  template_info <- community_corrected |>
    filter(!is_added_increase_row) |>
    group_by(across(all_of(plot_year_keys))) |>
    summarise(across(all_of(fill_cols), ~ dplyr::first(na.omit(.x)), .names = "{.col}"), .groups = "drop")
  
  # Join template back and fill missing values for added rows only
  if (nrow(template_info) > 0) {
    community_corrected <- community_corrected |>
      left_join(template_info, by = plot_year_keys, suffix = c("", "_tmpl")) |>
      mutate(across(
        all_of(fill_cols),
        ~ if_else(
          is_added_increase_row & (is.na(.x) | (.x == "")),
          coalesce(get(paste0(cur_column(), "_tmpl")), .x),
          .x
        )
      )) |>
      select(-ends_with("_tmpl"))
  }
  
  # Fill missing functional_group values from fun_gr lookup
  if (!is.null(fun_gr) && "functional_group" %in% names(community_corrected)) {
    community_corrected <- community_corrected |>
      left_join(fun_gr, by = "species", suffix = c("", "_lookup")) |>
      mutate(
        functional_group = if_else(
          is.na(functional_group) | functional_group == "",
          functional_group_lookup,
          functional_group
        )
      ) |>
      select(-functional_group_lookup)
  }
  
  if (!is.null(negative_cover_cases) && nrow(negative_cover_cases) > 0) {
    warning(
      "Found ", nrow(negative_cover_cases), 
      " cases where cover would go below 0 after adjustments. ",
      "These have been set to 0. Use attr(result, 'negative_cover_cases') to review."
    )
    attr(community_corrected, "negative_cover_cases") <- negative_cover_cases
  }
  
  # Reorder columns
  community_corrected <- community_corrected |>
    select(
      date,year, siteID, blockID, plotID, treatment, removal,
      functional_group, species, cover,
      total_graminoids, total_forbs, total_bryophytes, 
      vegetation_height, moss_height, litter,
      total_lichen, total_rock, total_soil,
      sumcover, weather, recorder, turfID, 
      comments, is_merged_species, is_added_increase_row
    )
  
  return(community_corrected)
}

