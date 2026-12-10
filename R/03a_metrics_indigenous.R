#### MODULE 3A: METRICS & CATEGORIZATION (INDIGENOUS) ####

#' Calculate EOO/AOO and categorize species using IUCN standards
#' @param result_indigenous List with clean_data and clean_sf (indigenous records only)
#' @param output_dir Output directory
#' @return result_indigenous with added metrics and categories
calculate_indigenous_metrics <- function(result_indigenous, output_dir = "checkover_output") {
  module <- "MODULE3A_METRICS_IND"
  
  with_log_section(module, {
    log_info("=== MODULE 3A: INDIGENOUS METRICS & IUCN CATEGORIZATION ===", module = module)
    
    cd <- result_indigenous$clean_data
    
    if (nrow(cd) == 0) {
      log_warn("No indigenous data to process.", module = module)
      return(result_indigenous)
    }
    
    log_info("Processing %d species with indigenous records...",
             length(unique(cd$species)),
             module = module)
    
    # Filter to active records for metric computation. Extinct + suppressed
    # records are kept in result_indigenous$clean_data but excluded here so
    # they don't contribute to AOO/EOO/n_records.
    cd_active <- if ("temporal_status" %in% names(cd)) {
      n_excluded <- sum(cd$temporal_status != "active", na.rm = TRUE)
      if (n_excluded > 0L) {
        log_info("Excluding %d non-active records (extinct + suppressed) from metrics.",
                 n_excluded, module = module)
      }
      cd[cd$temporal_status == "active", , drop = FALSE]
    } else cd
    
    # Helper: Calculate EOO
    # Delegates to calc_eoo_km2() in 00_helpers.R, which also returns NA for a
    # hull beyond a hemisphere (s2's whole-sphere answer, Lucian 2026-10).
    .calc_eoo <- function(lon, lat) calc_eoo_km2(lon, lat)
    
    # Helper: Calculate AOO
    # Delegates to calc_aoo_km2() in 00_helpers.R: one equal-area implementation
    # for the whole workflow. The local 0.018-degree lattice this replaced
    # credited every occupied cell a flat 4 km2 regardless of latitude, which
    # overcredited by ~2.4x at 65N (Reviewer 1, 2026-09).
    .calc_aoo <- function(lon, lat) calc_aoo_km2(lon, lat)
    
    # Calculate metrics per species
    log_info("Calculating EOO and AOO...", module = module)
    
    metrics <- cd_active %>%
      group_by(species) %>%
      summarise(
        n_records = n(),
        # Excludes NA/blank AND `unresolved` — an unresolvable record must not
        # inflate the country count or influence the category.
        n_countries = n_distinct_geo(country),
        # Thresholded: blank/NA labels excluded, and a continent must hold >=5
        # records AND >=5% of this species' labelled records. Stops a single
        # stray or unlabelled record from making a species "cosmopolitan"
        # (Lucian, 2026-07). See count_continents() in 00_helpers.R.
        n_continents = count_continents(continents),
        # The same, with Europe and Asia as one landmass: what the category
        # reads (continent_landmass(), Lucian 2026-12).
        n_landmasses = count_landmasses(continents),
        n_localities = n_distinct_localities(longitude, latitude),
        eoo_km2 = .calc_eoo(longitude, latitude),
        aoo_km2 = .calc_aoo(longitude, latitude),
        .groups = "drop"
      )
    
    # IUCN Categorization. The area decides (Lucian, 2026-12):
    # Endemic: < 3 distinct localities, or EOO ≤ 5,000 km² AND ≤ 2 countries,
    #          whatever the continents
    # Cosmopolitan: otherwise, on two or more landmasses (Europe + Asia = one)
    # Regional: the rest
    # Until 2026-12 two continents came first and made a species cosmopolitan
    # whatever its area: Europe + Asia alone did so for the three Pontastacus.

    log_info("Applying IUCN categorization thresholds...", module = module)

    metrics <- metrics %>%
      mutate(
        iucn_category = case_when(
          # <3 distinct localities: short-range endemic by definition. A
          # convex-hull EOO polygon needs >=3 distinct points, so eoo_km2 is NA
          # here (NOT 0). Do NOT let an undefined EOO fall through to "regional" —
          # 1 point is the strict definition of a short-range endemic (Lucian,
          # 2026-06). Counting RECORDS here let 3-5 records at 1-2 localities
          # through to "regional" (8 taxa in 1.0); see n_distinct_localities().
          n_localities < 3 ~ "endemic",
          !is.na(eoo_km2) & eoo_km2 <= 5000 & n_countries <= 2 ~ "endemic",
          n_landmasses > 1 ~ "cosmopolitan",
          TRUE ~ "regional"
        ),
        hydrobasins_level = case_when(
          iucn_category == "endemic" ~ 10L,
          iucn_category == "regional" ~ 8L,
          iucn_category == "cosmopolitan" ~ 6L,
          TRUE ~ 8L
        )
      )
    
    # Log categorization summary
    cat_summary <- table(metrics$iucn_category)
    log_info("=== CATEGORIZATION SUMMARY ===", module = module)
    log_info("Endemic species: %d", cat_summary["endemic"] %||% 0, module = module)
    log_info("Regional species: %d", cat_summary["regional"] %||% 0, module = module)
    log_info("Cosmopolitan species: %d", cat_summary["cosmopolitan"] %||% 0, module = module)
    
    # Detailed breakdown
    for (i in seq_len(nrow(metrics))) {
      log_info("  %s: %s (EOO=%.0f km², n_countries=%d, n_continents=%d) → Level %d",
               metrics$species[i],
               metrics$iucn_category[i],
               metrics$eoo_km2[i],
               metrics$n_countries[i],
               metrics$n_continents[i],
               metrics$hydrobasins_level[i],
               module = module)
    }
    
    # Join back to clean_data
    cd <- cd %>%
      left_join(metrics %>% select(species, eoo_km2, aoo_km2, iucn_category, hydrobasins_level),
                by = "species")
    
    result_indigenous$clean_data <- cd
    
    # Also update clean_sf
    if (!is.null(result_indigenous$clean_sf)) {
      result_indigenous$clean_sf <- result_indigenous$clean_sf %>%
        left_join(metrics %>% select(species, eoo_km2, aoo_km2, iucn_category, hydrobasins_level),
                  by = "species")
    }
    
    # Store metrics table
    result_indigenous$metrics <- metrics
    
    # Save metrics
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
    
    metrics_file <- file.path(output_dir, "indigenous_metrics.tsv")
    write_tsv(metrics, metrics_file)
    log_info("Saved metrics to: %s", metrics_file, module = module)
    
    log_info("Metrics calculation complete.", module = module)
    
    return(result_indigenous)
  })
}