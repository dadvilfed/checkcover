#### MODULE 9: SPECIES PACKAGE EXPORT ####

# ── What a package holds, as its README and file manifest describe it ────────

# The package's file tree, from the files it holds, the package id shown as *.
.package_tree <- function(species_dir, sp_clean) {
  tee <- "├── "; elbow <- "└── "; bar <- "│   "
  lines <- paste0(sp_clean, "/")
  for (d in c("maps", "narratives", "citations")) {
    f <- sort(list.files(file.path(species_dir, d)), method = "radix")
    if (!length(f)) next
    f <- ifelse(startsWith(f, sp_clean), paste0("*", substring(f, nchar(sp_clean) + 1L)), f)
    lines <- c(lines, paste0(tee, d, "/"),
               paste0(bar, ifelse(seq_along(f) == length(f), elbow, tee), f))
  }
  c(lines, paste0(tee, "package_metadata.json"), paste0(tee, "file_manifest.csv"),
    paste0(elbow, "README.md"))
}

# Which map layers a package has, e.g. "AOO, HydroBASINS" when it has no EOO.
.package_map_kinds <- function(files) {
  k <- c(EOO = "EOO", AOO = "AOO", basins = "HydroBASINS")
  have <- vapply(names(k), function(x) any(grepl(paste0("_", x, "\\."), files)), NA)
  if (any(have)) paste(k[have], collapse = ", ") else "none"
}

# The formats among some files, e.g. "Markdown, text, JSON".
.package_formats <- function(files) {
  k <- c(md = "Markdown", txt = "text", json = "JSON", bib = "BibTeX", csv = "CSV", cff = "CFF")
  e <- unique(tolower(tools::file_ext(files)))
  paste(k[intersect(names(k), e)], collapse = ", ")
}

# The lookup tables this revision's names came from: file name, size, sha256.
# The hydronym table moved to WoC in 2026-09 and reaches each run through
# run.json, so the tables can differ between revisions; the manifest says
# which ones a revision used.
.lookup_table_provenance <- function(config) {
  one <- function(path) {
    if (is.null(path) || length(path) != 1L || !nzchar(path) || !file.exists(path)) return(NULL)
    list(file = basename(path), bytes = file.size(path),
         sha256 = digest::digest(file = path, algo = "sha256"))
  }
  out <- list(hydrobasins = one(config$dictionaries$hydrobasins),
              feow        = one(config$dictionaries$feow),
              vernaculars = one(config$vernaculars$path))
  out[!vapply(out, is.null, logical(1))]
}

# file_manifest.csv: every file of the package but the manifest itself, its
# path relative to the package folder, size and md5. 1.0 recorded the server's
# absolute path (/data/output/1.0/<id>/maps/...), which says nothing to a
# reader and changes with the mount; it also left out README.md.
.package_file_manifest <- function(files, sp_clean) {
  rel <- sub(paste0("^.*?/", sp_clean, "/"), "", files, perl = TRUE)
  data.frame(filename = basename(files), filepath = rel, size_bytes = file.size(files),
             file_type = tools::file_ext(files), md5 = unname(tools::md5sum(files)),
             stringsAsFactors = FALSE)
}

#' Export individual species packages with maps, narratives, and citations
#' @param scenario_table Scenario detection table
#' @param all_maps Maps result object
#' @param all_narratives Narratives result object
#' @param all_citations Citations result object
#' @param vernacular_lookup Vernacular names lookup
#' @param output_dir Output directory
#' @return List of packaged species
export_species_packages <- function(ctx,
                                    scenario_table,
                                    all_maps,
                                    canonical_narratives,  # ✅ CHANGED
                                    all_citations,
                                    vernacular_lookup = NULL,
                                    reports_dir = NULL) {
  # ctx          : RunContext from Session 1 (carries version, paths, outcomes)
  # reports_dir  : Where the per-species report JSONs from 03c/04c live.
  #                Typically run_env$run_dir from checkcover_main.R.
  
  if (!inherits(ctx, "RunContext")) {
    stop("export_species_packages: ctx must be a RunContext (got class '",
         paste(class(ctx), collapse = "/"), "')")
  }
  validate_RunContext(ctx, expected_phase = "post_change_detection")
  if (is.null(reports_dir)) {
    stop("export_species_packages: reports_dir is required (path where 03c/04c wrote per-species report JSONs)")
  }
  
  framework_version <- ctx$framework_version
  module <- "MODULE9_PACKAGING"
  
  
  with_log_section(module, {
    log_info("=== MODULE 9: SPECIES PACKAGE EXPORT ===", module = module)
    
    # ── v3 metadata helpers (Phase 4B) ──────────────────────────────────────
    # Read a per-species report JSON from disk; NULL if absent (e.g. scenario 1
    # species has no non-indigenous report).
    .read_species_report_v3 <- function(scope, sp_clean) {
      f <- file.path(reports_dir, "reports", scope, paste0(sp_clean, ".json"))
      if (!file.exists(f)) return(NULL)
      tryCatch(jsonlite::read_json(f, simplifyVector = TRUE), error = function(e) NULL)
    }
    
    # Build the per-population metrics block per Lucian's v3 spec. Returns the
    # zero/null block when report is NULL (population type absent for species).
    # EOO_method names how the population's EOO is computed: one hull for the
    # native range (IUCN B1), the sum of the Western and Eastern Hemisphere
    # hulls for the non-indigenous range (00_helpers.R; Lucian, 2026-10).
    .build_pop_metrics_v3 <- function(report, eoo_method) {
      if (is.null(report)) {
        # Population absent for this species. Convention (Lucian, 2026-06): an
        # undefined EOO is NA, never 0 — 0 would read as a real "zero area".
        # AOO stays 0 (zero occupancy is a real quantity). trend is null for an
        # empty block (settles the baseline-null vs "stable" inconsistency).
        return(list(
          AOO_km2 = 0L, EOO_km2 = NA_integer_, EOO_method = eoo_method,
          EOO_status = "no_localities",
          records = 0L,
          basins_count = 0L, countries_count = 0L, countries = list(),
          protected_areas_count = 0L, n_clusters = 0L,
          records_post_2000_pct = NA_real_,
          records_in_protected_areas_pct = NA_real_,
          extinctions_count = 0L,
          trend_vs_previous = NA_character_
        ))
      }
      # Parse pipe-separated countries string into a JSON array
      cstr <- report$spatial_context$countries %||% ""
      carr <- if (is.character(cstr) && nzchar(cstr)) {
        parts <- unlist(strsplit(cstr, "\\s*\\|\\s*"))
        as.list(parts[nzchar(parts)])
      } else list()
      
      list(
        AOO_km2 = if (!is.null(report$metrics$aoo_km2) && is.finite(report$metrics$aoo_km2))
          as.integer(round(report$metrics$aoo_km2)) else 0L,
        # EOO is NA (not 0) whenever the convex hull is undefined (<3 non-collinear
        # points). 0 would be indistinguishable from a real zero-area range.
        EOO_km2 = if (!is.null(report$metrics$eoo_km2) && is.finite(report$metrics$eoo_km2))
          as.integer(round(report$metrics$eoo_km2)) else NA_integer_,
        EOO_method = as.character(report$metrics$eoo_method %||% eoo_method),
        # Why a null EOO is null: "fewer_than_3_localities", "exceeds_hemisphere"
        # (a native range no hemisphere contains), or for the hemisphere sum
        # "fewer_than_3_localities_per_hemisphere". A zero-active report carries
        # none: it has no localities.
        EOO_status = if (!is.null(report$metrics$eoo_km2) && is.finite(report$metrics$eoo_km2))
          "computed" else as.character(report$metrics$eoo_status %||% "no_localities"),
        records = report$metrics$n_records %||% 0L,
        basins_count = report$counts$n_hydrobasins %||% 0L,
        countries_count = report$counts$n_countries %||% 0L,
        countries = carr,
        protected_areas_count = report$counts$n_distinct_protected_areas %||% 0L,
        # Renamed from fragmentation_clusters (Lucian, 2026-07): "fragmentation"
        # is reserved for checKOLOGY; in cheCkOVER this is a descriptive spatial
        # signal only. Reads the new spatial_clustering block, old key as fallback.
        n_clusters = (report$spatial_clustering$n_clusters %||%
                      report$fragmentation$n_clusters) %||% 0L,
        # Ship the STATUS alongside the count. n_clusters alone is ambiguous:
        # "not computed" (<5 coords) and "computed, single cluster" both encode
        # as 0, so a consumer cannot tell them apart and any species-analysed
        # total derived from packages disagrees with the module's own totals
        # (484 vs 489 in the 2026-07 extraction). With the status present the
        # packages are self-describing and one consistent set can be reported.
        clustering_status = as.character(
          (report$spatial_clustering$status %||% report$fragmentation$status) %||% "not_computed"),
        records_post_2000_pct = report$temporal$pct_post_2000 %||% NA_real_,
        records_in_protected_areas_pct = report$conservation$protection_percentage %||% NA_real_,
        extinctions_count = report$counts$n_extinctions %||% 0L,
        trend_vs_previous = NA_character_  # null in JSON; v1.0 baseline has no comparison
      )
    }
    
    # The taxon's previous package comes from the SHARED lookup in
    # 00_run_context.R (read_prior_species_aux), so the narrative's version
    # delta (Module 10) reads the same previous values (Lucian bug 5 — single
    # source of truth).
    .read_prior_aux  <- function(sp_clean) read_prior_species_aux(ctx, sp_clean)
    # ────────────────────────────────────────────────────────────────────────
    
    # Per-species output now lives at <root>/<v>/<sp>/ (no run_dir/ middle layer).
    # Lucian's WoC-drop-in invariant: <root>/<v>/<sp>/<maps,narratives,citations,...>
    # Scaffolding (manifest, summary, INDEX) lives at <root>/<v>/checkover/.
    packages_dir <- ctx$current_version_dir
    if (!dir.exists(packages_dir)) dir.create(packages_dir, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(ctx$current_scaffolding_dir)) {
      dir.create(ctx$current_scaffolding_dir, recursive = TRUE, showWarnings = FALSE)
    }
    
    # Active species: only reprocessed + new actually get packaged at this version.
    # Unchanged species are referenced by manifest, not duplicated on disk.
    all_species <- intersect(unique(scenario_table$species[!is.na(scenario_table$species)]),
                             ctx$active_species)
    n_unchanged <- length(ctx$all_species) - length(ctx$active_species)
    log_info("Sparse packaging: %d active species (skipping %d unchanged) at v%s",
             length(all_species), n_unchanged, framework_version, module = module)
    
    # Extract vernacular lookup
    vern_map <- NULL
    if (!is.null(vernacular_lookup)) {
      if (is.list(vernacular_lookup) && "wide" %in% names(vernacular_lookup)) {
        vern_map <- vernacular_lookup$wide
      } else if (is.data.frame(vernacular_lookup)) {
        vern_map <- vernacular_lookup
      }
    }
    
    packaged_species <- list()
    
    for (sp in all_species) {
      log_info("Packaging: %s", sp, module = module)
      
      sp_clean <- make_package_id(sp)
      scenario <- scenario_table$scenario[scenario_table$species == sp][1]
      
      # Create species directory
      species_dir <- file.path(packages_dir, sp_clean)
      if (!dir.exists(species_dir)) dir.create(species_dir, recursive = TRUE, showWarnings = FALSE)
      
      package_files <- list()
      files_count <- 0
      
      # --- 1. MAPS ---
      if (!is.null(all_maps) && sp %in% names(all_maps$maps)) {
        maps_subdir <- file.path(species_dir, "maps")
        if (!dir.exists(maps_subdir)) dir.create(maps_subdir, showWarnings = FALSE)
        
        sp_maps <- all_maps$maps[[sp]]
        
        for (map_type in names(sp_maps)) {
          src_file <- sp_maps[[map_type]]
          
          if (file.exists(src_file)) {
            dst_file <- file.path(maps_subdir, basename(src_file))
            file.copy(src_file, dst_file, overwrite = TRUE)
            package_files[[paste0("map_", map_type)]] <- dst_file
            files_count <- files_count + 1
          }
        }
        
        log_info("  Copied %d map files", length(sp_maps), module = module)
      }
      
      # --- 2. NARRATIVES (FROM CANONICAL) ---
      if (!is.null(canonical_narratives) && sp %in% names(canonical_narratives$narratives)) {
        narratives_subdir <- file.path(species_dir, "narratives")
        if (!dir.exists(narratives_subdir)) dir.create(narratives_subdir, showWarnings = FALSE)
        
        sp_narratives <- canonical_narratives$narratives[[sp]]
        
        # Copy canonical markdown (full template)
        if (!is.null(sp_narratives$canonical_markdown) && file.exists(sp_narratives$canonical_markdown)) {
          dst_file <- file.path(narratives_subdir, basename(sp_narratives$canonical_markdown))
          file.copy(sp_narratives$canonical_markdown, dst_file, overwrite = TRUE)
          package_files$narrative_canonical <- dst_file
          files_count <- files_count + 1
        }
        
        # Copy formal narrative TXT (Section 5)
        if (!is.null(sp_narratives$formal_text) && file.exists(sp_narratives$formal_text)) {
          dst_file <- file.path(narratives_subdir, basename(sp_narratives$formal_text))
          file.copy(sp_narratives$formal_text, dst_file, overwrite = TRUE)
          package_files$narrative_text <- dst_file
          files_count <- files_count + 1
        }
        
        # Copy formal narrative JSON (Section 5)
        if (!is.null(sp_narratives$formal_json) && file.exists(sp_narratives$formal_json)) {
          dst_file <- file.path(narratives_subdir, basename(sp_narratives$formal_json))
          file.copy(sp_narratives$formal_json, dst_file, overwrite = TRUE)
          package_files$narrative_json <- dst_file
          files_count <- files_count + 1
        }
        
        log_info("  Copied %d narrative files", 3, module = module)
      }
      
      # --- 3. CITATIONS ---
      if (!is.null(all_citations) && sp %in% names(all_citations$citations)) {
        citations_subdir <- file.path(species_dir, "citations")
        if (!dir.exists(citations_subdir)) dir.create(citations_subdir, showWarnings = FALSE)
        
        sp_citations <- all_citations$citations[[sp]]
        
        if (!is.null(sp_citations$files)) {
          for (src_file in sp_citations$files) {
            if (file.exists(src_file)) {
              dst_file <- file.path(citations_subdir, basename(src_file))
              file.copy(src_file, dst_file, overwrite = TRUE)
              
              ext <- tools::file_ext(src_file)
              package_files[[paste0("citation_", ext)]] <- dst_file
              files_count <- files_count + 1
            }
          }
          
          log_info("  Copied %d citation files", length(sp_citations$files), module = module)
        }
      }
      
      # --- 4. METADATA ---
      # Extract vernacular
      vernacular_string <- NA_character_
      if (!is.null(vern_map) && "species" %in% names(vern_map)) {
        idx <- match(sp, vern_map$species)
        if (!is.na(idx) && "vernacular_string" %in% names(vern_map)) {
          raw_v <- vern_map$vernacular_string[idx]
          if (!is.na(raw_v) && nzchar(raw_v)) {
            vernacular_string <- gsub("^[\"\u2018\u2019\u201C\u201D]+|[\"\u2018\u2019\u201C\u201D]+$", "", raw_v)
          }
        }
      }
      
      # Scenario description
      scenario_desc <- switch(
        as.character(scenario),
        "1" = "Indigenous population only",
        "2" = "Non-indigenous population only",
        "3" = "Both indigenous and non-indigenous populations",
        "Unknown scenario"
      )
      
      # Read per-population reports from disk (one or both may be present per scenario)
      ind_rep <- .read_species_report_v3("indigenous",     sp_clean)
      non_rep <- .read_species_report_v3("non_indigenous", sp_clean)
      
      # Phase 5: prior-version manifest lookup (real is_baseline / previous_version / trend)
      tax <- .read_prior_aux(sp_clean)
      
      # Build per-population metric blocks, then patch trends from the manifest data
      ind_block <- .build_pop_metrics_v3(ind_rep, CHECKOVER_EOO_METHOD_NATIVE)
      non_block <- .build_pop_metrics_v3(non_rep, CHECKOVER_EOO_METHOD_NI)
      # trend_vs_previous: the AOO class against the taxon's previous package
      # (trend_vs_previous_block() in 00_run_context.R). Null for a population
      # absent now and before; "decrease" when it was present before and has no
      # active record now (Cambarus veitchorum, AOO 4 -> 0, read null in 1.1).
      ind_block$trend_vs_previous <- trend_vs_previous_block(
        ind_block$records, ind_block$AOO_km2, tax$prior_aoo_indigenous)
      non_block$trend_vs_previous <- trend_vs_previous_block(
        non_block$records, non_block$AOO_km2, tax$prior_aoo_non_indigenous)

      # Zero-basins guard (Lucian bug 4): a basin layer must never ship when
      # basins_count == 0. Module 8 already refrains from generating one for a
      # zero-active species, but a stale file can still arrive by sparse-version
      # inheritance from a prior snapshot that had basins. Strip any basin map
      # files (and their package_files entries) so disk, contents.maps and the
      # manifest all agree with basins_count == 0.
      total_basins <- (ind_block$basins_count %||% 0L) + (non_block$basins_count %||% 0L)
      if (isTRUE(total_basins == 0L)) {
        maps_subdir <- file.path(species_dir, "maps")
        if (dir.exists(maps_subdir)) {
          basin_files <- list.files(maps_subdir, pattern = "_basins\\.(geojson|kml)$",
                                    full.names = TRUE, ignore.case = TRUE)
          if (length(basin_files) > 0) {
            unlink(basin_files)
            log_info("  Zero basins: removed %d stale basin layer file(s)",
                     length(basin_files), module = module)
          }
        }
        drop_keys <- grep("basins", names(package_files), value = TRUE, ignore.case = TRUE)
        for (k in drop_keys) package_files[[k]] <- NULL
      }
      
      # Temporal coverage = union of years across both populations
      year_mins <- c(ind_rep$temporal$year_min, non_rep$temporal$year_min)
      year_mins <- year_mins[is.finite(year_mins)]
      year_maxs <- c(ind_rep$temporal$year_max, non_rep$temporal$year_max)
      year_maxs <- year_maxs[is.finite(year_maxs)]
      first_year <- if (length(year_mins) > 0L) as.integer(min(year_mins)) else NA_integer_
      last_year  <- if (length(year_maxs) > 0L) as.integer(max(year_maxs)) else NA_integer_
      
      # Type locality presence (sourced from indigenous report only — type
      # localities are by definition native)
      tlp <- if (!is.null(ind_rep) && !is.null(ind_rep$type_locality_present))
        isTRUE(ind_rep$type_locality_present) else FALSE
      
      # Snapshot block — add previous_version only when this is not a baseline
      snapshot_block <- list(
        version     = framework_version,
        date        = as.character(Sys.Date()),
        is_baseline = tax$is_baseline
      )
      if (!is.null(tax$previous_version)) {
        snapshot_block$previous_version <- tax$previous_version
      }

      # Species-level status. "Extinct" is the zero-active terminal state: no
      # active occurrences remain across ANY population, yet extinctions are
      # documented. This is a DATA-STATE signal, not a biological verdict — a
      # mandatory disclaimer and a MAX integrity flag ride along (Lucian, 2026-06).
      total_active_records <- (ind_block$records %||% 0L) + (non_block$records %||% 0L)
      total_extinctions    <- (ind_block$extinctions_count %||% 0L) + (non_block$extinctions_count %||% 0L)
      is_terminal_extinct  <- isTRUE(total_active_records == 0L) && isTRUE(total_extinctions > 0L)
      sp_status            <- if (is_terminal_extinct) "Extinct" else "Extant"

      package_metadata <- list(
        species = sp,
        package_id = sp_clean,
        vernacular_names = vernacular_string,

        snapshot = snapshot_block,

        scenario = scenario,
        scenario_description = scenario_desc,
        status = sp_status,

        metrics = list(
          indigenous     = ind_block,
          non_indigenous = non_block,
          type_locality_present = tlp,
          temporal_coverage = list(
            first_year = first_year,
            last_year  = last_year
          )
        ),
        
        provenance = list(
          source = "World of Crayfish",
          license = "CC-BY-4.0",
          framework = "cheCkOVER",
          framework_version = framework_version,
          # The SOFTWARE that computed this package, as distinct from the
          # revision it belongs to. In every 1.2 package snapshot.version and
          # framework_version carried the same number, so a data refresh and a
          # change of method were indistinguishable (Lucian, 2026-09).
          code_version = ctx$code_version %||% "unknown",
          generated_date = as.character(Sys.Date())
        ),

        # How to cite cheCkOVER: the same reference as preferred-citation in
        # the package's CITATION.cff and on the World of Crayfish site.
        preferred_citation = checkover_reference_metadata(),

        contents = list(
          maps       = list.files(file.path(species_dir, "maps")),
          narratives = list.files(file.path(species_dir, "narratives")),
          citations  = list.files(file.path(species_dir, "citations"))
        )
      )

      # Mandatory disclaimer + max integrity flag for the zero-active terminal
      # state — never let an "Extinct" package read as a biological determination.
      if (is_terminal_extinct) {
        package_metadata$data_disclaimer <- CHECKOVER_EXTINCTION_DISCLAIMER
        package_metadata$integrity_flag  <- "MAX"
      }

      metadata_file <- file.path(species_dir, "package_metadata.json")
      jsonlite::write_json(package_metadata, metadata_file, pretty = TRUE, auto_unbox = TRUE, na = "null")
      package_files$metadata <- metadata_file
      
      # --- 5. README ---
      # Written before the manifest, which lists it. The contents lines and the
      # tree describe the files this package holds: a fixed tree listed EOO
      # layers in the 89 packages of 1.0 that have none, and left out the
      # canonical narrative.
      readme_text <- sprintf(
        "# %s Species Package\n\n",
        sp
      )

      if (!is.na(vernacular_string) && nzchar(vernacular_string)) {
        readme_text <- paste0(readme_text, sprintf("**Common names:** %s\n\n", vernacular_string))
      }

      cts <- package_metadata$contents
      readme_text <- paste0(
        readme_text,
        sprintf("**Scenario:** %s\n", scenario_desc),
        sprintf("**Generated:** %s\n\n", Sys.Date()),
        "## Package Contents\n\n",
        sprintf("- **Maps:** %d files (%s)\n", length(cts$maps), .package_map_kinds(cts$maps)),
        sprintf("- **Narratives:** %d files (%s)\n", length(cts$narratives), .package_formats(cts$narratives)),
        sprintf("- **Citations:** %d files (%s)\n", length(cts$citations), .package_formats(cts$citations)),
        "\n## File Structure\n\n",
        "```\n",
        paste0(.package_tree(species_dir, sp_clean), "\n", collapse = ""),
        "```\n\n",
        "## License\n\n",
        "CC-BY-4.0\n\n",
        "## Citation\n\n",
        "Please cite cheCkOVER as:\n\n",
        "> ", CHECKOVER_REFERENCE$text, "\n\n",
        "The sources of the occurrence records are in the `citations/` folder.\n"
      )

      readme_file <- file.path(species_dir, "README.md")
      writeLines(enc2utf8(readme_text), readme_file, useBytes = TRUE)   # UTF-8 in any locale
      package_files$readme <- readme_file

      # --- 6. MANIFEST ---
      manifest_file <- file.path(species_dir, "file_manifest.csv")
      write.csv(.package_file_manifest(unlist(package_files), sp_clean), manifest_file,
                row.names = FALSE)

      log_info("  Package complete: %d files total", files_count, module = module)
      
      packaged_species[[sp]] <- list(
        directory = species_dir,
        files_count = files_count,
        metadata = package_metadata
      )
    }
    
    # --- OVERALL SUMMARY ---
    summary_data <- list(
      total_species = length(packaged_species),
      generated_date = as.character(Sys.Date()),
      scenarios = list(
        scenario_1 = sum(scenario_table$scenario == 1, na.rm = TRUE),
        scenario_2 = sum(scenario_table$scenario == 2, na.rm = TRUE),
        scenario_3 = sum(scenario_table$scenario == 3, na.rm = TRUE)
      ),
      # Guard the empty case: with 0 active species packaged_species is an empty
      # list, and sum(sapply(list(), ...)) errors "invalid 'type' (list)".
      total_files = if (length(packaged_species) > 0L)
        sum(vapply(packaged_species, function(x) as.integer(x$files_count %||% 0L), integer(1)))
      else 0L,
      package_structure = list(
        maps = "EOO, AOO, HydroBASINS (GeoJSON, KML)",
        narratives = "Human-readable text + structured JSON",
        citations = "JSON, BibTeX, CSV, CFF formats",
        metadata = "package_metadata.json per species",
        manifest = "file_manifest.csv per species"
      )
    )
    
    # Scaffolding artifacts live under <v>/checkover/ — invisible to the WoC frontend
    # (anything not matching the species regex ^[A-Z][a-zA-Z]+_... is ignored).
    summary_file <- file.path(ctx$current_scaffolding_dir, "packaging_summary.json")
    jsonlite::write_json(summary_data, summary_file, pretty = TRUE, auto_unbox = TRUE)
    
    # --- INDEX FILE (for easy browsing) ---
    # Lists only species physically packaged at this version. For the full cohort
    # with outcomes (including unchanged species), readers consult manifest.json.
    index_lines <- c(
      "# cheCkOVER Species Packages Index",
      "",
      sprintf("Version: %s", framework_version),
      sprintf("Generated: %s", Sys.Date()),
      sprintf("Species packaged at this version: %d", length(packaged_species)),
      sprintf("Species in full cohort: %d (see manifest.json for unchanged ones)",
              length(ctx$all_species)),
      "",
      "## Species packaged at this version",
      ""
    )
    
    for (sp in names(packaged_species)) {
      sp_info <- packaged_species[[sp]]
      scenario <- scenario_table$scenario[scenario_table$species == sp][1]
      scenario_badge <- switch(
        as.character(scenario),
        "1" = "[Indigenous]",
        "2" = "[Non-indigenous]",
        "3" = "[Combined]",
        "[Unknown]"
      )
      outcome <- ctx$species_outcomes[[sp]]$outcome %||% "unknown"
      outcome_badge <- sprintf("(%s)", outcome)
      
      index_lines <- c(
        index_lines,
        sprintf("- **%s** %s %s - %d files - `%s/`", 
                sp, scenario_badge, outcome_badge,
                sp_info$files_count, sp_info$metadata$package_id)
      )
    }
    
    index_file <- file.path(ctx$current_scaffolding_dir, "INDEX.md")
    writeLines(index_lines, index_file)
    
    # --- VERSION MANIFEST (this is the consumer-facing source of truth) ---
    # Schema: framework_version + totals + per-species entries (outcome,
    # source_version, fingerprint). Unchanged species get a source_version
    # pointing to a prior version; reprocessed/new point to the current version.
    
    outcome_count <- function(name) {
      sum(vapply(ctx$species_outcomes, \(o) identical(o$outcome, name), logical(1)))
    }
    
    # Determine prior_version: the most recent prior framework version we've seen.
    # NA_character_ (not NULL) so jsonlite serializes as JSON null, not {}.
    prior_v <- if (length(ctx$prior_versions) > 0L) ctx$prior_versions[1] else NA_character_
    
    # Build per-species manifest entries from ctx$species_outcomes
    species_entries <- list()
    for (sp in names(ctx$species_outcomes)) {
      o <- ctx$species_outcomes[[sp]]
      entry <- list(
        outcome              = o$outcome,
        source_version       = o$source_version,
        # NA_character_ (not NULL) for new species so jsonlite serializes as null, not {}
        prior_source_version = o$prior_source_version %||% NA_character_,
        fingerprint          = o$fingerprint,
        n_records            = o$n_records,
        change_summary       = o$change_summary
      )
      # fingerprint_at_source: the fingerprint of the data the inherited or
      # current artifacts were computed from. Equal to `fingerprint` for new,
      # reprocessed and unchanged taxa. For a "deferred" taxon it is the SOURCE
      # revision's fingerprint while `fingerprint` is the current data's — and
      # the next run compares against fingerprint_at_source, so the pending
      # change stays visible until the taxon is approved and reprocessed.
      entry$fingerprint_at_source <- o$fingerprint_at_source %||% o$fingerprint
      species_entries[[o$species_clean]] <- entry
    }
    
    version_manifest <- list(
      framework         = "cheCkOVER",
      framework_version = framework_version,
      code_version      = ctx$code_version %||% "unknown",
      run_id            = ctx$run_id,
      generated_date    = format(ctx$generated_date, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      prior_version     = prior_v,
      lookup_tables     = .lookup_table_provenance(
        if (exists("CONFIG", envir = globalenv())) get("CONFIG", envir = globalenv()) else NULL),
      totals = list(
        total_species_in_cohort = length(ctx$all_species),
        unchanged               = outcome_count("unchanged"),
        reprocessed             = outcome_count("reprocessed"),
        new                     = outcome_count("new"),
        deferred                = outcome_count("deferred"),
        deferred_new            = outcome_count("deferred_new"),
        active_runtime_species  = length(ctx$active_species)
      ),
      species = species_entries
    )
    
    manifest_path <- file.path(ctx$current_scaffolding_dir, "manifest.json")
    jsonlite::write_json(version_manifest, manifest_path,
                         pretty = TRUE, auto_unbox = TRUE, na = "null")
    
    log_info("Packaging complete: %d species packaged, %d total files",
             length(packaged_species), summary_data$total_files, module = module)
    log_info("Saved summary to: %s", summary_file, module = module)
    log_info("Saved index to: %s", index_file, module = module)
    log_info("Saved manifest to: %s (%d total cohort entries)",
             manifest_path, length(species_entries), module = module) 
    
    return(list(
      packages = packaged_species,
      summary = summary_data
    ))
  })
}

#' Write <rev>/checkover/records_used.tsv — the coordinate-free record list.
#'
#' Replaces the cleaned input table that used to sit in <rev>/checkover/ with
#' exact coordinates (Lucian, 2026-09, UVT server setup, section 05). One row per
#' record that entered a package of THIS revision, after ingest cleaning:
#'
#'   record_id      the source occurrence id (WoCID / occurrenceID)
#'   species        the normalised name the package folder is derived from
#'   state          active | suppressed | extinct
#'   suppressed_by  for a suppressed record, the record_id of the extinction
#'                  claim that masked it; empty otherwise. WoC compares it one to
#'                  one with its own extirpated_by (Lucian, 2026-12).
#'
#' That is all a consumer needs to tell what changed between revisions: the set
#' of ids per species and their state, compared by anti-join. No coordinates, no
#' confidentiality columns, no free text — and the writer refuses to emit any
#' other column, so a later edit cannot widen it by accident.
#'
#' @param ctx RunContext (current_scaffolding_dir must exist).
#' @param branches List of branch result objects, each with $clean_data.
#' @return Path written (invisibly).
write_records_used <- function(ctx, branches, module = "MODULE9_PACKAGES") {
  rows <- lapply(branches, function(b) {
    cd <- b$clean_data
    if (is.null(cd) || nrow(cd) == 0L) return(NULL)
    state <- if ("temporal_status" %in% names(cd)) as.character(cd$temporal_status) else {
      log_warn("records_used: no temporal_status column - every record written as 'active'.",
               module = module)
      rep("active", nrow(cd))
    }
    by <- if ("suppressed_by_extinction" %in% names(cd)) as.character(cd$suppressed_by_extinction)
          else rep(NA_character_, nrow(cd))
    by[state != "suppressed"] <- NA_character_
    data.frame(record_id     = as.character(cd$record_id),
               species       = as.character(cd$species),
               state         = state,
               suppressed_by = by,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows[!vapply(rows, is.null, logical(1))])
  if (is.null(out)) out <- data.frame(record_id = character(), species = character(),
                                      state = character(), suppressed_by = character(),
                                      stringsAsFactors = FALSE)

  # The contract is exactly these four columns. Anything else is a leak.
  stopifnot(identical(names(out), c("record_id", "species", "state", "suppressed_by")))

  bad_state <- !out$state %in% c("active", "suppressed", "extinct")
  if (any(bad_state)) {
    log_warn("records_used: %d record(s) with an unexpected state value.",
             sum(bad_state), module = module)
  }
  n_no_id <- sum(is.na(out$record_id) | !nzchar(out$record_id))
  if (n_no_id > 0L) {
    # A record without an id cannot be anti-joined across revisions. WoC data
    # always carries WoCID; a dataset without occurrenceID will hit this.
    log_warn("records_used: %d record(s) have no record_id.", n_no_id, module = module)
  }

  out <- out[order(out$species, out$record_id), , drop = FALSE]
  if (!dir.exists(ctx$current_scaffolding_dir)) {
    dir.create(ctx$current_scaffolding_dir, recursive = TRUE, showWarnings = FALSE)
  }
  path <- file.path(ctx$current_scaffolding_dir, "records_used.tsv")
  utils::write.table(out, path, sep = "\t", row.names = FALSE, quote = FALSE,
                     na = "", fileEncoding = "UTF-8")
  log_info("Wrote records_used.tsv: %d records across %d species.",
           nrow(out), length(unique(out$species)), module = module)
  invisible(path)
}
