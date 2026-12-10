#### MODULE 00_RUN_CONTEXT: SPARSE-VERSIONING FOUNDATIONS ####
#
# Pure helpers for the sparse-versioning refactor (cheCkOVER, May 2026).
#
# Contains:
#   - RunContext_init() + validate_RunContext()
#   - Path construction helpers (current_species_dir, current_scaffolding_dir,
#     species_dir_in)
#   - list_prior_versions() - discovers prior published versions on disk
#   - compute_species_fingerprint() - SHA-256 of canonicalised per-species data
#   - resolve_species_path() - cross-version path lookup via manifest
#
# Depends on:
#   - jsonlite (already a pipeline dep)
#   - digest (de-facto R sha256 library; add to install_missing() if absent)
#
# No side effects, no logging, no global state. Every function is pure and
# testable in isolation. See test_run_context.R for the test suite.
#
# Design ref: refactor_design.md sections 3 + 4 + 5, after Lucian's
# clarifications in checkover-spec-for-david-v4 (per-species folder shape
# stays drop-in compatible with v1.0).
# ──────────────────────────────────────────────────────────────────────────────


# ──────────────────────────────────────────────────────────────────────────────
# CONSTANTS
# ──────────────────────────────────────────────────────────────────────────────

# Columns of `clean_occurrences.tsv` that contribute to the per-species
# fingerprint. Goal: include everything that, if changed, should trigger a
# re-process. Exclude derived fields (taxonomic enrichment) and free-text
# (`comments`) that shouldn't trigger 30-min reruns on typo fixes.
#
# Column order is significant — it determines the canonical TSV string fed
# to sha256. Any reordering changes every fingerprint and triggers full
# reprocessing. Add new columns at the end if needed.
.FINGERPRINT_COLUMNS <- c(
  "record_id",
  "longitude", "latitude", "year",
  "is_extinct", "is_type_locality", "population_status",
  "status.x", "accuracy",
  "doi", "url", "citation", "contributor",
  "confidentiality_level", "is_sensitive",
  # Added for the clean 1.0 (2026-09): input that reaches the packages but was
  # outside the fingerprint, so editing it in WoC left a stale package marked
  # "unchanged".
  #   occurrence_origin   the verbatim value (introduced / invasive / ...), which
  #                       the non-indigenous reports and narratives print; the
  #                       derived native/alien status.x alone missed such edits
  #   country, continents, admin_1
  #                       WoC's curated geography, authoritative since 2026-07:
  #                       country counts, continents, distribution category
  #   extinction_remarks  occurrenceRemarks of records with an extinction claim,
  #                       parsed for the extinction cause in the narrative
  #   citation_all, doi_all, url_all
  #                       every source of a consolidated duplicate group, which
  #                       the bibliography prints; `citation` alone is only the
  #                       surviving record's, so an edit on another member of
  #                       the group went unseen
  "occurrence_origin", "country", "continents", "admin_1", "extinction_remarks",
  "citation_all", "doi_all", "url_all"
)

# Fingerprinted only where the records hold a value: an extinction claim's
# declared radius (2026-11). It changes what a package computes, so an edit
# must rebuild the taxon; but as a fixed column it would add an "NA" cell to
# every record and change every taxon's fingerprint, rebuilding the whole
# cohort for no change in WoC.
.FINGERPRINT_OPTIONAL_COLUMNS <- c("extirpation_buffer")

# Regex Lucian's WoC platform uses to detect version folders. Anything that
# doesn't match `^\d+\.\d+$` is ignored when listing prior versions. Since
# 2026-09 the output root should hold nothing else anyway: runs/, cache/, logs/,
# temporal/ and _registry.json live in CONFIG$state_dir, and the preflight
# warns (refuses, for a service run) about anything else in the output root.
.VERSION_FOLDER_REGEX <- "^[0-9]+\\.[0-9]+$"

#' Which code produced this run.
#'
#' Two facts that must not be conflated: the REVISION (framework_version, e.g.
#' 1.3, a data refresh) and the SOFTWARE that computed it (a git tag, e.g.
#' runtime-1.3). Resolved in order of authority:
#'
#'   1. config$code_tag            — set by a run file (the service passes it)
#'   2. env CHECKOVER_CODE_VERSION — baked into the container image at build time
#'   3. `git describe --tags --always --dirty` — a manual run from a checkout;
#'      "-dirty" means uncommitted changes, which a published run should never
#'      carry
#'   4. "unknown"
#'
#' @param config The CONFIG list.
#' @return character(1)
resolve_code_version <- function(config = NULL) {
  tag <- config$code_tag
  if (!is.null(tag) && length(tag) == 1L && !is.na(tag) && nzchar(tag)) return(as.character(tag))

  env <- Sys.getenv("CHECKOVER_CODE_VERSION", unset = "")
  if (nzchar(env) && env != "unknown") return(env)

  if (nzchar(Sys.which("git"))) {
    g <- tryCatch(suppressWarnings(system2("git", c("describe", "--tags", "--always", "--dirty"),
                                           stdout = TRUE, stderr = FALSE)),
                  error = function(e) character(0))
    if (length(g) == 1L && nzchar(g) && is.null(attr(g, "status"))) return(paste0("git:", g))
  }
  "unknown"
}


# ──────────────────────────────────────────────────────────────────────────────
# RUN CONTEXT
# ──────────────────────────────────────────────────────────────────────────────

#' Initialize a RunContext for a pipeline run
#'
#' Single object carried through every module as the first argument. Modules
#' read from it; only three call sites (init, post-ingest, post-change-detection)
#' are permitted to mutate it. See `validate_RunContext()` for the contract.
#'
#' @param config        Result of sourcing config.R; must contain
#'                      `framework_version` and `root_output_dir`.
#' @param run_id        String identifying this execution (typically
#'                      `config$version`, e.g. "production_v1"). Used for
#'                      logging only — not part of the output path.
#' @param now           POSIXct timestamp; defaults to `Sys.time()`. Override
#'                      in tests for deterministic output.
#'
#' @return RunContext list with S3 class "RunContext".
#' @export
RunContext_init <- function(config, run_id, now = Sys.time()) {
  stopifnot(
    is.list(config),
    !is.null(config$framework_version),
    !is.null(config$root_output_dir),
    is.character(run_id), length(run_id) == 1L
  )

  fv <- as.character(config$framework_version)
  if (!grepl(.VERSION_FOLDER_REGEX, fv)) {
    stop(sprintf("framework_version '%s' does not match %s — sparse versioning will fail",
                 fv, .VERSION_FOLDER_REGEX))
  }

  ctx <- list(
    # Identity
    framework_version       = fv,
    run_id                  = run_id,
    generated_date          = now,

    # Paths (derived from config; caller is responsible for passing absolute
    # paths if needed — we don't normalizePath because that resolves symlinks
    # inconsistently across platforms and would break tempdir-based tests).
    root_output_dir         = config$root_output_dir,
    current_version_dir     = file.path(config$root_output_dir, fv),
    current_scaffolding_dir = file.path(config$root_output_dir, fv, "checkover"),

    # Version history (discovered at init, immutable thereafter)
    prior_versions          = list_prior_versions(config$root_output_dir,
                                                  current_version = fv),

    # Reprocessing override (Lucian, 2026-08). Sparse versioning fingerprints
    # the INPUT DATA, so a code-only change — a new output field, a geometry
    # fix, a renamed key — is invisible to it and unchanged species keep
    # inheriting the old artifacts. This is the escape hatch for that case.
    # FALSE = normal; TRUE = force all; character vector = force those species.
    # Defaults to FALSE so an older config.R without the key still works.
    force_reprocess         = config$force_reprocess %||% FALSE,

    # Which code produced this revision; written into every package and the
    # manifest. See resolve_code_version().
    code_version            = resolve_code_version(config),

    # Option (b): only these taxa may be reprocessed; changes to any other taxon
    # are deferred. NULL = every taxon (cohort semantics). See 01e.
    species_scope           = config$species_scope %||% NULL,

    # Where coordinate-bearing working files live: the run directory, OUTSIDE
    # <rev>/. Set by the orchestrator once the run directory exists.
    work_dir                = NULL,

    # The persistent state directory (coordinate-bearing, never delivered). It
    # keeps each revision's fingerprint input (inputs/<v>/), so a later package
    # can say what changed in its taxon's input since that revision.
    # NULL (a config without one, as in tests) stores nothing.
    state_dir               = if (!is.null(config$state_dir) &&
                                  exists("state_dir_of", mode = "function"))
                                state_dir_of(config) else config$state_dir,

    # Species universe (populated by Phase 1 = ingest, Phase 1.5 = change detection)
    all_species             = NULL,
    active_species          = NULL,
    species_outcomes        = NULL,

    # Logging
    log_module              = "MAIN"
  )

  class(ctx) <- "RunContext"
  ctx
}


#' Validate RunContext field presence at a known pipeline phase
#'
#' Confirms the context has been populated up to the expected pipeline phase.
#' Modules use this as a defensive guard at function entry; tests use it to
#' verify mutation discipline.
#'
#' @param ctx              A RunContext.
#' @param expected_phase   Optional. One of: `"init"` (just constructed),
#'                         `"post_ingest"` (all_species set),
#'                         `"post_change_detection"` (active_species and
#'                         species_outcomes set).
#'
#' @return TRUE invisibly if valid; stops with informative error otherwise.
#' @export
validate_RunContext <- function(ctx, expected_phase = NULL) {
  if (!inherits(ctx, "RunContext")) {
    stop("Argument is not a RunContext (class = ",
         paste(class(ctx), collapse = "/"), ")")
  }

  required <- c("framework_version", "run_id", "generated_date",
                "root_output_dir", "current_version_dir",
                "current_scaffolding_dir", "prior_versions", "log_module")
  missing  <- setdiff(required, names(ctx))
  if (length(missing) > 0L) {
    stop(sprintf("RunContext missing required fields: %s",
                 paste(missing, collapse = ", ")))
  }

  if (is.null(expected_phase)) return(invisible(TRUE))

  if (identical(expected_phase, "init")) {
    return(invisible(TRUE))
  }

  if (identical(expected_phase, "post_ingest")) {
    if (is.null(ctx$all_species)) {
      stop("RunContext: all_species is NULL (expected populated after Phase 1)")
    }
    if (!is.character(ctx$all_species) || length(ctx$all_species) == 0L) {
      stop("RunContext: all_species must be a non-empty character vector after Phase 1")
    }
    return(invisible(TRUE))
  }

  if (identical(expected_phase, "post_change_detection")) {
    if (is.null(ctx$active_species)) {
      stop("RunContext: active_species is NULL (expected populated after Phase 1.5)")
    }
    if (is.null(ctx$species_outcomes)) {
      stop("RunContext: species_outcomes is NULL (expected populated after Phase 1.5)")
    }
    if (!is.list(ctx$species_outcomes)) {
      stop("RunContext: species_outcomes must be a list")
    }
    return(invisible(TRUE))
  }

  stop(sprintf("Unknown expected_phase: '%s'", expected_phase))
}


# ──────────────────────────────────────────────────────────────────────────────
# PATH CONSTRUCTION
# ──────────────────────────────────────────────────────────────────────────────

#' Build a per-species directory path inside a specific version
#'
#' Path semantics (post-refactor): `<root>/<version>/<species_clean>/`.
#' No `species/` intermediate level, per Lucian's WoC drop-in requirement.
#'
#' @param ctx              A RunContext.
#' @param version          Version folder name (e.g. "1.0", "1.1"). No "v" prefix.
#' @param species_clean    Filesystem-safe species name from `make_package_id()`.
#' @param artifact_subpath Optional sub-path within the species folder
#'                         (e.g. "maps/Astacus_astacus_AOO.geojson").
#'
#' @return Absolute path.
#' @export
species_dir_in <- function(ctx, version, species_clean, artifact_subpath = NULL) {
  base <- file.path(ctx$root_output_dir, version, species_clean)
  if (is.null(artifact_subpath)) base else file.path(base, artifact_subpath)
}


#' Build a per-species directory path inside the current run's version
#'
#' Shortcut for `species_dir_in(ctx, ctx$framework_version, species_clean)`.
#' Used by all modules that write fresh artifacts for reprocessed / new species.
#'
#' @export
current_species_dir <- function(ctx, species_clean, artifact_subpath = NULL) {
  species_dir_in(ctx, ctx$framework_version, species_clean, artifact_subpath)
}


# ──────────────────────────────────────────────────────────────────────────────
# PRIOR VERSION DISCOVERY
# ──────────────────────────────────────────────────────────────────────────────

#' Sort key for numeric version comparison (so 1.10 > 1.2, not lexical)
.version_sort_key <- function(v) {
  parts <- as.numeric(strsplit(as.character(v), ".", fixed = TRUE)[[1]])
  if (length(parts) == 1L) parts <- c(parts, 0)
  parts[1] * 1e6 + parts[2]
}


#' List published versions on disk under `<root_dir>`, newest first
#'
#' Walks `<root_dir>` for sub-directories matching the version regex
#' (`^\d+\.\d+$`). Returns them in numeric-descending order. Used by
#' `RunContext_init()` to discover history, and by change detection to
#' walk backwards looking for the last version containing a species.
#'
#' @param root_dir         Pipeline output root.
#' @param current_version  Optional. If supplied, excluded from the returned
#'                         list (you usually don't want the current run to
#'                         be "prior" to itself).
#'
#' @return Character vector of version strings (e.g. c("1.10", "1.9", "1.0")).
#'         Empty character(0) if no prior versions exist.
#' @export
list_prior_versions <- function(root_dir, current_version = NULL) {
  if (!dir.exists(root_dir)) return(character(0))

  all_dirs    <- list.dirs(root_dir, recursive = FALSE, full.names = FALSE)
  version_dirs <- all_dirs[grepl(.VERSION_FOLDER_REGEX, all_dirs)]

  if (length(version_dirs) == 0L) return(character(0))
  keys <- vapply(version_dirs, .version_sort_key, numeric(1))

  # "Prior" means numerically EARLIER, compared by component: 1.10 comes after
  # 1.9, and 1.100 after 1.99. Folders at or after the current version are
  # never a predecessor, so a revision can only inherit from one that precedes
  # it. (The preflight refuses a version that is not after the latest anyway.)
  if (!is.null(current_version)) {
    keep <- keys < .version_sort_key(current_version)
    version_dirs <- version_dirs[keep]; keys <- keys[keep]
  }
  if (length(version_dirs) == 0L) return(character(0))

  unname(version_dirs[order(keys, decreasing = TRUE)])
}


# ──────────────────────────────────────────────────────────────────────────────
# FINGERPRINTING
# ──────────────────────────────────────────────────────────────────────────────

#' Canonicalize a column to stable string form for hashing
#'
#' Type-aware coercion: numerics get fixed-precision formatting, logicals
#' map to "TRUE"/"FALSE"/"NA", strings get trimmed. The goal is that any two
#' columns with semantically identical content produce identical canonical
#' strings, regardless of R's internal type or printing quirks.
.canonicalize_column <- function(x) {
  # Reader-invariant canonicalization. The fingerprint must be identical
  # whether a column arrived as logical/integer/numeric (utils::read.table)
  # or as character (readr::read_tsv with col_character). We normalize on
  # VALUE, not on R type — otherwise hardening the TSV reader silently
  # invalidates every prior fingerprint (May 2026 incident).
  cx <- trimws(as.character(x))
  na_mask <- is.na(x) | cx == "" | cx == "NA"
  
  # Sentinel for NA: a string that cannot occur in real TSV cell content.
  .NA_SENTINEL <- "__CHECKOVER_NA__"
  cx[na_mask] <- .NA_SENTINEL
  
  # Booleans: TRUE/True/true/T -> "true"; FALSE/False/false/F -> "false"
  cx[cx %in% c("TRUE",  "True",  "true",  "T")] <- "true"
  cx[cx %in% c("FALSE", "False", "false", "F")] <- "false"
  
  # Numerics: any value that is textually a finite number, in any form
  # ("2002", "2002.0", "2.5e1", " 25.50 "), -> fixed 6-decimal form.
  # Non-numeric strings pass through untouched.
  num <- suppressWarnings(as.numeric(cx))
  is_num <- !is.na(num) &
    grepl("^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$", cx)
  cx[is_num] <- sprintf("%.6f", num[is_num])
  
  cx[cx == .NA_SENTINEL] <- "NA"
  cx
}


#' The fingerprint's view of a record table: its comparison columns, each in
#' the canonical string form the hash is computed over, rows in input order.
#'
#' compute_species_fingerprint() hashes this frame; the per-version input
#' snapshot stores it, so a record-level comparison sees exactly the
#' differences the fingerprint sees.
#'
#' @param sp_data Records (any number of taxa), post-ingest.
#' @param columns Comparison columns, `.FINGERPRINT_COLUMNS` by default.
#' @param optional Columns added after `columns` only when some record of
#'   `sp_data` holds a value, `.FINGERPRINT_OPTIONAL_COLUMNS` by default.
#' @return A data.frame of character columns.
fingerprint_frame <- function(sp_data, columns = .FINGERPRINT_COLUMNS,
                              optional = .FINGERPRINT_OPTIONAL_COLUMNS) {
  # The occurrence origin (native/alien) is `status` straight out of ingest and
  # becomes `status.x` only when the WoRMS taxonomy join adds its own `status`.
  # Without that join (taxonomy$resolve = FALSE, e.g. the demo) the origin was
  # silently left out of the fingerprint, so a native<->alien correction went
  # unseen. Same column, one name.
  if (!"status.x" %in% names(sp_data) && "status" %in% names(sp_data) &&
      "status.x" %in% columns) {
    sp_data$status.x <- sp_data$status
  }

  # Subset to comparison columns that exist in this slice (preserves `columns` order)
  available_cols <- intersect(columns, names(sp_data))
  if (length(available_cols) == 0L) {
    stop("None of the fingerprint columns are present in sp_data. ",
         "Expected one or more of: ", paste(columns, collapse = ", "))
  }
  for (k in setdiff(intersect(optional, names(sp_data)), available_cols)) {
    if (any(.canonicalize_column(sp_data[[k]]) != "NA")) available_cols <- c(available_cols, k)
  }

  df <- sp_data[, available_cols, drop = FALSE]

  # Canonicalize per-column
  df_canon <- as.data.frame(
    lapply(df, .canonicalize_column),
    stringsAsFactors = FALSE
  )
  names(df_canon) <- available_cols
  df_canon
}


#' Compute a SHA-256 fingerprint of one species' record set
#'
#' Deterministic hash of the per-species data slice, intended as the
#' comparison anchor for sparse versioning. Two runs that produce
#' semantically identical data for a species will produce identical
#' fingerprints; any change in the comparison columns will produce a
#' different fingerprint.
#'
#' Algorithm:
#'   1. Subset to the comparison columns that exist in the input
#'   2. Type-canonicalise each column to stable string form
#'   3. Sort rows by record_id (so input row-order doesn't matter)
#'   4. Concatenate as TSV (tab between cells, newline between rows)
#'   5. SHA-256 hash the result
#'
#' Caller is responsible for filtering to a single species before passing
#' `sp_data` in. The fingerprint is "this set of records", not "this species".
#' The species name is not part of the fingerprint.
#'
#' @param sp_data    Data.frame of records for ONE species, post-ingest.
#'                   Empty / NULL is allowed (produces empty-set fingerprint).
#' @param columns    Optional override of which columns to include.
#'                   Defaults to `.FINGERPRINT_COLUMNS`. Column order is
#'                   significant.
#'
#' @return String of the form "sha256:<64hex>".
#' @export
compute_species_fingerprint <- function(sp_data, columns = .FINGERPRINT_COLUMNS) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("Package 'digest' is required for fingerprinting. Install with install.packages('digest').")
  }

  # Empty / NULL: hash of empty string. Stable across runs.
  if (is.null(sp_data) || nrow(sp_data) == 0L) {
    return(paste0("sha256:",
                  digest::digest("", algo = "sha256", serialize = FALSE)))
  }

  df_canon <- fingerprint_frame(sp_data, columns)

  # Sort rows for row-order independence. Prefer record_id when it actually
  # distinguishes rows; but the DwC-aligned template omits occurrenceID (assigned
  # at upload), so record_id can be uniformly NA — in that case order() on it is
  # a no-op and the fingerprint would depend on input row order. Fall back to a
  # deterministic multi-column sort so the fingerprint is stable regardless of
  # how the rows happened to be ordered on disk. Legacy data with real record_ids
  # keeps its existing sort (and existing fingerprints) unchanged.
  if ("record_id" %in% names(df_canon) &&
      length(unique(df_canon$record_id)) > 1L) {
    df_canon <- df_canon[order(df_canon$record_id), , drop = FALSE]
  } else {
    df_canon <- df_canon[do.call(order, as.list(df_canon)), , drop = FALSE]
  }

  # Concatenate to single TSV string
  rows <- do.call(paste, c(df_canon, sep = "\t"))
  body <- paste(rows, collapse = "\n")

  paste0("sha256:",
         digest::digest(body, algo = "sha256", serialize = FALSE))
}


# ──────────────────────────────────────────────────────────────────────────────
# CROSS-VERSION PATH RESOLUTION
# ──────────────────────────────────────────────────────────────────────────────

#' Resolve a species' artifact path via the version manifest
#'
#' Central lookup for "where do <species>'s artifacts physically live for
#' version <V>?" Reads `<root>/<V>/checkover/manifest.json`, finds the
#' species entry, follows the entry's `source_version` to the actual path.
#'
#' For unchanged species in version V, `source_version` points back to a
#' prior version (where the artifacts actually live). For reprocessed / new
#' species, `source_version == V`.
#'
#' @param ctx                A RunContext.
#' @param species_clean      Filesystem-safe species name.
#' @param artifact_subpath   Optional file within the species folder
#'                           (e.g. "package_metadata.json", "maps/x.geojson").
#' @param version            Optional version to look up; defaults to
#'                           ctx$framework_version. Overriding is useful
#'                           when reading from a prior manifest, e.g. for
#'                           change-detection.
#'
#' @return Absolute path (does NOT check that the file exists).
#' @export
resolve_species_path <- function(ctx, species_clean,
                                 artifact_subpath = NULL,
                                 version = NULL) {
  if (is.null(version)) version <- ctx$framework_version

  manifest_path <- file.path(ctx$root_output_dir, version, "checkover", "manifest.json")

  # If no manifest exists yet (e.g. mid-build of the current version),
  # fall back to assuming the artifact lives in `version` itself.
  if (!file.exists(manifest_path)) {
    return(species_dir_in(ctx, version, species_clean, artifact_subpath))
  }

  manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
  entry <- manifest$species[[species_clean]]
  if (is.null(entry)) {
    stop(sprintf("Species '%s' not found in manifest for v%s",
                 species_clean, version))
  }

  source_v <- entry$source_version
  if (is.null(source_v) || !nzchar(as.character(source_v))) {
    stop(sprintf("Manifest entry for '%s' in v%s has no source_version",
                 species_clean, version))
  }

  species_dir_in(ctx, as.character(source_v), species_clean, artifact_subpath)
}


# ──────────────────────────────────────────────────────────────────────────────
# MANIFEST READ HELPER
# ──────────────────────────────────────────────────────────────────────────────

#' Read a version's manifest, with NULL fallback
#'
#' Convenience read that returns NULL (not stop()) when the file is absent
#' or unreadable. Useful for change detection — walking back through prior
#' versions, some may legitimately not exist.
#'
#' @param ctx       A RunContext.
#' @param version   Version string (e.g. "1.0").
#' @return Parsed manifest as a list, or NULL.
#' @export
read_version_manifest <- function(ctx, version) {
  path <- file.path(ctx$root_output_dir, as.character(version),
                    "checkover", "manifest.json")
  if (!file.exists(path)) return(NULL)
  tryCatch(jsonlite::read_json(path, simplifyVector = FALSE),
           error = function(e) NULL)
}


# ---------------------------------------------------------------------------
# SHARED TREND SOURCE (Module 9 package_metadata + Module 10 narrative)
# ---------------------------------------------------------------------------
# One implementation so the narrated trend equals package_metadata.json's
# trend_vs_previous exactly (Lucian bug 5 — single source of truth).

#' Trend vs previous version from AOO change (±5% threshold).
#' Vocabulary matches package_metadata.json: "increase" / "decrease" / "stable",
#' or NA when either side is missing (population absent in current or prior).
compute_trend_vs_previous <- function(curr_aoo, prev_aoo) {
  if (is.null(curr_aoo) || is.null(prev_aoo)) return(NA_character_)
  if (!is.finite(curr_aoo) || !is.finite(prev_aoo)) return(NA_character_)
  if (prev_aoo == 0) {
    if (curr_aoo == 0) return("stable")
    return("increase")
  }
  pct <- (curr_aoo - prev_aoo) / prev_aoo * 100
  if (pct >=  5) return("increase")
  if (pct <= -5) return("decrease")
  "stable"
}

#' trend_vs_previous of one population block of package_metadata.json.
#'
#' The AOO class against the taxon's previous package, as
#' compute_trend_vs_previous(), with one rule for a population that has no
#' active record now: "decrease" when it had an AOO in the previous package
#' (Cambarus veitchorum, 4 -> 0 km², read null in 1.1; Lucian 2026-10), null
#' when it was absent then too (the empty-block convention, Lucian 2026-06).
#'
#' @param curr_records Active records of the population now.
#' @param curr_aoo,prev_aoo AOO now and in the previous package (NULL = none).
#' @return "increase", "decrease", "stable" or NA_character_.
trend_vs_previous_block <- function(curr_records, curr_aoo, prev_aoo) {
  if (isTRUE(curr_records > 0)) return(compute_trend_vs_previous(curr_aoo, prev_aoo))
  prev <- suppressWarnings(as.numeric(prev_aoo %||% NA))
  if (length(prev) == 1L && is.finite(prev) && prev > 0) "decrease" else NA_character_
}


# ---------------------------------------------------------------------------
# PER-VERSION INPUT SNAPSHOT (what changed in a taxon's input)
# ---------------------------------------------------------------------------
# A package reports what changed in its taxon's input since the taxon's
# previous package: extinction claims added, records added, withdrawn and
# revised (Lucian, 2026-10). The fingerprint only says THAT something changed.
# So every run stores its whole fingerprint input, in the fingerprint's
# canonical form, at <state_dir>/inputs/<version>/fingerprint_input.rds, and
# the narrative compares the taxon's records there with those of the version
# its previous package came from. The state dir, never <rev>/: the snapshot
# carries exact coordinates. It is keyed by version, so a failed run that is
# retried under the same version simply overwrites its own snapshot, and a
# version that was never installed is never looked up (lookups follow the
# installed manifests). Revisions made before this snapshot existed are seeded
# from their frozen inputs with tools/seed_input_snapshot.R.

input_snapshot_path <- function(state_dir, version) {
  file.path(state_dir, "inputs", as.character(version), "fingerprint_input.rds")
}

#' Store a run's fingerprint input in the state dir.
#'
#' @param clean_data All records of the run, as the fingerprint reads them.
#' @return The path written (invisibly), or NULL when there is no state dir.
write_input_snapshot <- function(clean_data, state_dir, version) {
  if (is.null(state_dir) || !nzchar(state_dir)) return(invisible(NULL))
  snap <- fingerprint_frame(clean_data)
  snap$package_id <- make_package_id(clean_data$species)
  path <- input_snapshot_path(state_dir, version)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".partial")
  saveRDS(snap, tmp)
  if (!file.rename(tmp, path)) stop("Could not write the input snapshot ", path)
  invisible(path)
}

.input_snapshot_cache <- new.env(parent = emptyenv())

#' A version's stored fingerprint input, or NULL when there is none.
read_input_snapshot <- function(state_dir, version) {
  if (is.null(state_dir) || is.null(version)) return(NULL)
  path <- input_snapshot_path(state_dir, version)
  if (!file.exists(path)) return(NULL)
  key <- paste(normalizePath(path, winslash = "/"), file.mtime(path))
  if (is.null(.input_snapshot_cache[[key]])) {
    .input_snapshot_cache[[key]] <- tryCatch(readRDS(path), error = function(e) NULL)
  }
  .input_snapshot_cache[[key]]
}

#' What changed in one taxon's input between two snapshots, per population.
#'
#' Records are matched by record_id; every comparison is on the fingerprint's
#' canonical values, so it sees exactly what the fingerprint sees.
#'   records_added      record_id only in the current input
#'   records_withdrawn  record_id only in the previous input
#'   claims_added       extinction claims now present that were not before
#'                      (on a kept record or on an added one)
#'   claims_withdrawn   extinction claims present before and not now
#'   records_revised    kept records with any other compared value changed.
#'                      The remark that comes with a claim (extinction_remarks)
#'                      is part of the claim, not a revision: on 1.0 -> 1.1 it
#'                      made every claimed A. bihariensis record "revised". A
#'                      remark edited while the claim stands is a revision.
#' A record counts in the population it belongs to now (withdrawn records: the
#' one it belonged to), and a revised record that changed population counts in
#' both, since it changed both.
#'
#' @param prev,curr The taxon's rows of two input snapshots.
#' @return list(indigenous = counts, non_indigenous = counts), or NULL when the
#'   inputs cannot be compared (a snapshot missing, or record_ids absent or not
#'   unique).
compare_taxon_inputs <- function(prev, curr) {
  if (is.null(prev) || is.null(curr)) return(NULL)
  ids_ok <- function(d) "record_id" %in% names(d) && !any(d$record_id == "NA") &&
    !anyDuplicated(d$record_id)
  if (!ids_ok(prev) || !ids_ok(curr)) return(NULL)

  pop_of <- function(d) {
    na <- function(v) if (is.null(v)) rep(NA_character_, nrow(d)) else ifelse(v == "NA", NA_character_, v)
    detect_population_type(data.frame(population_status = na(d$population_status),
                                      status = na(d$status.x),
                                      stringsAsFactors = FALSE))
  }
  claim_of <- function(d) if ("is_extinct" %in% names(d)) d$is_extinct == "true" else rep(FALSE, nrow(d))

  p_pop <- pop_of(prev); c_pop <- pop_of(curr)
  p_claim <- stats::setNames(claim_of(prev), prev$record_id)
  c_claim <- stats::setNames(claim_of(curr), curr$record_id)

  kept      <- intersect(curr$record_id, prev$record_id)
  pi <- match(kept, prev$record_id); ci <- match(kept, curr$record_id)
  other <- setdiff(intersect(names(prev), names(curr)),
                   c("record_id", "is_extinct", "extinction_remarks", "package_id",
                     .FINGERPRINT_OPTIONAL_COLUMNS))
  changed <- if (length(other) && length(kept))
    Reduce(`|`, lapply(other, function(k) prev[[k]][pi] != curr[[k]][ci]))
  else logical(length(kept))
  if ("extinction_remarks" %in% names(prev) && "extinction_remarks" %in% names(curr) && length(kept)) {
    same_claim <- p_claim[kept] == c_claim[kept]
    changed <- changed | (same_claim & prev$extinction_remarks[pi] != curr$extinction_remarks[ci])
  }
  # A claim's declared radius counts as part of the claim, like its
  # remark. A snapshot that lacks the column (older, or no value anywhere)
  # reads as no value.
  if (length(kept)) {
    same_claim <- p_claim[kept] == c_claim[kept]
    for (k in .FINGERPRINT_OPTIONAL_COLUMNS) {
      pv <- if (k %in% names(prev)) prev[[k]][pi] else rep("NA", length(pi))
      cv <- if (k %in% names(curr)) curr[[k]][ci] else rep("NA", length(ci))
      changed <- changed | (same_claim & pv != cv)
    }
  }

  added_mask     <- !curr$record_id %in% prev$record_id
  withdrawn_mask <- !prev$record_id %in% curr$record_id
  claim_add_mask <- c_claim & !(curr$record_id %in% prev$record_id & p_claim[curr$record_id] %in% TRUE)
  claim_wd_mask  <- p_claim & !(prev$record_id %in% curr$record_id & c_claim[prev$record_id] %in% TRUE)

  count_for <- function(pop) {
    list(
      claims_added      = sum(claim_add_mask & c_pop %in% pop),
      claims_withdrawn  = sum(claim_wd_mask  & p_pop %in% pop),
      records_added     = sum(added_mask     & c_pop %in% pop),
      records_withdrawn = sum(withdrawn_mask & p_pop %in% pop),
      records_revised   = sum(changed & (c_pop[ci] %in% pop | p_pop[pi] %in% pop))
    )
  }
  list(indigenous = count_for("indigenous"), non_indigenous = count_for("non-indigenous"))
}

#' The taxon's previous package: its version, and the metrics it published.
#'
#' Walks ctx$prior_versions (numeric-desc) for the most recent manifest entry
#' carrying the species, then reads that entry's SOURCE version's
#' package_metadata.json. The previous package is therefore the taxon's own
#' last package, not the previous global release: a taxon packaged in 1.0 and
#' 1.3 and unchanged since compares 1.8 with 1.3. Returns is_baseline = TRUE
#' when no prior entry exists. This is the single lookup shared by Module 9
#' (trend_vs_previous) and Module 10 (the version delta), so both read the same
#' previous values.
read_prior_species_aux <- function(ctx, sp_clean) {
  empty <- list(is_baseline = TRUE, previous_version = NULL,
                prior_aoo_indigenous = NULL, prior_aoo_non_indigenous = NULL,
                prior_metrics = NULL, previous_date = NULL,
                previous_code_version = NULL)
  if (is.null(ctx) || is.null(ctx$prior_versions)) return(empty)

  for (v in ctx$prior_versions) {
    m <- read_version_manifest(ctx, v)
    if (is.null(m) || is.null(m$species)) next
    entry <- m$species[[sp_clean]]
    if (is.null(entry)) next

    source_v <- entry$source_version %||% v
    prior_pkg_path <- file.path(ctx$root_output_dir, source_v, sp_clean,
                                "package_metadata.json")
    prior_pkg <- if (file.exists(prior_pkg_path)) {
      tryCatch(jsonlite::read_json(prior_pkg_path, simplifyVector = TRUE),
               error = function(e) NULL)
    } else NULL

    return(list(
      is_baseline              = FALSE,
      previous_version         = as.character(source_v),
      prior_aoo_indigenous     = prior_pkg$metrics$indigenous$AOO_km2     %||% NULL,
      prior_aoo_non_indigenous = prior_pkg$metrics$non_indigenous$AOO_km2 %||% NULL,
      prior_metrics            = prior_pkg$metrics %||% NULL,
      previous_date            = prior_pkg$snapshot$date %||% NULL,
      previous_code_version    = prior_pkg$provenance$code_version %||% NULL
    ))
  }
  empty
}
