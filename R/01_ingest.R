#### MODULE 1: INGEST & CLEAN ####

#' Load World of Crayfish Excel file
load_woc_data <- function(file_path, sheet_name = NULL, module = "MODULE1_INGEST") {
  if (!file.exists(file_path)) {
    log_error("File not found: %s", file_path, module = module)
    stop("File not found: ", file_path)
  }
  
  log_info("Loading World of Crayfish data from: %s", file_path, module = module)
  
  # Detect file format
  file_ext <- tolower(tools::file_ext(file_path))
  
  if (file_ext %in% c("xlsx", "xls")) {
    # Excel format (legacy support)
    log_info("Reading Excel file...", module = module)
    if (is.null(sheet_name)) {
      woc_raw <- openxlsx::read.xlsx(file_path)
      log_debug("Read first sheet by default.", module = module)
    } else {
      woc_raw <- openxlsx::read.xlsx(file_path, sheet = sheet_name)
      log_debug("Read specified sheet: %s.", sheet_name, module = module)
    }
  } else if (file_ext == "tsv") {
    # TSV format (preferred)
    log_info("Reading TSV file...", module = module)
    woc_raw <- read.delim(file_path, sep = "\t", header = TRUE, 
                          stringsAsFactors = FALSE, quote = "", 
                          na.strings = c("", "NA", "N/A"))
                          #fileEncoding = "UTF-8")
    log_debug("Read TSV with tab delimiter.", module = module)
  } else if (file_ext == "csv") {
    # CSV format (fallback)
    log_info("Reading CSV file...", module = module)
    woc_raw <- read.csv(file_path, stringsAsFactors = FALSE, 
                        na.strings = c("", "NA", "N/A"))
    log_debug("Read CSV with comma delimiter.", module = module)
  } else {
    log_error("Unsupported file format: %s. Use .tsv, .csv, or .xlsx", file_ext, module = module)
    stop("Unsupported file format: ", file_ext)
  }
  
  # Fix any UTF-8 encoding issues
  woc_raw <- fix_utf8_encoding(woc_raw, module = module)
  
  log_info("Loaded %d raw records and %d columns.", nrow(woc_raw), ncol(woc_raw), module = module)
  woc_raw
}

#' Helper function to fix UTF-8 encoding issues
fix_utf8_encoding <- function(data, module = "MODULE1_INGEST") {
  log_info("Checking and fixing UTF-8 encoding in text columns...", module = module)
  
  # Get character columns
  char_cols <- sapply(data, is.character)
  
  if (sum(char_cols) == 0) {
    log_debug("No character columns found.", module = module)
    return(data)
  }
  
  fixed_count <- 0
  
  # Fix encoding in each character column
  for (col_name in names(data)[char_cols]) {
    original_col <- data[[col_name]]
    
    # Strategy: Try to ensure valid UTF-8 by converting from Latin1 if needed
    # This handles Windows-1252 and other common encodings
    fixed_col <- tryCatch({
      # Repair ELEMENT-WISE, not column-wise. A WoC export saved as text from a
      # spreadsheet is Windows-1252 for its non-ASCII characters (county
      # "Baden-Wurttemberg", contributor "Parvulescu"), but a column can
      # legitimately mix already-valid UTF-8 with such rows. Converting the
      # whole column would double-encode the valid rows into mojibake and
      # destroy exactly the diacritics the WoC names are curated for. So: leave
      # valid UTF-8 alone, convert only the invalid elements.
      # Windows-1252, not latin1: the two agree from 0xA0 up, but 0x80-0x9F are
      # typographic punctuation in 1252 (0x92 ’, 0x96 –) and invisible control
      # characters in latin1. A spreadsheet save of the 2026-09-23 export had
      # them in 17,386 records of 140 taxa, mostly citations; read as latin1,
      # every such apostrophe and dash vanished from the packages.
      # tools/xlsx_to_tsv.R avoids all of this by writing UTF-8.
      valid <- stringi::stri_enc_isutf8(original_col)
      needs_fix <- !valid & !is.na(original_col)
      if (!any(needs_fix)) {
        original_col
      } else {
        out <- original_col
        out[needs_fix] <- stringi::stri_encode(original_col[needs_fix],
                                               from = "windows-1252", to = "UTF-8")
        # Anything still invalid gets a permissive 8-bit fallback.
        still_bad <- !stringi::stri_enc_isutf8(out) & !is.na(out)
        if (any(still_bad)) {
          out[still_bad] <- stringi::stri_enc_toutf8(original_col[still_bad],
                                                     is_unknown_8bit = TRUE)
        }
        out
      }
    }, error = function(e) {
      # If encoding detection fails, try direct UTF-8 validation
      tryCatch({
        # Use stringi to fix invalid sequences
        stringi::stri_enc_toutf8(original_col, is_unknown_8bit = TRUE)
      }, error = function(e2) {
        log_warn("Could not fix encoding in column '%s': %s", 
                 col_name, e2$message, module = module)
        original_col
      })
    })
    
    # Check if conversion produced NAs where there weren't any before
    new_nas <- sum(is.na(fixed_col)) - sum(is.na(original_col))
    if (new_nas > 0) {
      log_warn("Column '%s': encoding fix created %d new NAs, keeping original", 
               col_name, new_nas, module = module)
      data[[col_name]] <- original_col
    } else {
      data[[col_name]] <- fixed_col
      if (!identical(original_col, fixed_col)) {
        fixed_count <- fixed_count + 1
      }
    }
  }
  
  if (fixed_count > 0) {
    log_info("Fixed UTF-8 encoding issues in %d character columns.", fixed_count, module = module)
  } else {
    log_info("No encoding issues detected in character columns.", module = module)
  }
  
  return(data)
}
map_woc_to_checkover <- function(woc_data, module = "MODULE1_INGEST") {
  log_info(
    "Mapping WoC data to cheCkOVER format (input records: %d, columns: %d).",
    nrow(woc_data),
    ncol(woc_data),
    module = module
  )

  # Darwin Core: accept the new DwC-aligned template header (scientificName,
  # decimalLatitude, establishmentMeans, occurrenceOrigin, claimExtinction,
  # catalogNumber, ...) by normalizing exposed names back to the internal names
  # the mapping below expects. Legacy WoC headers keep working. This is the ONLY
  # change the header rename requires — the internal osatura is untouched.
  woc_data <- dwc_normalize_input_headers(woc_data)

  # Drop duplicated columns
  dup_cols <- colnames(woc_data)[duplicated(colnames(woc_data))]
  if (length(dup_cols) > 0L) {
    log_warn(
      "Detected duplicated column names: %s. Keeping first occurrence of each.",
      paste(unique(dup_cols), collapse = ", "),
      module = module
    )
  }
  woc_data <- woc_data[, !duplicated(colnames(woc_data)), drop = FALSE]

  # Ensure every input column the mapping references exists, so a table that
  # omits some optional fields never errors. Includes WoCID and URL: the
  # DwC-aligned template omits occurrenceID (assigned automatically, uniquely and
  # stably, at WoC upload), so record_id is simply NA here — WoC supplies the
  # exposed occurrenceID later. Only scientificName + coordinates are truly
  # required (validated by the filter at the end).
  for (opt in c("WoCID", "URL", "DOI", "Citation", "Comments", "Contributor",
                "Accuracy", "Confidentiality_level", "Population_status",
                "Occurrence_origin", "Year_of_record", "Claim_extinction",
                "catalogNumber", "institutionCode",
                "Extirpation_buffer", "NCBI_accession_code",
                "Pathogen_scientific_name", "Pathogen_NCBI_accession_code",
                "WoC_country", "WoC_continent", "WoC_admin1")) {
    if (!opt %in% names(woc_data)) woc_data[[opt]] <- NA
  }

  # Column mapping from WoC to cheCkOVER standard
  checkover_data <- woc_data %>%
    mutate(
      # Core identification
      record_id = WoCID,
      species   = str_trim(Crayfish_scientific_name),

      # Coordinates (Lat/Long to latitude/longitude)
      # Handle both comma and period decimal separators
      longitude = as.numeric(gsub(",", ".", as.character(Long), fixed = TRUE)),
      latitude  = as.numeric(gsub(",", ".", as.character(Lat), fixed = TRUE)),
      # Temporal data
      year      = as.numeric(Year_of_record),

      # Status mapping - Using Occurrence_origin for native/alien classification
      status = case_when(
        str_to_lower(str_trim(Occurrence_origin)) %in% c("native", "indigenous", "endemic") ~ "native",
        str_to_lower(str_trim(Occurrence_origin)) == "type locality" ~ "native",
        str_to_lower(str_trim(Occurrence_origin)) %in% c("alien", "invasive", "introduced", "non-native") ~ "alien",
        TRUE ~ "unknown"
      ),

      # NEW: Population status (indigenous vs non-indigenous)
      population_status = str_trim(Population_status),  # ✅ NEW COLUMN

      # Raw occurrence origin, retained VERBATIM (WoC-native values: native,
      # type locality, introduced, invasive, cryptogenic). Exposed as DwC
      # `occurrenceOrigin`; kept separate from establishmentMeans. Values are
      # never translated internally — the DwC crosswalk derives DwC vocab only
      # at export.
      occurrence_origin = str_trim(Occurrence_origin),

      # WoC-native geography (country / continent / subnational unit). These are
      # curated in WoC — canonical names with correct diacritics, coastal points
      # already snapped to the nearest shore — so they are AUTHORITATIVE. Modules
      # 2A/2B now only fill the gaps and must never overwrite a populated value
      # (Lucian, 2026-07). Blanks become NA so the fill step can find them.
      country    = nz_or_na(str_trim(as.character(WoC_country))),
      continents = nz_or_na(str_trim(as.character(WoC_continent))),
      admin_1    = nz_or_na(str_trim(as.character(WoC_admin1))),

      # ── Sanity gate on the native geography ──────────────────────────────
      # Native values are trusted, but only if they are actually plausible. A
      # delimiter inside a text field (e.g. a raw tab in occurrenceRemarks)
      # shifts every later column by one, so `continent` can end up holding the
      # contributor's name, `country` the continent, and `county` the country.
      # 12 such rows in the 2026-07 export made two Euastacus species look
      # cosmopolitan. When the continent is not a real continent the whole
      # trailing geo block for that row is suspect, so we discard all three
      # native values and let the spatial overlay recompute them.
      # A BLANK continent is just a gap (the fallback will fill it) and must not
      # discard a perfectly good country. A continent that is PRESENT but does
      # not canonicalise to one of the six permitted values means the columns
      # shifted, so the whole trailing geo block for that row is suspect.
      .geo_ok = is.na(continents) |
                canon_continent(continents) != GEO_UNRESOLVED,
      country    = ifelse(.geo_ok, country,    NA_character_),
      continents = ifelse(.geo_ok, continents, NA_character_),
      admin_1    = ifelse(.geo_ok, admin_1,    NA_character_),

      # Provenance, so we can report how much geography came from WoC vs computed.
      country_source    = ifelse(is.na(country),    NA_character_, "WoC"),
      continent_source  = ifelse(is.na(continents), NA_character_, "WoC"),
      admin1_source     = ifelse(is.na(admin_1),    NA_character_, "WoC"),

      # Voucher specimen fields (DwC catalogNumber / institutionCode). Optional.
      catalog_number   = str_trim(as.character(catalogNumber)),
      institution_code = str_trim(as.character(institutionCode)),
      # basisOfRecord is DERIVED, not input: PreservedSpecimen iff a voucher
      # catalogNumber exists, else HumanObservation.
      basis_of_record  = dwc_derive_basis_of_record(catalogNumber),

      # Track type locality separately for narratives
      is_type_locality = str_to_lower(str_trim(Occurrence_origin)) == "type locality",

      # Extinction logic
      # WoC claimExtinction vocabulary is "Extinct". Compare LOWERCASE to
      # lowercase: str_to_lower() yields "extinct", so comparing to "Extinct"
      # (capital E) is always FALSE — a case-mismatch that silently dropped every
      # extinction claim, leaving is_extinct FALSE. With is_extinct never set, no
      # masking ran and (since the fingerprint sees derived is_extinct, not the
      # raw claim) extinction-flagged records fingerprinted identically → every
      # species read "unchanged" → 0 active in the next version (Lucian 2026-07).
      # Since 2026-12 the reading is WoC's own (is_extinction_claim()): any value
      # other than empty, 0 or no.
      is_extinct = is_extinction_claim(Claim_extinction),

      # Location accuracy
      accuracy = case_when(
        str_to_lower(str_trim(Accuracy)) == "high"   ~ "exact",
        str_to_lower(str_trim(Accuracy)) == "medium" ~ "approximate",
        str_to_lower(str_trim(Accuracy)) == "low"    ~ "locality",
        TRUE ~ "unknown"
      ),

      # Bibliographic information
      doi      = str_trim(DOI),
      url      = str_trim(URL),
      citation = str_trim(Citation),

      # Privacy/confidentiality
      confidentiality_level = as.numeric(Confidentiality_level),
      is_sensitive = !is.na(Confidentiality_level) &
        Confidentiality_level > 0,

      # Contributors and additional metadata
      contributor = str_trim(Contributor),
      comments    = str_trim(Comments),

      # The remarks that reach a package: the extinction cause in the narrative
      # is parsed from the remarks of records with an extinction claim. Kept as
      # its own column so the fingerprint sees exactly those, and an edited
      # remark on an ordinary record does not force a reprocess.
      extinction_remarks = ifelse(is_extinct, comments, NA_character_),

      # An extinction claim's declared radius in metres (Lucian, 2026-11). Read
      # on claims only, so a value on any other record changes nothing, and a
      # taxon without one keeps its fingerprint. NA = 500 m, applied in
      # parse_extinction_causes(); NaN = not a valid value, which the preflight
      # refuses in a service run. A claim's year of loss is its own year.
      extirpation_buffer = ifelse(is_extinct, parse_extirpation_buffer(Extirpation_buffer), NA_real_)
    ) %>%

    # Select only relevant columns for cheCkOVER
    select(
      record_id,
      species,
      longitude,
      latitude,
      year,
      status,
      population_status,  # ✅ NEW: Added to output
      occurrence_origin,
      country, continents, admin_1,
      country_source, continent_source, admin1_source,
      catalog_number,
      institution_code,
      basis_of_record,
      is_type_locality,
      is_extinct,
      accuracy,
      doi,
      url,
      citation,
      confidentiality_level,
      is_sensitive,
      contributor,
      comments,
      extinction_remarks,
      extirpation_buffer
    ) %>%

    identity()

  # A run by hand gets no preflight refusal: a claim whose radius is not valid
  # takes 500 m, and says so.
  bad_param <- is.nan(checkover_data$extirpation_buffer)
  if (any(bad_param)) {
    log_warn("%d extinction claim(s) declare a radius that is not valid and take 500 m: %s",
             sum(bad_param), paste(head(checkover_data$record_id[bad_param], 10), collapse = ", "),
             module = module)
    checkover_data$extirpation_buffer[bad_param] <- NA_real_
  }

  # ── Validation audit ──────────────────────────────────────────────────────
  # Records used to disappear inside a single filter() that reported only a
  # before/after count, so a user could not tell WHY anything was dropped
  # (Reviewer 1, Ecological Informatics, 2026-09). Each record is now charged to
  # the FIRST criterion it fails, so the per-reason tally sums exactly to the
  # number removed — a record with no coordinates AND no year is counted once,
  # not twice.
  n_in <- nrow(checkover_data)
  drop_reason <- rep(NA_character_, n_in)

  mark <- function(mask, reason) {
    mask[is.na(mask)] <- TRUE          # an NA test result is a failed test
    hit <- mask & is.na(drop_reason)
    drop_reason[hit] <<- reason
  }

  mark(is.na(checkover_data$species) | !nzchar(trimws(checkover_data$species)),
       "missing scientificName")
  mark(is.na(checkover_data$longitude) | is.na(checkover_data$latitude),
       "missing coordinates")
  mark(!dplyr::between(checkover_data$longitude, -180, 180),
       "longitude outside -180..180")
  mark(!dplyr::between(checkover_data$latitude, -90, 90),
       "latitude outside -90..90")
  mark(is.na(checkover_data$year), "missing year")

  keep <- is.na(drop_reason)
  # Built explicitly, never via as.data.frame(table(...)): a 0-level table
  # collapses to a single "Freq" column, so naming two columns errors out
  # whenever nothing was dropped — the same trap that crashed Module 7 on an
  # all-NA citation vector (2026-08).
  tab <- table(drop_reason[!keep], useNA = "no")
  audit <- data.frame(
    reason          = if (length(tab)) names(tab)      else character(0),
    records_removed = if (length(tab)) as.integer(tab) else integer(0),
    stringsAsFactors = FALSE
  )
  if (nrow(audit) > 0) audit <- audit[order(-audit$records_removed), , drop = FALSE]

  # Keep the identifiers of what was dropped so a user can trace it back. No
  # coordinates: this file is written into the run directory and the raw
  # exports carry confidential localities.
  dropped_ids <- data.frame(
    input_row  = which(!keep),
    record_id  = if ("record_id" %in% names(checkover_data))
                   as.character(checkover_data$record_id)[!keep] else NA_character_,
    species    = as.character(checkover_data$species)[!keep],
    reason     = drop_reason[!keep],
    stringsAsFactors = FALSE
  )

  checkover_data <- checkover_data[keep, , drop = FALSE]

  log_info("Mapped %d valid records from %d input records (%d removed).",
           nrow(checkover_data), n_in, n_in - nrow(checkover_data), module = module)
  for (i in seq_len(nrow(audit))) {
    log_info("  removed %6d  %s", audit$records_removed[i], audit$reason[i],
             module = module)
  }

  attr(checkover_data, "validation_audit")   <- audit
  attr(checkover_data, "validation_dropped") <- dropped_ids
  checkover_data
}

#' Resolve full taxonomic hierarchy via WoRMS
resolve_taxonomy <- function(species_list, module = "MODULE1_INGEST") {
  n_species <- length(species_list)
  log_info("Resolving taxonomy for %d species via WoRMS...", n_species, module = module)
  
  taxonomy_map <- data.frame(
    original_name = character(),
    accepted_name = character(),
    aphia_id = integer(),
    status = character(),
    rank = character(),
    authority = character(),
    superdomain = character(),
    kingdom = character(),
    phylum = character(),
    subphylum = character(),
    superclass = character(),
    class = character(),
    subclass = character(),
    superorder = character(),
    order = character(),
    suborder = character(),
    infraorder = character(),
    superfamily = character(),
    family = character(),
    genus = character(),
    species_epithet = character(),
    subspecies = character(),
    stringsAsFactors = FALSE
  )
  
  pb <- create_progress_bar(n_species)
  
  for (sp in species_list) {
    pb$tick()
    
    tryCatch({
      recs <- NULL
      for (.attempt in 1:3) {
        recs <- tryCatch(
          worrms::wm_records_name(sp, fuzzy = TRUE, marine_only = FALSE),
          error = function(e) {
            if (grepl("connect|timed out|port 443|resolve host", e$message,
                      ignore.case = TRUE) && .attempt < 3) {
              Sys.sleep(2 * .attempt)  # 2s, 4s backoff on network errors
              return(NULL)
            }
            stop(e)  # non-network error, or out of retries: propagate
          }
        )
        if (!is.null(recs)) break
      }      
      
      if (!is.null(recs) && nrow(recs) > 0) {
        accepted <- recs[recs$status == "accepted", ]
        if (nrow(accepted) == 0) accepted <- recs[1, , drop = FALSE]
        
        aphia_id <- accepted$AphiaID[1]
        classification <- worrms::wm_classification(aphia_id)
        
        tax_row <- list(
          original_name = sp,
          accepted_name = accepted$valid_name[1],
          aphia_id = aphia_id,
          status = accepted$status[1],
          rank = accepted$rank[1],
          authority = accepted$authority[1],
          superdomain = NA_character_,
          kingdom = NA_character_,
          phylum = NA_character_,
          subphylum = NA_character_,
          superclass = NA_character_,
          class = NA_character_,
          subclass = NA_character_,
          superorder = NA_character_,
          order = NA_character_,
          suborder = NA_character_,
          infraorder = NA_character_,
          superfamily = NA_character_,
          family = NA_character_,
          genus = NA_character_,
          species_epithet = NA_character_,
          subspecies = NA_character_
        )
        
        if (!is.null(classification) && nrow(classification) > 0) {
          for (i in seq_len(nrow(classification))) {
            rank_name <- tolower(classification$rank[i])
            taxon_name <- classification$scientificname[i]
            
            if (rank_name == "superdomain") tax_row$superdomain <- taxon_name
            else if (rank_name == "kingdom") tax_row$kingdom <- taxon_name
            else if (rank_name == "phylum") tax_row$phylum <- taxon_name
            else if (rank_name == "subphylum") tax_row$subphylum <- taxon_name
            else if (rank_name == "superclass") tax_row$superclass <- taxon_name
            else if (rank_name == "class") tax_row$class <- taxon_name
            else if (rank_name == "subclass") tax_row$subclass <- taxon_name
            else if (rank_name == "superorder") tax_row$superorder <- taxon_name
            else if (rank_name == "order") tax_row$order <- taxon_name
            else if (rank_name == "suborder") tax_row$suborder <- taxon_name
            else if (rank_name == "infraorder") tax_row$infraorder <- taxon_name
            else if (rank_name == "superfamily") tax_row$superfamily <- taxon_name
            else if (rank_name == "family") tax_row$family <- taxon_name
            else if (rank_name == "genus") tax_row$genus <- taxon_name
            else if (rank_name == "species") {
              species_parts <- strsplit(taxon_name, " ")[[1]]
              if (length(species_parts) >= 2) {
                tax_row$species_epithet <- species_parts[2]
              }
            } else if (rank_name == "subspecies") {
              species_parts <- strsplit(taxon_name, " ")[[1]]
              if (length(species_parts) >= 3) {
                tax_row$subspecies <- species_parts[3]
              }
            }
          }
        }
        
        taxonomy_map <- rbind(taxonomy_map, as.data.frame(tax_row, stringsAsFactors = FALSE))
        
      } else {
        taxonomy_map <- rbind(taxonomy_map, data.frame(
          original_name = sp,
          accepted_name = NA,
          aphia_id = NA,
          status = "not found",
          rank = NA,
          authority = NA,
          superdomain = NA, kingdom = NA, phylum = NA, subphylum = NA,
          superclass = NA, class = NA, subclass = NA, superorder = NA,
          order = NA, suborder = NA, infraorder = NA, superfamily = NA,
          family = NA, genus = NA, species_epithet = NA, subspecies = NA,
          stringsAsFactors = FALSE
        ))
      }
      
    }, error = function(e) {
      log_error("Error resolving '%s': %s", sp, e$message, module = module)
      # NEVER write the raw error into a data field — exception messages can
      # contain newlines/tabs (e.g. multi-line curl connection errors) that
      # split the TSV row downstream. Collapse whitespace and truncate.
      .safe_msg <- gsub("[\r\n\t]+", " ", e$message)
      .safe_msg <- gsub("\\s+", " ", trimws(.safe_msg))
      .safe_msg <- substr(.safe_msg, 1, 120)
      taxonomy_map <<- rbind(taxonomy_map, data.frame(
        original_name = sp,
        accepted_name = NA,
        aphia_id = NA,
        status = paste0("error: ", .safe_msg),
        rank = NA,
        authority = NA,
        superdomain = NA, kingdom = NA, phylum = NA, subphylum = NA,
        superclass = NA, class = NA, subclass = NA, superorder = NA,
        order = NA, suborder = NA, infraorder = NA, superfamily = NA,
        family = NA, genus = NA, species_epithet = NA, subspecies = NA,
        stringsAsFactors = FALSE
      ))
    })
    
    Sys.sleep(0.5)  # Be polite to API
  }
  
  pb$terminate()

  # ── Report names WoRMS could not resolve ─────────────────────────────────
  # Unresolved names used to be recorded in the status column and nothing else,
  # so a run continued quietly with taxonomy missing for them (Reviewer 1,
  # Ecological Informatics, 2026-09: "When unexpected scientific names are
  # encountered within the dataset (e.g. author names in GBIF datasets), they
  # are not parsed because they do not match with WORMS. The script just keeps
  # going.")
  #
  # This is not fatal by design: an unresolved name keeps its occurrences and
  # its metrics, and only loses the taxonomic hierarchy. But it is almost always
  # a data problem worth fixing — an authorship string appended to the binomial,
  # a subspecies WoRMS does not carry, or a typo — so it is now stated plainly.
  st <- as.character(taxonomy_map$status)
  not_found <- which(st == "not found")
  errored   <- which(startsWith(st, "error:"))
  n_bad     <- length(not_found) + length(errored)

  if (n_bad > 0) {
    pct <- 100 * n_bad / max(nrow(taxonomy_map), 1)
    log_warn("WoRMS: %d of %d names unresolved (%.1f%%).",
             n_bad, nrow(taxonomy_map), pct, module = module)

    cat("\n")
    cat("  [!] WoRMS could not resolve every scientific name\n")
    cat(sprintf("      %d of %d names (%.1f%%) have no taxonomic hierarchy.\n",
                n_bad, nrow(taxonomy_map), pct))
    if (length(not_found) > 0)
      cat(sprintf("      %d not found in WoRMS; %d failed with an API error.\n",
                  length(not_found), length(errored)))
    cat("      Occurrences of these species are still processed and still get\n")
    cat("      metrics; only kingdom..genus are missing for them.\n")
    cat("      The usual causes are an authorship string kept in the name field\n")
    cat("      (common in GBIF exports, e.g. 'Astacus astacus (Linnaeus, 1758)'),\n")
    cat("      a subspecies WoRMS does not carry, or a spelling variant.\n")

    show <- head(taxonomy_map$original_name[c(not_found, errored)], 10)
    cat("\n      Unresolved names:\n")
    for (nm in show) cat(sprintf("        - %s\n", nm))
    if (n_bad > length(show))
      cat(sprintf("        ... and %d more (see the taxonomy table in the run directory)\n",
                  n_bad - length(show)))
    cat("\n")
  } else {
    log_info("WoRMS: all %d names resolved.", nrow(taxonomy_map), module = module)
  }

  attr(taxonomy_map, "unresolved_names") <-
    taxonomy_map$original_name[c(not_found, errored)]
  taxonomy_map
}

#' Main ingest and clean function
#' Row order that makes de-duplication independent of the export's row order.
#'
#' Sorts by the duplicate key (species, coordinates, year), then by record_id,
#' then by every other column that enters the fingerprint, so the first row of
#' each duplicate group (the one distinct() keeps) is the same whatever order
#' the rows arrived in: the record with the smallest record_id, and on a
#' record_id tie (e.g. a template without occurrenceID) the one whose values
#' sort first.
#'
#' @return An integer permutation of seq_len(nrow(df)).
order_for_consolidation <- function(df) {
  key_cols <- c("species", "longitude", "latitude", "year", "record_id",
                "is_extinct", "is_type_locality", "population_status", "status",
                "accuracy", "doi", "url", "citation", "contributor",
                "confidentiality_level", "is_sensitive",
                "extirpation_buffer")
  cols <- lapply(intersect(key_cols, names(df)), function(k) {
    v <- df[[k]]
    if (is.numeric(v)) v else as.character(v)
  })
  if (!length(cols)) return(seq_len(nrow(df)))
  do.call(order, c(cols, list(na.last = TRUE, method = "radix")))
}

#' Separators of sources_all: one source per SOURCES_SEP, its citation, DOI
#' and URL split by SOURCES_FIELD_SEP. ASCII record and unit separators, which
#' no citation contains and the TSV scrub in ingest_clean() leaves alone.
SOURCES_SEP       <- "\x1e"
SOURCES_FIELD_SEP <- "\x1f"

#' Every distinct (citation, DOI, URL) of each duplicate group, as one string.
#'
#' citation_all, doi_all and url_all hold the group's distinct values of each
#' column separately, so which DOI belongs to which citation is lost: Module 7
#' gave every expanded citation the survivor's DOI, and A. bihariensis REF_005
#' (Satmari et al. 2023, NeoBiota) carried Pârvulescu 2019's DOI in 1.0 and 1.1
#' although its own records carry 10.3897/neobiota.89.110085 (Lucian, 2026-10).
#' This column keeps each record's three values together. It is not
#' fingerprinted: the fingerprint already sees every citation, DOI and URL of
#' the group through the *_all columns.
#'
#' @param clean_data Records in consolidation order.
#' @param dup_key The duplicate key of each row.
#' @return Character vector, one encoded source list per row (that of its group).
.sources_by_group <- function(clean_data, dup_key) {
  col <- function(k) {
    v <- if (k %in% names(clean_data)) trimws(as.character(clean_data[[k]])) else rep(NA_character_, nrow(clean_data))
    v[is.na(v)] <- ""
    v
  }
  src <- paste(col("citation"), col("doi"), col("url"), sep = SOURCES_FIELD_SEP)
  empty <- paste0(SOURCES_FIELD_SEP, SOURCES_FIELD_SEP)
  per_group <- vapply(split(src, dup_key), function(s) {
    s <- unique(s[s != empty])
    if (length(s)) paste(s, collapse = SOURCES_SEP) else NA_character_
  }, character(1))
  unname(per_group[dup_key])
}

#' The sources of one record as a data.frame (citation, doi, url; "" = none).
decode_sources <- function(x) {
  if (is.na(x) || !nzchar(x))
    return(data.frame(citation = NA_character_, doi = NA_character_, url = NA_character_,
                      stringsAsFactors = FALSE))
  f <- strsplit(strsplit(x, SOURCES_SEP, fixed = TRUE)[[1]], SOURCES_FIELD_SEP, fixed = TRUE)
  get <- function(i) vapply(f, function(p) if (length(p) >= i && nzchar(p[i])) p[i] else NA_character_, "")
  data.frame(citation = get(1), doi = get(2), url = get(3), stringsAsFactors = FALSE)
}

#' Collapse duplicate records (species + coordinates + year), keeping every
#' citation, DOI and URL of the group on the survivor in *_all columns.
#'
#' Independent of the order of rows in the export: the same records in any
#' order give the same survivors and the same *_all values.
#'
#' @param clean_data Mapped records (map_woc_to_checkover()).
#' @return The consolidated records, species names normalised.
consolidate_duplicates <- function(clean_data) {
  # The one species-name rule (see normalize_species_name() in 00_helpers.R),
  # applied BEFORE de-duplication: "Astacus  astacus" and "Astacus astacus" are
  # one taxon, so their records must meet in one duplicate group.
  clean_data$species <- normalize_species_name(clean_data$species)

  # Rows in a fixed order, so the survivor of every duplicate group — and with
  # it the record_id, citation and flags that enter the fingerprint — does not
  # depend on the order of rows in the export. Before this, re-exporting
  # identical data in a different row order could change a taxon's fingerprint
  # and trigger a reprocess although nothing had changed (and a freshness card
  # computed on the data would disagree with the run).
  clean_data <- clean_data[order_for_consolidation(clean_data), , drop = FALSE]

  dup_key <- paste(clean_data$species, clean_data$longitude,
                   clean_data$latitude, clean_data$year, sep = "\r")

  .join_unique <- function(x) {
    v <- trimws(as.character(x))
    v <- v[!is.na(v) & nzchar(v)]
    if (!length(v)) NA_character_ else paste(unique(v), collapse = " | ")
  }
  .by_group <- function(col) {
    if (!col %in% names(clean_data)) return(rep(NA_character_, nrow(clean_data)))
    unname(vapply(split(clean_data[[col]], dup_key), .join_unique,
                  character(1))[dup_key])
  }

  clean_data$citation_all <- .by_group("citation")
  clean_data$doi_all      <- .by_group("doi")
  clean_data$url_all      <- .by_group("url")
  clean_data$n_sources    <- lengths(strsplit(
    ifelse(is.na(clean_data$citation_all), "", clean_data$citation_all),
    "\\s*\\|\\s*"))
  clean_data$sources_all  <- .sources_by_group(clean_data, dup_key)

  keep <- !duplicated(dup_key)            # first row of each group, in the fixed order
  out <- clean_data[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

ingest_clean <- function(file_path, output_dir = "checkover_output",
                         resolve_taxonomy = TRUE) {
  module <- "MODULE1_INGEST"
  
  with_log_section(module, {
    log_info("Starting INGEST & CLEAN.", module = module)
    log_info("Input file: %s", file_path, module = module)
    log_info("Output directory: %s", output_dir, module = module)
    
    if (!dir.exists(output_dir)) {
      dir.create(output_dir, recursive = TRUE)
      log_info("Created output directory: %s", output_dir, module = module)
    }
    
    # Load raw data
    woc_raw <- load_woc_data(file_path, module = module)
    
    # Map to standard format
    clean_data <- map_woc_to_checkover(woc_raw, module = module)
    
    log_info("After mapping: %d records, %d species.",
             nrow(clean_data), length(unique(clean_data$species)), module = module)
    
    # Additional cleaning
    year_now <- as.numeric(format(Sys.Date(), "%Y"))
    
    map_audit   <- attr(clean_data, "validation_audit")   %||% NULL
    map_dropped <- attr(clean_data, "validation_dropped") %||% NULL

    # Each cleaning step is now measured, not just applied, so the run can state
    # exactly what it discarded and why (Reviewer 1, 2026-09).
    n_mapped <- nrow(clean_data)

    # ── Consolidation, with every citation retained ─────────────────────────
    # De-duplication keys on species + coordinates + year, NOT on source. Two
    # records of one occurrence at the same place and time genuinely are
    # duplicates however many publications reported them, so the key is right
    # and record counts do not inflate.
    #
    # What was wrong was discarding the losers' citations: only the surviving
    # row's source reached the bibliography, so bibliographic provenance was
    # silently lost — a real defect in a workflow whose central claim is
    # provenance, not the wording problem Reviewer 1 took it for (lines 151-152).
    #
    # Every distinct citation, DOI and URL across the collapsed group is now
    # carried onto the survivor in *_all columns, pipe-joined. Module 7 expands
    # those back out, so a consolidated record contributes to the reference
    # count of each source that reported it (Lucian, 2026-09).
    clean_data <- consolidate_duplicates(clean_data)
    n_dedup <- n_mapped - nrow(clean_data)

    n_multi_src <- sum(clean_data$n_sources > 1L, na.rm = TRUE)
    if (n_multi_src > 0) {
      log_info("Consolidation retained multiple citations on %d record(s).",
               n_multi_src, module = module)
    }

    yr_bad  <- !dplyr::between(clean_data$year, 1500, year_now)
    yr_bad[is.na(yr_bad)] <- TRUE
    n_year  <- sum(yr_bad)
    clean_data <- clean_data[!yr_bad, , drop = FALSE]

    log_info("After cleaning: %d records (year range 1500-%d).",
             nrow(clean_data), year_now, module = module)

    # ── Consolidated validation report ──────────────────────────────────────
    full_audit <- rbind(
      map_audit %||% data.frame(reason = character(), records_removed = integer()),
      data.frame(
        reason = c("duplicate (species + coordinates + year)",
                   sprintf("year outside 1500-%d", year_now)),
        records_removed = c(n_dedup, n_year),
        stringsAsFactors = FALSE
      )
    )
    full_audit <- full_audit[full_audit$records_removed > 0, , drop = FALSE]
    full_audit <- full_audit[order(-full_audit$records_removed), , drop = FALSE]

    n_raw     <- nrow(woc_raw)
    n_removed <- sum(full_audit$records_removed)

    cat("\n")
    cat("  Ingest validation report\n")
    cat("  ------------------------\n")
    cat(sprintf("  %-46s %8d\n", "input records", n_raw))
    for (i in seq_len(nrow(full_audit))) {
      cat(sprintf("  %-46s %8d  (%.2f%%)\n",
                  paste0("- ", full_audit$reason[i]),
                  full_audit$records_removed[i],
                  100 * full_audit$records_removed[i] / max(n_raw, 1)))
    }
    cat(sprintf("  %-46s %8d  (%.2f%%)\n", "total removed", n_removed,
                100 * n_removed / max(n_raw, 1)))
    cat(sprintf("  %-46s %8d\n", "records retained", nrow(clean_data)))
    cat("\n")
    cat("  Records are charged to the FIRST criterion they fail, so the\n")
    cat("  per-reason counts sum to the total.\n\n")

    audit_path <- file.path(output_dir, "ingest_validation_report.tsv")
    write_tsv(full_audit, audit_path)
    log_info("Wrote validation report: %s", audit_path, module = module)

    if (!is.null(map_dropped) && nrow(map_dropped) > 0) {
      dropped_path <- file.path(output_dir, "ingest_dropped_records.tsv")
      write_tsv(map_dropped, dropped_path)
      log_info("Wrote %d dropped record identifiers: %s",
               nrow(map_dropped), dropped_path, module = module)
      cat(sprintf("  Identifiers of dropped records: %s\n\n", basename(dropped_path)))
    }
    
    # Identify type localities
    type_localities <- clean_data %>%
      dplyr::filter(is_type_locality == TRUE) %>%
      dplyr::group_by(species) %>%
      dplyr::slice(1) %>%
      dplyr::ungroup()
    
    log_info("Identified %d species with type locality records.",
             nrow(type_localities), module = module)
    
    # Create spatial object
    clean_sf <- sf::st_as_sf(clean_data, coords = c("longitude", "latitude"), crs = 4326)
    log_debug("Converted to sf object with CRS EPSG:4326.", module = module)
    
    # Summary statistics
    summary_stats <- list(
      total_records = nrow(clean_data),
      unique_species = length(unique(clean_data$species)),
      native_records = sum(clean_data$status == "native"),
      alien_records = sum(clean_data$status == "alien"),
      type_localities = nrow(type_localities),
      sensitive_records = sum(clean_data$is_sensitive, na.rm = TRUE),
      year_range = range(clean_data$year, na.rm = TRUE),
      geographic_extent = list(
        lon_range = range(clean_data$longitude),
        lat_range = range(clean_data$latitude)
      ),
      contributors = length(unique(clean_data$contributor[!is.na(clean_data$contributor)]))
    )
    
    log_info("Summary: records=%d, species=%d, native=%d, alien=%d, type_loc=%d",
             summary_stats$total_records, summary_stats$unique_species,
             summary_stats$native_records, summary_stats$alien_records,
             summary_stats$type_localities, module = module)
    
    # Taxonomy resolution
    taxonomy_map <- NULL
    
    if (resolve_taxonomy) {
      taxonomy_map <- resolve_taxonomy(unique(clean_data$species), module = module)
      
      # Join taxonomy
      clean_data <- clean_data %>%
        dplyr::left_join(
          taxonomy_map %>% dplyr::select(-rank, -authority),
          by = c("species" = "original_name")
        ) %>%
        dplyr::mutate(
          species_resolved = ifelse(!is.na(accepted_name), accepted_name, species),
          taxonomic_path = paste(kingdom, phylum, class, order, family, genus, 
                                 species_epithet, sep = " > ")
        )
      
      # Export taxonomy
      taxon_map_file <- file.path(output_dir, "taxonomy_mapping_full.tsv")
      write_tsv(taxonomy_map, taxon_map_file)
      log_info("Saved taxonomy mapping to: %s", taxon_map_file, module = module)
      
      taxonomy_summary <- list(
        total_species_queried = nrow(taxonomy_map),
        successfully_resolved = sum(!is.na(taxonomy_map$aphia_id)),
        not_found = sum(taxonomy_map$status == "not found", na.rm = TRUE),
        errors = sum(grepl("error", taxonomy_map$status), na.rm = TRUE),
        unique_families = length(unique(taxonomy_map$family[!is.na(taxonomy_map$family)])),
        unique_orders = length(unique(taxonomy_map$order[!is.na(taxonomy_map$order)]))
      )
      
      summary_stats$taxonomy_resolution <- taxonomy_summary
    }
    
    # Export cleaned data. Defensive scrub: strip CR/LF/tab from every
    # character column so no enrichment failure (now or future) can ever
    # split a TSV row. This is belt-and-suspenders on top of the WoRMS
    # error sanitization.
    clean_file <- file.path(output_dir, "clean_occurrences.tsv")
    .chr_cols <- names(clean_data)[vapply(clean_data, is.character, logical(1))]
    for (.cc in .chr_cols) {
      clean_data[[.cc]] <- gsub("[\r\n\t]+", " ", clean_data[[.cc]])
    }
    write_tsv(clean_data, clean_file)
    log_info("Saved cleaned occurrences to: %s", clean_file, module = module)
    
    clean_rds <- file.path(output_dir, "clean_occurrences.rds")
    saveRDS(clean_data, clean_rds)
    
    clean_sf_rds <- file.path(output_dir, "clean_occurrences_sf.rds")
    saveRDS(clean_sf, clean_sf_rds)
    
    type_localities_file <- file.path(output_dir, "type_localities.tsv")
    write_tsv(type_localities, type_localities_file)
    
    log_info("Module 1 completed.", module = module)
    
    list(
      clean_data = clean_data,
      clean_sf = clean_sf,
      type_localities = type_localities,
      summary_stats = summary_stats,
      taxonomy_map = taxonomy_map,
      files_created = c(clean_file, clean_rds, clean_sf_rds, type_localities_file)
    )
  })
}