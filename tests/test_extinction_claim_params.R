#!/usr/bin/env Rscript
# Extinction claims as World of Crayfish reads and applies them (Lucian,
# 2026-11/12), so the two engines mask the same records:
#   - a claim is any claimExtinction value other than empty, 0 or no;
#   - its radius is its extirpationBuffer (metres), 500 m only when empty;
#   - a claim is an atomic record of the extinction event: its own year is the
#     year of the loss, and records dated strictly before it are masked;
#   - it masks the taxon's records inside the radius whatever their population,
#     native or non-indigenous (one locality holds one population);
#   - records of that year or later, and other taxa, are not touched.
# Until 2026-12 every claim took 500 m and masked only its own population: 13
# of WoC's 210 claims declare a radius (12 of 500 m, one of 100 m).
#
# The declared radius is fingerprinted only where given, so the column rebuilds
# nothing by itself: only the taxa whose claims carry a value.

.root <- local({
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f) == 1L && nzchar(f)) normalizePath(file.path(dirname(f), "..")) else normalizePath(getwd())
})
setwd(.root)

for (p in c("sf", "dplyr", "digest")) {
  if (!requireNamespace(p, quietly = TRUE)) {
    cat(sprintf("[test_extinction_claim_params] SKIP (%s not installed)\n", p)); quit(status = 0)
  }
}
suppressWarnings(suppressMessages({
  library(dplyr); library(stringr); library(sf)
  source("R/00_logging.R"); source("R/00_helpers.R"); source("R/00_geo_canon.R")
  source("R/00_dwc_fields.R"); source("R/01_ingest.R"); source("R/00_run_context.R")
  source("R/11_temporal_delta.R"); source("R/00_preflight.R")
}))
log_info <- log_warn <- log_debug <- function(...) invisible(NULL)

pass <- 0L; fail <- 0L
ok <- function(cond, what) {
  if (isTRUE(cond)) { pass <<- pass + 1L; cat(sprintf("  PASS  %s\n", what)) }
  else              { fail <<- fail + 1L; cat(sprintf("  FAIL  %s\n", what)) }
}
same <- function(a, b) isTRUE(all.equal(a, b))

cat("== 1. reading a claim and its radius ==\n")
ok(identical(is_extinction_claim(c("Extinct", "extinct", "yes", "Possibly extinct", "",
                                   NA, "0", "no", "No", " NO ")),
             c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)),
   "a claim is any value other than empty, 0 or no, as WoC reads it")
ok(same(parse_extirpation_buffer(c("", NA, "500", "100", "1500,5", " 750 ", "0", "-5", "2 km")),
        c(NA, NA, 500, 100, 1500.5, 750, NaN, NaN, NaN)),
   "radius: metres > 0 ('.' or ','); empty -> NA (500 m); anything else -> NaN")

cat("== 2. ingest keeps the radius on claims only, under either header ==\n")
dwc <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
  occurrenceID = c("W1", "W2", "W3", "W4"),
  scientificName = "Testus x", decimalLatitude = c("45", "45.1", "45.2", "45.3"),
  decimalLongitude = "25", establishmentMeans = "indigenous", year = c("2015", "2010", "1980", "2012"),
  claimExtinction = c("Extinct", "Extinct", "", "Extinct"),
  extirpationBuffer = c("100", "", "1000", "2 km"))
out <- suppressWarnings(map_woc_to_checkover(dwc))
ok(identical(out$is_extinct, c(TRUE, TRUE, FALSE, TRUE)), "claims read from claimExtinction")
ok(same(out$extirpation_buffer, c(100, NA, NA, NA)),
   "declared on a claim kept; empty -> NA; on a record without a claim dropped; '2 km' -> 500 m")
legacy <- dwc
names(legacy) <- c("WoCID", "Crayfish_scientific_name", "Lat", "Long", "Population_status",
                   "Year_of_record", "Claim_extinction", "Extirpation_buffer")
out_l <- suppressWarnings(map_woc_to_checkover(legacy))
ok(same(out_l$extirpation_buffer, out$extirpation_buffer), "the legacy WoC header reads the same")

cat("== 3. the mask: each claim's radius, its own year ==\n")
north <- function(lat, m) lat + m / 111132          # metres north, at 45-46 N
occ <- data.frame(stringsAsFactors = FALSE,
  record_id = c("C1", "r1", "r2", "r3", "C2", "r4", "r5", "r6", "r7"),
  species   = c(rep("Testus x", 8), "Testus y"),
  latitude  = c(45, north(45, 300), north(45, 800), north(45, 300),
                46, north(46, 1500), north(46, 1500), north(46, 2600), north(46, 100)),
  longitude = c(25, 25, 25, 25, 26, 26, 26, 26, 26),
  year      = c(2010, 2000, 2000, 2015, 2015, 1990, 2016, 1990, 1990),
  is_extinct = c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE),
  comments  = NA_character_,
  extirpation_buffer = c(NA, NA, NA, NA, "2000", NA, NA, NA, NA))   # read back as text
ext <- parse_extinction_causes(occ)
ok(same(ext$buffer_radius_m, c(500, 2000)), "radius: 500 m without a declared one, 2000 m where declared")
ok(same(ext$extinction_year, c(2010, 2015)), "the year of loss is the claim's own year")
m <- do.call(rbind, lapply(split(occ, occ$species), function(d)
  suppressWarnings(apply_spatial_temporal_mask(d, parse_extinction_causes(d), log_unlinked = FALSE))))
st <- setNames(m$temporal_status, m$record_id); by <- setNames(m$suppressed_by_extinction, m$record_id)
ok(identical(unname(st[c("C1", "C2")]), c("extinct", "extinct")), "the claims are markers ('extinct')")
ok(st[["r1"]] == "suppressed" && by[["r1"]] == "C1", "300 m from a claim without a radius, before it: masked")
ok(st[["r2"]] == "active", "800 m from a claim without a radius: outside 500 m, active")
ok(st[["r3"]] == "active", "inside 500 m but after the claim's year: active")
ok(st[["r4"]] == "suppressed" && by[["r4"]] == "C2", "1500 m from a 2000 m claim, before it: masked")
ok(st[["r5"]] == "active", "inside 2000 m, after the claim's year: active")
ok(st[["r6"]] == "active", "2600 m from a 2000 m claim: outside, active")
ok(st[["r7"]] == "active", "another taxon inside the radius: active")

cat("== 4. a claim masks the taxon's records in either population ==\n")
mk <- function(id, lat, year, claim) data.frame(stringsAsFactors = FALSE, record_id = id,
  species = "Testus x", latitude = lat, longitude = 25, year = year, is_extinct = claim,
  comments = NA_character_, extirpation_buffer = NA_character_)
ind <- rbind(mk("CN", 45, 2010, TRUE), mk("N1", north(45, 200), 2000, FALSE),
             mk("N2", north(47, 200), 1990, FALSE))
nind <- rbind(mk("X1", north(45, 300), 2005, FALSE), mk("X2", north(45, 300), 2012, FALSE),
              mk("CX", 47, 2000, TRUE))
br <- apply_extinction_masking_to_branches(list(clean_data = ind), list(clean_data = nind), "Testus x")
si <- setNames(br$result_indigenous$clean_data$temporal_status, ind$record_id)
sn <- setNames(br$result_non_indigenous$clean_data$temporal_status, nind$record_id)
bn <- setNames(br$result_non_indigenous$clean_data$suppressed_by_extinction, nind$record_id)
bi <- setNames(br$result_indigenous$clean_data$suppressed_by_extinction, ind$record_id)
ok(si[["N1"]] == "suppressed", "a native claim masks the native record inside its radius")
ok(sn[["X1"]] == "suppressed" && bn[["X1"]] == "CN",
   "...and the non-indigenous record of the taxon inside it, named by the claim's id")
ok(sn[["X2"]] == "active", "a non-indigenous record after the native claim's year stays active")
ok(si[["N2"]] == "suppressed" && bi[["N2"]] == "CX", "a non-indigenous claim masks a native record inside its radius")
ok(si[["CN"]] == "extinct" && sn[["CX"]] == "extinct", "each claim stays a marker in its own population")

cat("== 5. fingerprint: changes only where a radius is declared ==\n")
fp_base <- occ[occ$species == "Testus x", c("record_id", "latitude", "longitude", "year", "is_extinct")]
fp_base$population_status <- "indigenous"
with_na <- fp_base; with_na$extirpation_buffer <- NA
declared <- with_na; declared$extirpation_buffer[declared$record_id == "C2"] <- 100
ok(identical(compute_species_fingerprint(with_na), compute_species_fingerprint(fp_base)),
   "a taxon without a declared radius keeps the fingerprint it had before the column existed")
ok(identical(names(fingerprint_frame(with_na)), names(fingerprint_frame(fp_base))),
   "...and its fingerprint frame gains no column")
ok(!identical(compute_species_fingerprint(declared), compute_species_fingerprint(with_na)),
   "a declared radius changes the taxon's fingerprint, so it is rebuilt")

cat("== 6. the version delta counts it as a revised record ==\n")
prev <- fingerprint_frame(fp_base)                      # a snapshot from before the column
d1 <- compare_taxon_inputs(prev, fingerprint_frame(with_na))
d2 <- compare_taxon_inputs(prev, fingerprint_frame(declared))
ok(d1$indigenous$records_revised == 0L, "no declared radius: nothing revised against an older snapshot")
ok(d2$indigenous$records_revised == 1L && d2$indigenous$claims_added == 0L,
   "a radius added to a kept claim: one record revised, no claim added")

cat("== 7. preflight: an unreadable radius on a claim refuses a service run ==\n")
tsv <- tempfile(fileext = ".tsv")
writeLines(c(paste("occurrenceID", "scientificName", "decimalLatitude", "decimalLongitude", "year",
                   "claimExtinction", "extirpationBuffer", sep = "\t"),
             paste("W1", "Testus x", "45", "25", "2015", "Extinct", "100",  sep = "\t"),
             paste("W2", "Testus x", "45", "25", "2015", "Extinct", "2 km", sep = "\t"),
             paste("W3", "Testus x", "45", "25", "1980", "",        "1000", sep = "\t"),
             paste("W4", "Testus x", "45", "25", "1981", "no",      "500",  sep = "\t")),
           tsv, useBytes = TRUE)
fs <- check_extinction_claims(list(input_file = tsv, service = list(run_id = "t")))
fatal <- fs[fs$severity == "FATAL", ]; warn <- fs[fs$severity == "WARNING", ]
ok(nrow(fatal) == 1L && grepl("W2", fatal$detail) && !grepl("W1", fatal$detail),
   "service run: '2 km' on a claim (W2) is FATAL, named by occurrenceID")
ok(nrow(warn) == 1L && grepl("W3", warn$detail) && grepl("W4", warn$detail),
   "a value on records without a claim (empty, 'no') only warns")
fh <- check_extinction_claims(list(input_file = tsv))
ok(all(fh$severity == "WARNING") && nrow(fh) == 2L, "a run by hand warns instead of refusing")
plain <- tempfile(fileext = ".tsv")
writeLines(c("occurrenceID\tscientificName\tclaimExtinction", "W1\tTestus x\tExtinct"), plain)
ok(nrow(check_extinction_claims(list(input_file = plain, service = list(run_id = "t")))) == 0L,
   "a table without the column: nothing to check")
unlink(c(tsv, plain))

cat(sprintf("\n[test_extinction_claim_params] %d passed, %d failed\n", pass, fail))
quit(status = if (fail > 0) 1 else 0)
