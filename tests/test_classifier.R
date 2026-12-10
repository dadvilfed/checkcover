#!/usr/bin/env Rscript
# Classifier fix (Lucian bug 1 — whole dataset): fewer than three DISTINCT
# localities must be classified "endemic" (short-range), with EOO = NA (not 0).
# Exercises the REAL calculate_indigenous_metrics() and
# calculate_non_indigenous_metrics(). Part 1 uses only the undefined-EOO paths,
# which never invoke sf (the convex hull needs >=3 unique points); part 2, which
# computes a real EOO, runs only where sf is installed.
#
# 2026-09: the rule counted RECORDS. C (3 records at 2 localities) and D (4
# records at 1 locality) therefore fell through to "regional" / "widespread"
# with an undefined EOO — 8 taxa in 1.0, among them Cambarus veitchorum. This
# test used to assert C == "regional"; it now asserts the rule as published.

.root <- local({
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f) == 1L && nzchar(f)) normalizePath(file.path(dirname(f), "..")) else normalizePath(getwd())
})
setwd(.root)

suppressWarnings(suppressMessages({
  library(dplyr)
  source("R/00_logging.R"); source("R/00_helpers.R")
  if (exists("init_logger")) try(init_logger(), silent = TRUE)
  source("R/03a_metrics_indigenous.R")
  source("R/04a_metrics_non_indigenous.R")
}))

# A: 1 record; B: 2 records; C: 3 records at 2 unique coords; D: 4 records at
# 1 unique coord. EOO undefined for all four. All single-continent.
cd <- data.frame(
  species = c("A","B","B","C","C","C","D","D","D","D"),
  country = "RO", continents = "Europe",
  longitude = c(22,23,24,25,25,26,27,27,27,27), latitude = c(46,47,48,49,49,50,45,45,45,45),
  year = 1990:1999, temporal_status = "active", stringsAsFactors = FALSE)

res <- calculate_indigenous_metrics(list(clean_data = cd, clean_sf = NULL), output_dir = tempdir())
m <- res$metrics[order(res$metrics$species), ]
cat_of <- function(d, col, sp) d[[col]][d$species == sp]

pass <- all(vapply(c("A","B","C","D"), function(s) identical(cat_of(m, "iucn_category", s), "endemic"), NA)) &&
        all(is.na(m$eoo_km2)) &&
        identical(as.integer(m$n_localities), c(1L, 2L, 2L, 1L))

cat("[test_classifier] indigenous: ",
    paste0(m$species, "=", m$iucn_category, collapse = " "),
    " | all EOO NA=", all(is.na(m$eoo_km2)), "\n", sep = "")

# --- Non-indigenous classifier (fix C) --------------------------------------
# <3 localities => EOO undefined. Previously these fell through `TRUE ~ "widespread"`
# and were labelled widespread purely because EOO was NA (10 of 29 in v1.0).
# They must be "local", mirroring the indigenous <3 => endemic rule.
resn <- calculate_non_indigenous_metrics(list(clean_data = cd, clean_sf = NULL),
                                         output_dir = tempdir())
mn <- resn$metrics[order(resn$metrics$species), ]
pass_n <- all(vapply(c("A","B","C","D"), function(s) identical(cat_of(mn, "category", s), "local"), NA)) &&
          all(is.na(mn$eoo_km2))

cat("[test_classifier] non-indigenous: ",
    paste0(mn$species, "=", mn$category, collapse = " "), "\n", sep = "")
pass <- pass && pass_n

# --- Part 2: three distinct localities are NOT forced to the short-range class
# E: 3 records at 3 localities several degrees apart (EOO far above 5,000 km²).
if (requireNamespace("sf", quietly = TRUE)) {
  ce <- data.frame(species = "E", country = "RO", continents = "Europe",
                   longitude = c(21, 26, 23), latitude = c(44, 44, 48),
                   year = 2000:2002, temporal_status = "active", stringsAsFactors = FALSE)
  me  <- calculate_indigenous_metrics(list(clean_data = ce, clean_sf = NULL), output_dir = tempdir())$metrics
  mne <- calculate_non_indigenous_metrics(list(clean_data = ce, clean_sf = NULL), output_dir = tempdir())$metrics
  pass_e <- identical(me$iucn_category, "regional") && identical(mne$category, "widespread") &&
            isTRUE(me$eoo_km2 > 5000)
  cat(sprintf("[test_classifier] 3 distinct localities: indigenous=%s non-indigenous=%s EOO=%.0f km2\n",
              me$iucn_category, mne$category, me$eoo_km2))
  pass <- pass && pass_e

  # --- Part 3: the area decides; Europe + Asia is one landmass (Lucian, 2026-12)
  # P: P. pachypus-like, 6 records in Ukraine (Europe) and 9 in Central Asia:
  #    two continents, one landmass, EOO far above 5,000 km2 -> regional (was
  #    cosmopolitan).
  # S: a tiny range straddling Europe and Asia, 2 countries, EOO < 5,000 km2
  #    -> endemic (was cosmopolitan: two continents came first).
  # G: native on Eurasia AND North America, both above the thresholds -> still
  #    cosmopolitan.
  mk <- function(sp, cont, country, lon, lat) data.frame(species = sp, country = country,
    continents = cont, longitude = lon, latitude = lat, year = 2000, temporal_status = "active",
    stringsAsFactors = FALSE)
  cp <- rbind(
    mk("P", "Europe", "UA", 30 + 0:5 * 0.8, 46 + 0:5 * 0.3),
    mk("P", "Asia", c("KZ", "TM", "KZ"), 50 + 0:8 * 1.0, 40 + 0:8 * 0.6),
    mk("S", "Europe", "GE", 41.50 + 0:4 * 0.01, 41.50 + c(0, 0.01, 0, 0.01, 0)),
    mk("S", "Asia", "TR", 41.55 + 0:4 * 0.01, 41.45 + c(0, 0.01, 0, 0.01, 0)),
    mk("G", "Europe", "DE", 8 + 0:5, 48 + c(0, 1, 0, 1, 0, 1)),
    mk("G", "North America", "US", -95 + 0:5, 35 + c(0, 1, 0, 1, 0, 1)))
  mc <- calculate_indigenous_metrics(list(clean_data = cp, clean_sf = NULL), output_dir = tempdir())$metrics
  pass_c <- identical(cat_of(mc, "iucn_category", "P"), "regional") &&
            identical(cat_of(mc, "iucn_category", "S"), "endemic") &&
            identical(cat_of(mc, "iucn_category", "G"), "cosmopolitan") &&
            identical(as.integer(cat_of(mc, "n_continents", "P")), 2L)
  cat(sprintf("[test_classifier] landmasses: P (Europe+Asia, EOO %.0f) = %s; S (Europe+Asia, EOO %.0f) = %s; G (Europe+N. America) = %s\n",
              cat_of(mc, "eoo_km2", "P"), cat_of(mc, "iucn_category", "P"),
              cat_of(mc, "eoo_km2", "S"), cat_of(mc, "iucn_category", "S"), cat_of(mc, "iucn_category", "G")))
  pass <- pass && pass_c
} else cat("[test_classifier] sf not installed: part 2 skipped\n")

cat(sprintf("[test_classifier] %s\n", if (pass) "PASS" else "FAIL"))
quit(status = if (pass) 0 else 1)
