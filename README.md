# cheCkOVER

**A reproducible framework for turning curated biodiversity occurrence records
into publication-ready, versioned species packages.**

[![License: CC BY 4.0](https://img.shields.io/badge/License-CC%20BY%204.0-lightgrey.svg)](https://creativecommons.org/licenses/by/4.0/)
[![R Version](https://img.shields.io/badge/R-%E2%89%A5%204.2.0-blue.svg)](https://www.r-project.org/)

cheCkOVER ingests occurrence records, enriches them with spatial context,
computes distribution metrics, and emits a self-contained package per species —
maps, metrics, a geo-narrative, and a bibliography — with a per-run audit trail.
It was built for the [World of Crayfish](https://world.crayfish.ro) database
(~124k records, 676 species) but is not crayfish-specific.

---

## Table of contents

- [What it produces](#what-it-produces)
  - [Where things live](#where-things-live)
- [Design principles](#design-principles)
- [Installation](#installation)
- [Reference data](#reference-data)
- [Try it on the demo dataset first](#try-it-on-the-demo-dataset-first)
- [Running the pipeline](#running-the-pipeline)
  - [Configuration reference](#configuration-reference)
  - [Parallelisation](#parallelisation)
- [Running as a service](#running-as-a-service)
- [Versioning and change detection](#versioning-and-change-detection)
  - [Outcomes](#outcomes)
  - [Restricting a run to approved taxa](#restricting-a-run-to-approved-taxa)
  - [Which code built a revision](#which-code-built-a-revision)
  - [Forcing a reprocess](#forcing-a-reprocess)
- [Troubleshooting](#troubleshooting)
- [Verification](#verification)
- [Module map](#module-map)
- [Conventions that matter](#conventions-that-matter)
- [Data availability](#data-availability)
- [Citation](#citation)
- [License](#license)

---

## What it produces

For every species, under `<root>/<version>/<Species_name>/`:

```
Astacus_astacus/
├── package_metadata.json      metrics, provenance, snapshot, contents
├── maps/                      EOO, AOO, HydroBASINS (GeoJSON + KML)
├── narratives/                canonical .md, formal .txt, structured .json
├── citations/                 BibTeX, CSV, JSON, CITATION.cff
├── file_manifest.csv          sizes + MD5 per file
└── README.md
```

Run-level scaffolding lives in `<root>/<version>/checkover/` (manifest,
fingerprints, index, `records_used.tsv`, `_audit_report.json`) — deliberately
outside the species namespace so a consuming platform can treat every
`Genus_species/` folder as a drop-in unit.

**A revision folder carries no coordinates.** `<root>/<version>/` is what a
platform installs, so nothing in it may hold a record location: not a package,
not the scaffolding, not a log. The cleaned input table (`clean_occurrences.tsv`)
is a run input. It stays in the run's work directory and is never copied into
the revision. Revisions built before 2026-09 did copy it into
`<version>/checkover/`; do not republish them.

What a platform gets instead is `checkover/records_used.tsv`: one row per record
the run used, with exactly three columns — `record_id`, `species`, `state`
(`active`, `suppressed` or `extinct`). It says which records stand behind each
package without saying where they are.

### Where things live

Two directories, never one inside the other:

| | Setting | Holds | Coordinates |
|---|---|---|---|
| **Output root** | `root_output_dir` | revision folders `1.0/`, `1.1/`, … and **nothing else** | none, enforced by the audit |
| **State dir** | `state_dir` | `runs/<run_id>/` (work files, incl. `clean_occurrences.tsv`), `cache/` (reference layers), `logs/`, `temporal/` (per-species occurrence snapshots), `_registry.json` | `runs/` and `temporal/` |

The output root is what a platform mirrors and installs, so it holds revision
folders only. The preflight warns about anything else there, and a service run
refuses to start.

**A state dir belongs to one output root.** `temporal/` is the history of that
root's revisions, and comparing taxa against another series' history would give
wrong temporal deltas without any error. The preflight refuses a state dir whose
history has no revisions to match. `cache/` holds reference layers only, and
can be copied into a new state dir to save hours of rebuilding.

**Moving from the old layout.** Until 2026-09 all of this sat inside the output
root. To keep using such an output root, move the working state out:

```bash
mkdir -p checkover_state
mv checkover_output/runs checkover_output/cache checkover_output/logs \
   checkover_output/temporal checkover_output/_registry.json checkover_state/
```

For a fresh series (such as the clean 1.0), start with an empty output root and
an empty state dir, copying only `cache/`.

The run's work directory (`<state_dir>/runs/<run_id>/`, or `work/` in the run
home for a [service run](#running-as-a-service)) also carries an audit of what
was discarded during ingest:

```
ingest_validation_report.tsv   count and reason for every removed record
ingest_dropped_records.tsv     identifiers of those records (no coordinates)
```

Spatial outputs are **GeoJSON and KML**. KMZ is not produced.

---

## Design principles

**One source of truth for every number.** `package_metadata.json`'s `metrics`
object is canonical. The narrative generator is a *pure formatter*: it never
recomputes a count, percentage or year. If a number appears in a narrative it
came from that object, so the prose and the JSON cannot drift apart.

**Metrics describe the active set.** Records flagged extinct, and records
suppressed by the extinction mask, are excluded from every metric — AOO, EOO,
counts, percentages, basins, protected areas. Maps are drawn from the same
active set, so a map can never show range that the metrics have already
retired.

**Missing data must never change a conclusion.** Geography that cannot be
resolved is written as the explicit sentinel `unresolved` — never a guess or a
placeholder — and is excluded from all counts and from category assignment.

**The source database wins.** Where the input already supplies country,
continent or subnational unit, cheCkOVER uses it verbatim and never recomputes
or overwrites it. Spatial lookup runs only to fill genuine gaps.

**Extinction is a data state, not a verdict.** A species reduced to zero active
occurrences is reported as `Extinct` with a mandatory disclaimer stating that
this reflects the state of the data and warrants field verification — never as
a biological determination.

---

## Installation

cheCkOVER is a set of scripts, not an R package. There is nothing to
`install.packages()` — you clone the repository and run the entry-point script
from inside it.

**1. Clone the repository.**

```bash
git clone https://github.com/dadvilfed/checkcover.git
cd checkcover
```

**2. Install the CRAN dependencies.** From an R session opened *in that
directory*:

```r
source("config.R")
install.packages(REQUIRED_PACKAGES)
```

`REQUIRED_PACKAGES` in `config.R` is the authoritative list — installing from it
cannot drift out of step with what the code loads.

**3. Install the packages that are not on CRAN.** `install.packages()` cannot
fetch these and will fail with "package is not available":

```r
install.packages("remotes")
remotes::install_github("tomroh/ecoregions@4b9209885bcc7354bb987be3be1c33c1f48a7cab")
```

`ecoregions` supplies the TEOW terrestrial-ecoregion polygons used by Module 2C.
It is **required** — unlike FEOW, TEOW has no local-file alternative. The pin is
the commit the production runs use, and the Docker image installs the same one;
both come from `GITHUB_PACKAGES` in `config.R`.

Optionally, `remotes::install_github("brunomioto/feowR")` provides an alternative
source for freshwater ecoregions; see `CONFIG$spatial$feow_source` below. The
default (`"local"`) does not need it.

**4. Check your setup before running anything.**

```r
source("config.R"); source("R/00_logging.R"); source("R/00_helpers.R")
source("R/00_dwc_fields.R"); source("R/00_preflight.R")
preflight_check(CONFIG, strict = FALSE)
```

This verifies every input, lookup table, reference layer, package and output
path, and reports **everything** that is missing in one pass. The full pipeline
runs the same check automatically and refuses to start if anything blocking is
absent, so a broken setup costs one run to diagnose rather than one run per
missing file.

R ≥ 4.2 is recommended (developed and verified on 4.5.2). `sf` needs system
GDAL/GEOS/PROJ. On Ubuntu: `apt install libgdal-dev libgeos-dev libproj-dev
libudunits2-dev`. The `Dockerfile` in this repository provides a working stack
if you would rather not build one.

### Resources and runtime

A full 124k-record / 676-species run needs roughly **32 GB RAM**; peak RSS
observed is ~22–32 GB. It will not run on a typical laptop. Lower
`CONFIG$memory$batch_size` for smaller machines, or run a subset.

**Runtime is dominated by the protected-area step.** Earlier versions of this
README quoted ~3 hours for a full run; that figure predated a change in how
WDPA geometries were cleaned and was not achievable with the shipped settings.
`wdpar::wdpa_clean()` defaults `erase_overlaps = TRUE`, an operation the wdpar
authors themselves recommend disabling for larger datasets, and with it enabled
a **four-species** dataset can take the better part of a day.

`CONFIG$spatial$wdpa_erase_overlaps` now exposes it and defaults to `FALSE`.
With that default, a full production run took **~29 hours** end to end
(2026-08, 677 species, 8 cores), of which ~24 hours was HydroBASINS assignment
and ~1.7 hours WDPA. Budget accordingly: this is an overnight job, not a
coffee-break one. A four-species demo run takes minutes.

---

## Reference data

Not redistributed here — licences belong to the providers. Download and place
under `spatial_data/`:

| Layer | Source | Used for |
|---|---|---|
| HydroBASINS L6/L8/L10 | [HydroSHEDS](https://www.hydrosheds.org/products/hydrobasins) | basin assignment |
| FEOW | [feow.org](https://www.feow.org/) | freshwater ecoregions |
| WDPA | [Protected Planet](https://www.protectedplanet.net/) | protected-area overlap |
| GADM v4.1 | [gadm.org](https://gadm.org) | country / admin-1 fallback |
| Natural Earth | via `rnaturalearth` | continents, admin-0 fallback |
| TEOW | WWF | terrestrial ecoregions |

Offline lookups ship with the repo: `WoC_canonical_country_continent.tsv`
(canonical geographic vocabulary), `Table_S3.tsv` (the hydronym table,
Supplement File S2: names for every HydroBASINS v1c unit at levels 6, 8 and
10, 42 MB, sha256 `0e621b21…0191`, completed in 2026-09 from HydroRIVERS v1.0,
Wikidata (CC0) and GeoNames (CC-BY 4.0); how, and what to cite, in
[Table_S3_README.md](Table_S3_README.md)),
`(Table_S4)ecoregions_list.tsv` (freshwater ecoregion names) and
`(Table_S2)vernacular_names_wide.tsv` (curated common names). The last two also
serve as manuscript supplements, hence the prefixed filenames — set
`CONFIG$dictionaries$feow` and `CONFIG$vernaculars$path` to match them.

---

## Try it on the demo dataset first

A 519-record, 4-species extract from the Ponto-Caspian crayfish data ships in
`demo_data/WoC_demo_Pontastacus.tsv` (all records are `confidentialityLevel 0`,
i.e. public). It exercises both population streams, a type locality, a
widespread taxon and one with too few records for an EOO. It holds no
extinction claim, so every record comes out `active`.

It is small in records, not in time: the reference layers are loaded in full
whatever the number of taxa. On the UVT server (2026-09-22) it took about 90
minutes and peaked at 16 GB of RAM, two thirds of it HydroBASINS (about half an
hour per population stream) and a fifth WDPA, with a warm reference cache.

```r
CONFIG$input_file        <- "demo_data/WoC_demo_Pontastacus.tsv"
CONFIG$framework_version <- "0.1"
```

```bash
Rscript checkcover_main.R
```

Expected: 519 records in, 15 removed as duplicates, **504 retained across 4
species** — 252 indigenous, 252 non-indigenous. The reference layers are still
required, so run `preflight_check()` first.

---

## Running the pipeline

Edit `config.R`, then `Rscript checkcover_main.R`.

The run refuses to start if `framework_version` already has output on disk —
the usual guard against silently overwriting a published version. Archive or
bump the version.

### Configuration reference

`config.R` is commented throughout; this is the summary. Everything not listed
has a working default.

**Paths and identity**

| Setting | Default | What it does |
|---|---|---|
| `input_file` | `"WoC_1_0.tsv"` | Occurrence export to process. |
| `root_output_dir` | `"checkover_output"` | Revision folders only. See [Where things live](#where-things-live). |
| `state_dir` | `"checkover_state"` | Working state: runs, cache, logs, temporal history. Never inside `root_output_dir`. |
| `framework_version` | `"1.0"` | Output folder `<root>/<version>/`. Must match `^\d+\.\d+$`. |
| `version` | `"production"` | Run id. **Change it to force a re-ingest** — reusing it resumes from cached data. |
| `code_tag` | `NULL` | Recorded as `provenance.code_version`. Leave `NULL`; see [Which code built a revision](#which-code-built-a-revision). |

**Reference layers** (`CONFIG$spatial`)

| Setting | Default | What it does |
|---|---|---|
| `hydro_dir` | `"spatial_data/hydrobasins"` | Where you unpacked HydroBASINS. |
| `hydro_files` | `lev06/08/10` | Filenames per level; all three required. |
| `hydro_bbox` | `50` | Bounding-box expansion (km) when cropping basins. |
| `feow_source` | `"local"` | `"local"` (your shapefile), `"feowR"` (the package), or `"auto"`. |
| `feow_path` | `spatial_data/feow/...` | Used when `feow_source` is `"local"`. |
| `wdpa_km` | `2` | Buffer (km) around protected areas. |
| `wdpa_erase_overlaps` | `FALSE` | Passed to `wdpa_clean()`. **The single largest runtime lever** — see Resources. |
| `gadm_version`, `ne_scale` | `"4.1"`, `"medium"` | GADM release and Natural Earth resolution. |

**Lookup tables**

| Setting | Default |
|---|---|
| `vernaculars$path` | `"(Table_S2)vernacular_names_wide.tsv"` |
| `dictionaries$feow` | `"(Table_S4)ecoregions_list.tsv"` |
| `dictionaries$hydrobasins` | `"Table_S3.tsv"` |

The parenthesised prefixes are part of the filenames — these tables double as
manuscript supplements.

**Analysis**

| Setting | Default | What it does |
|---|---|---|
| `clustering$method` | `"basin"` | `"basin"` connects records sharing a HydroBASINS unit; `"euclidean"` is the distance-only fallback. |
| `clustering$threshold_km` | `10` | Separation above which records in *different* basins are separate clusters. **Provisional** — see Conventions. |
| `clustering$linkage` | `"single"` | Required for `"basin"`, not merely preferred — see Conventions. |
| `temporal$enabled` | `TRUE` | Per-species versioned temporal tracking (Modules 11–13). |
| `temporal$major_bump` | `FALSE` | Force v1.x → v2.0 instead of v1.x+1. |
| `force_reprocess` | `FALSE` | `TRUE`, or a vector of species, to rebuild despite unchanged data. See below. |
| `species_scope` | `NULL` | A vector of species: only these may be reprocessed; other changed taxa are `deferred`. See below. |

**Resources**

| Setting | Default | What it does |
|---|---|---|
| `memory$batch_size` | `5` | Species per batch. Lower it on smaller machines. |
| `memory$max_worker_memory` | `1500` | MB per worker. |
| `reporting$formats` | `c("geojson","kml")` | Map output formats. KMZ is **not** produced. |
| `parallel$force_sequential` | `TRUE` | See Parallelisation. |
| `reporting$parallel_maps` | `FALSE` | **Inert.** See Parallelisation. |

### Parallelisation

**cheCkOVER does not run in parallel.** Every run is sequential on every
platform, regardless of `parallel$force_sequential`, `parallel$workers` or
`reporting$parallel_maps` — nothing reads those settings.

`R/08_maps_parallel.R` exists but is never sourced and never called. It is an
unfinished experiment, kept deliberately because the problem is still open.
Each worker needed its own copy of the HydroBASINS layers, so memory cost scaled
with worker count instead of being amortised; runs died with allocation
failures, and the configurations that survived were not meaningfully faster,
because the work is dominated by geometry operations that were already
memory-bound. Making it work needs the reference layers shared rather than
duplicated, which is a larger change than parallelising the loop.

Treat parallel execution as future work, not a feature.

### Input format

A tab-separated export with Darwin Core-aligned headers. Required:
`scientificName`, `decimalLatitude`, `decimalLongitude`, `year`,
`establishmentMeans`. Optional but used when present: `occurrenceOrigin`,
`claimExtinction`, `continent`, `country`, `county`, `catalogNumber`,
`institutionCode`, `confidentialityLevel`, `contributor`, `occurrenceRemarks`,
citation fields. Legacy WoC headers are still accepted via an alias table
(`R/00_dwc_fields.R`).

> **Note on delimiters.** Free-text fields containing an unescaped tab or
> newline will shift or split a row. cheCkOVER detects the resulting nonsense
> geography and routes those records to the fallback, but it is far better to
> escape them at export time.

---

## Running as a service

A platform such as World of Crayfish runs cheCkOVER without editing code. It
writes a **run file** and points the environment variable `CHECKOVER_RUN` at
it. The run file's values override `config.R`; without it, `config.R` is the
whole configuration, exactly as for a manual run.

```json
{ "run_id":            "run_20261015_a1b2",
  "framework_version": "1.3",
  "input_file":        "/data/runs/run_20261015_a1b2/input.tsv",
  "root_output_dir":   "/data/output",
  "state_dir":         "/data/state",
  "species_scope":     ["Austropotamobius_fulcisianus"],
  "code_tag":          "runtime-1.3" }
```

- `framework_version`, `input_file`, `root_output_dir` and `state_dir` are
  **required**: a service run never falls back to `config.R` for them.
- `framework_version` is a **string**. As a JSON number, `1.10` would reach R
  as `1.1`.
- Any other setting of `config.R` may be given. An object merges into its
  section, e.g. `"spatial": {"hydro_dir": "/data/spatial/hydrobasins"}`.
- An unknown key is refused, not ignored, so a typo cannot silently become a
  `config.R` default.
- `run_id` defaults to the name of the folder holding the run file.
- `species_scope` and `force_reprocess` list taxa by **package id**
  (`Astacus_astacus`), the manifest's keys. A display name, or an id that
  matches no taxon in the input, is refused with every such entry listed.
- The input must be UTF-8 without a byte-order mark; a service run refuses
  anything else. Convert an emailed `.xlsx` export with
  `Rscript tools/xlsx_to_tsv.R <export.xlsx> <input.tsv>`, never by saving it
  as text from a spreadsheet. A spreadsheet save turns it into Windows-1252,
  loses the letters that encoding lacks, and changes the fingerprints of the
  records it touches. A run by hand only warns, and decodes Windows-1252.

The full interface — run file, input table, what counts as a change, exit
codes, and the schemas of every file a platform reads — is specified in
[SERVICE_CONTRACT.md](SERVICE_CONTRACT.md).

That folder is the **run home**, and everything the run writes outside the
revision goes there:

| File | Written by | What it is |
|---|---|---|
| `run.json` | the runner | the run file |
| `input.tsv` | the runner | the frozen input table |
| `run.log` | cheCkOVER | the log, for progress. Prints record ids, never coordinates |
| `preflight.json` | cheCkOVER | every problem the preflight found; `"status": "refused"` means nothing ran |
| `status.json` | cheCkOVER | `running`, `succeeded`, `failed` or `refused`, with the error message |
| `work/` | cheCkOVER | working files, including coordinates. Never uploaded |

**Exit codes.**

| Code | Meaning | What is left behind |
|---|---|---|
| `0` | succeeded | a complete `<root>/<version>/` |
| `1` | failed during the run | possibly a partial `<root>/<version>/`, never to be uploaded |
| `2` | refused before processing | nothing in the output root; the reasons are in `preflight.json` |

**A service run never writes into an existing revision folder.** The platform
always hands out a revision number that does not exist yet, so a folder that is
already there is a failed attempt's partial output. The run refuses (exit 2)
until the runner deletes it.

**A retry is safe.** The temporal history is transactional across a run: it is
checkpointed before processing, and the checkpoint is kept until the run
succeeds. A run that finds a checkpoint knows the previous run did not
complete, whatever the cause, and restores the history first. So after any
failure, delete the partial revision folder and `work/`, and rerun the same
run file.

**One run at a time per state dir.** A revision inherits from the one before
it, and runs share `temporal/`, so two runs must never overlap.

The step-by-step procedures — starting a run, a run that dies mid-way, a full
disk, rebuilding the image, a reboot during a run — are in
[RUNBOOK.md](RUNBOOK.md).

---

## Versioning and change detection

Runs are **sparse**. Each species is fingerprinted (SHA-256 over its
comparison columns); a species whose fingerprint is unchanged since the
previous version is not reprocessed — the manifest points at the version where
its artifacts already live. Only `new` and `reprocessed` species are rebuilt.

This makes an incremental version cheap: the v1.0 → v1.1 run in the reference
dataset reprocessed 16 of 676 species. `<version>/checkover/manifest.json` is
the consumer-facing record of what lives where.

**The change rule is exact.** A taxon's fingerprint covers 23 columns of every
one of its records: `record_id`, `longitude`, `latitude`, `year`, `is_extinct`,
`is_type_locality`, `population_status`, `status.x`, `accuracy`, `doi`, `url`,
`citation`, `contributor`, `confidentiality_level`, `is_sensitive`,
`occurrence_origin`, `country`, `continents`, `admin_1`,
`extinction_remarks`, `citation_all`, `doi_all` and `url_all`. Any difference
in any of them — one record added, removed or edited — marks the taxon
changed. There is no minimum size of change. (The ±5 % of
`trend_vs_previous` in `package_metadata.json` is the threshold of an AOO
change class against the taxon's previous package, and has nothing to do with
change detection. The narratives state the measured values instead.)

Each run also keeps its whole fingerprint input in the state dir
(`<state_dir>/inputs/<version>/`), so a package can list what changed in its
taxon's input since the taxon's previous package: extinction claims added,
records added, withdrawn and revised.

The last eight joined for the clean 1.0: each reaches the packages, so editing
it in the source used to leave a stale package marked `unchanged`. Which input
columns feed which fingerprint column, and how values are normalised, is in
[SERVICE_CONTRACT.md](SERVICE_CONTRACT.md#3-what-counts-as-a-change).

### Outcomes

Every taxon in the input gets exactly one outcome in the manifest:

| Outcome | Data since its source revision | Processed | Package | `source_version` |
|---|---|---|---|---|
| `new` | never seen before | yes | built in this revision | this revision |
| `reprocessed` | changed, or forced | yes | built in this revision | this revision |
| `unchanged` | identical | no | inherited | the revision holding its artifacts |
| `deferred` | changed, but outside `species_scope` | no | inherited, now out of date | the revision holding its artifacts |
| `deferred_new` | never seen, outside `species_scope` | no | **none** | `null` |

`deferred` and `deferred_new` occur only when `species_scope` is set.

### Restricting a run to approved taxa

`species_scope` limits which taxa a run may reprocess. The input is still the
full cohort — fingerprints and inheritance need the whole table — but only
listed taxa, plus any in `force_reprocess`, are rebuilt:

```r
CONFIG$species_scope <- NULL                          # every changed taxon (a full run)
CONFIG$species_scope <- c("Astacus astacus", "Pontastacus leptodactylus")
```

This is how a platform such as World of Crayfish reprocesses exactly what an
administrator approved. The `deferred` and `deferred_new` entries in the
manifest are the queue for the next request.

A deferred change is never lost. For a `deferred` taxon the manifest records
two fingerprints: `fingerprint` (the current data) and `fingerprint_at_source`
(the data its inherited package was built from). The next run compares against
the source fingerprint, so it still sees the change and reprocesses the taxon
once it is in scope. A `deferred_new` entry is skipped entirely by later runs,
so the taxon is `new` the first time it is in scope.

### Which code built a revision

`framework_version` names the revision; it says nothing about the code. That is
recorded separately as `provenance.code_version` in every `package_metadata.json`
and as `code_version` at the top of `manifest.json`, resolved in this order:

1. `CONFIG$code_tag`, if set (a service passes the tag it deployed)
2. the `CHECKOVER_CODE_VERSION` environment variable (set by the Docker build
   argument `CODE_VERSION`)
3. `git describe --tags --always --dirty`, prefixed `git:`
4. `"unknown"`

Build and run production revisions from a tag. A value ending in `-dirty` means
the working tree had uncommitted changes, and the revision cannot be traced to
any published code.

### Forcing a reprocess

Fingerprints cover the **input data**, so a code-only change — a new output
property, a geometry fix, a renamed JSON key — is invisible to change
detection. Every species comes out `unchanged`, keeps inheriting the previous
version's artifacts, and the fix never reaches the output. `force_reprocess`
in `config.R` is the override:

```r
CONFIG$force_reprocess <- FALSE                  # normal sparse versioning
CONFIG$force_reprocess <- TRUE                   # rebuild every species
CONFIG$force_reprocess <- c("Cherax destructor") # rebuild only these
```

The vector form accepts either the display name or the package id
(`Cherax_destructor`); names matching no species in the run are reported rather
than silently ignored.

Forced species are recorded as `reprocessed` — never `new`, which would drop
`prior_source_version` and cost the temporal delta — with a `change_summary`
stating the reprocess was forced, so a manifest full of reprocessed species is
never mistaken for that many real data changes. The temporal pipeline is
unaffected: Phase 5C runs its own data comparison and still skips species whose
occurrences are identical, so no spurious per-species versions are created.

Use it for code-only changes, then set it back to `FALSE`. Data changes need no
override.

---

## Troubleshooting

Run `preflight_check(CONFIG, strict = FALSE)` first — it catches most of these
before anything is processed.

**`package 'ecoregions' is not available`** — it is not on CRAN. Install it with
`remotes::install_github("tomroh/ecoregions@4b9209885bcc7354bb987be3be1c33c1f48a7cab")`.
It is required: TEOW has no local-file alternative.

**`Vernacular file path is invalid`** — `CONFIG$vernaculars$path` must name a
file that exists. The shipped table is `(Table_S2)vernacular_names_wide.tsv`;
the parenthesised prefix is part of the filename.

**The run produced empty outputs and no obvious error** — almost always a
missing `establishmentMeans`. cheCkOVER splits occurrences into indigenous and
non-indigenous streams, and a record with neither value enters neither. The run
now prints how many records this affects; if it is all of them, nothing
meaningful is produced. GBIF exports frequently carry the column but leave it
empty. `occurrenceOrigin` (native / type locality / introduced / invasive /
cryptogenic) is a **different field** and is not a substitute.

**Records disappeared between input and output** — read
`ingest_validation_report.tsv` in the run directory. It gives the count and
reason for every removal, and `ingest_dropped_records.tsv` lists the
identifiers. Note that de-duplication keys on species + coordinates + year, so
two records of the same occurrence from different sources collapse to one.

**Some species have no taxonomic hierarchy** — WoRMS could not resolve those
names; the run reports which. Occurrences are still processed and still get
metrics. The usual cause is an authorship string left in the name field (common
in GBIF exports: `Astacus astacus (Linnaeus, 1758)` rather than
`Astacus astacus`).

**It has been running for hours** — check `CONFIG$spatial$wdpa_erase_overlaps`
is `FALSE`, and see Resources for what a realistic runtime looks like. This is
an overnight job at full scale.

**`framework_version already has output on disk`** — deliberate. Bump
`CONFIG$framework_version` or archive the existing folder.

**Nothing was reprocessed even though I changed the code** — change detection
fingerprints the *data*, not the code. Set `CONFIG$force_reprocess <- TRUE`, or
name specific species. See Forcing a reprocess.

---

## Verification

Two gates ship with the repository, both runnable standalone:

```bash
Rscript tests/run_all.R                              # unit + regression suite
Rscript tests/audit_packages.R checkover_output/1.0  # per-package integrity
```

**`tests/run_all.R`** — every `tests/test_*.R` (36 at present), covering the
classifier, extinction handling, the geographic fallback, vocabulary, Darwin
Core mapping, fingerprinting, species scope, service mode, revision numbering,
the citation, basin resolution, narrative consistency and the coordinate-free
rule. Each runs in its own process.

**`tests/audit_packages.R`** — for every species package, asserts the expected
artifacts exist and are non-empty, and that every headline number in the
narrative equals the corresponding field in `package_metadata.json`. It then
scans the whole revision folder for coordinates: R binaries, table columns or
JSON keys named like coordinates (`latitude`, `decimalLongitude`, `x`, …),
decimal latitude/longitude pairs in text, and `Point` geometries in `maps/`
(range polygons are exempt). The report is written to
`<version>/checkover/_audit_report.json`. Exits non-zero on any mismatch or any
coordinate finding. Run it before publishing anything.

> The polygon exemption is a policy choice, not a proof of safety: an EOO
> convex hull's corners are exact record localities, including confidential
> ones.

**`tools/collect_server_facts.sh`** — for a server that runs cheCkOVER as a
service. Read-only; it writes `server_facts_<host>_<date>.txt` with the OS,
container runtime, R and GDAL/GEOS/PROJ stack, package versions, the deployed
commit, output sizes, and a check of a mirrored output root (file checksums
against `file_manifest.csv`, any leftover `clean_occurrences.tsv`, and the
coordinate scan above). It prints counts and sizes, never coordinates.

```bash
bash tools/collect_server_facts.sh /path/to/checkcover /path/to/checkover_output
```

A third check runs inside the pipeline itself: Module 2C writes
`geographic_integrity.{json,tsv}` to the run directory each run, recording how
many records took their geography from the source database, how many were
derived from coordinates, and how many could not be resolved — broken down by
species, so gaps surface in the log immediately rather than in a later figure.

---

## Module map

| Stage | Module | Does |
|---|---|---|
| 0 | `00_helpers`, `00_logging`, `00_run_context` | shared utilities, logging, run context + fingerprinting |
| 0 | `00_geo_canon` | canonical geographic vocabulary; `unresolved` sentinel |
| 0 | `00_dwc_fields` | Darwin Core ↔ internal field mapping (exposed layer only) |
| 0 | `00_spatial_sanitize` | geometry repair; antimeridian-safe extent audit |
| 1 | `01_ingest` | load, validate, map to internal schema |
| 1 | `01e_change_detection` | per-species fingerprints → active set |
| 1 | `01b_vernacular`, `01c_split`, `01d_*` | common names, population split, clustering, scenarios |
| 2 | `02a_continents`, `02b_gadm` | continent / country / admin-1 — **native first, lookup only for gaps** |
| 2 | `02c_geo_integrity` | per-run provenance report: native / fallback / unresolved |
| 2 | `02c_teow`, `02d_feow`, `02e_wdpa`, `02f_hydrobasins` | ecoregions, protected areas, basins |
| 3–4 | `03a`/`04a` metrics, `03b`/`04b` enrich, `03c`/`04c` reports | per-population metrics and per-species report JSON |
| 5 | `05_merge_scenario3` | merge species with both native and introduced populations |
| 7–9 | `07_citations`, `08_maps`, `09_package_export` | bibliographies, map layers, package assembly |
| 10 | `10_canonical_narratives` | geo-narrative (canonical .md, .txt, .json) |
| 11–13 | `11_temporal_delta`, `12_temporal_outputs`, `13_temporal_pipeline` | version-over-version change detection and temporal maps |

Files marked `_DEPRECATED` are retained for provenance and are not sourced.

---

## Conventions that matter

These are decisions, not accidents — changing one changes published numbers.

| Rule | Value |
|---|---|
| EOO, native | one convex hull on the sphere (IUCN B1); **undefined (`NA`, never 0)** below 3 unique points, and when no hemisphere contains the points (s2 would return the whole Earth); `EOO_status` says which |
| EOO, non-indigenous | the convex hulls of the Western and Eastern Hemispheres, **summed**, split at longitude −20 / 160 (west = < −20 or ≥ 160); a side with < 3 unique points adds 0, and with no such side at all the EOO is undefined; a one-sided range keeps its single-hull value; `EOO_method` = `hemisphere_sum_20W_160E`; not mapped |
| Distribution category | the area decides: `< 3` distinct active localities, or EOO ≤ 5,000 km² and ≤ 2 countries ⇒ **endemic**, whatever the continents; otherwise native on ≥ 2 landmasses ⇒ **cosmopolitan**; otherwise **regional** |
| Cosmopolitan | landmasses, with **Europe + Asia as one** (Eurasia); a continent or landmass counts only with **≥ 5 records and ≥ 5 %** of the species' labelled records; blanks excluded. North and South America stay apart |
| Non-indigenous category | `< 3` distinct localities ⇒ **local**, not widespread |
| post-2000 | strictly `year > 2000` |
| AOO | occupied cells on a **true equal-area 2 × 2 km lattice** (EPSG:6933), 4 km² each |
| Extinction mask | records of the same taxon, native or non-indigenous, within an extinction claim's geodesic radius (its `extirpationBuffer`, else **500 m**) and dated before the claim's year are suppressed |
| Zero active records | terminal state: `status = Extinct`, AOO 0, EOO `NA`, no basins, mandatory disclaimer |
| Nearest-land snap | capped at **100 km**, and rejected if the continent appears in no other record of that species |
| Continent vocabulary | exactly six values; `Australia` is a country ⇒ `Oceania` |
| Spatial clustering | descriptive signal only — the term *fragmentation* is reserved for downstream connectivity work |
| Clustering | **basin-aware**: records sharing a HydroBASINS unit are connected regardless of distance; different units are separate unless within the threshold |
| Clustering basin level | the level already assigned per category — L10 endemic, L08 regional, L06 cosmopolitan |
| Clustering threshold | **provisional at 10 km**, for the between-basin rule only — a configuration choice, not a workflow property; recorded in every output |
| De-duplication | species + coordinates + year. **All** source citations of the collapsed group are retained in `citation_all` |
| Species names | whitespace collapsed and trimmed, then **sentence case** — which lowercases a subgenus: `Cambarellus (pandicambarus) rotatus` |
| Package folder | the normalised name with parentheses removed and spaces → `_`: `Cambarellus_pandicambarus_rotatus` |

**Name → folder is one rule, in one place.** `normalize_species_name()` and
`make_package_id()` in `R/00_helpers.R` are the only code that turns a name
into a folder; ingest, change detection, export and the temporal store all call
them. A platform matching folders to its own taxa must reproduce both steps
exactly — the subgenus lowercasing included, which affects 23 taxa.

> **Clustering results before v1.3 are not usable.** Up to and including v1.2 the
> cut height was the *mean pairwise distance of the points themselves*. With
> complete linkage the root merge sits at the maximum pairwise distance, and the
> mean is always below it, so a single cluster was unreachable by construction:
> every species with enough coordinates scored more than one cluster (494 of 494
> in v1.2), and the count tracked sample size rather than spatial structure.
> The threshold is now absolute and configurable via
> `CONFIG$clustering$threshold_km`, but the default is a placeholder pending an
> ecologically justified value. Do not cite cluster counts until it is settled.

**Clustering output keys changed with that fix.** The `spatial_clustering`
block no longer carries `mean_threshold_km`. It was a single key holding two
different things, and it was only ever accurate because the cut height happened
to *be* the mean pairwise distance — the defect above. It is replaced by:

| Key | Meaning |
|---|---|
| `threshold_km` | the absolute cut height the clusters were computed under |
| `mean_pairwise_distance_km` | a descriptive statistic of the points; **not** the threshold |

**Basin map features.** Every feature in `*_basins.geojson` (and every KML
Placemark, in ExtendedData) carries:

| Property | Example | Meaning |
|---|---|---|
| `HB_LABEL` | `"2100513510"` | HydroBASINS id of the polygon |
| `basin_name` | `"Danube"` | root of the naming hierarchy |
| `basin_name_fine` | `"Tisza - Crișul Repede"` | the specific water; exactly the string the narrative prints |
| `MAIN_BAS` | `"2100008490"` | outlet basin of the river system the polygon drains to |
| `NEXT_DOWN` | `"2100514090"` | immediately downstream basin; `"0"` at an outlet |
| `status` | `"Native"` | `Native` or `Introduced` |

All ids are exact decimal strings. The source stores them as doubles, which R
would otherwise write as `"3.1e+09"` for a round id. The KML Placemark label is
`basin_name_fine`, because the root name labels every polygon of a
restricted-range endemic identically.

About one in five level-8 polygons has no name of its own. Walking `NEXT_DOWN`
to the first named downstream basin names more of them than jumping to the
outlet via `MAIN_BAS` (for *Procambarus clarkii*, 81 vs 55 of 113 anonymous
polygons), but beyond the first hop it needs the downstream basins' own
`NEXT_DOWN`, which is not on the species' features. Some systems stay
anonymous regardless: they are unnamed in the source.

The HydroBASINS cache is validated for these columns, not just for feature
count, so a cache written before they existed is rebuilt rather than silently
reused.

Consumers reading `mean_threshold_km` (the World of Crayfish species pages do)
need updating. An earlier rename in the same block — `fragmentation_clusters` →
`n_clusters`, and the `fragmentation` block → `spatial_clustering` — is already
in effect; readers accept both spellings for one release.

Darwin Core naming applies to the **exposed layer only** — output properties,
JSON keys, export schema. Internal column names and values are unchanged, and
`dwc:`/`dcterms:` prefixes appear only in a DwC-Archive `meta.xml`.

---

## Data availability

This repository contains **code only**. The occurrence records are not included:
a majority of them carry a confidentiality flag, and their exact coordinates are
withheld by design — the export module strips coordinates and confidentiality
fields from every published package. Request data through
[World of Crayfish](https://world.crayfish.ro) under its access terms.

---

## Citation

If you use cheCkOVER, please cite it as:

> Livadariu D, Bâcu VI, Nandra CI, Ștefănuț TT, Sabou A, WoC® Contributors,
> Crandall KA, Pârvulescu L: cheCkOVER: Assessment-support workflow for
> biogeographic metrics from species occurrence data.
> <https://doi.org/10.64898/2025.12.29.696807>

Every species package carries the same reference, as `preferred-citation` in
its `CITATION.cff` and as `preferred_citation` in `package_metadata.json`. It is
defined once, as `CHECKOVER_REFERENCE` in `config.R`.

**Underlying data** — Ion, M. C. et al. (2024). World of Crayfish™: a web
platform towards real-time global mapping of freshwater crayfish and their
pathogens. *PeerJ* 12:e18229. <https://doi.org/10.7717/peerj.18229>

**Reference layers** — Natural Earth; GADM v4.1; Olson et al. (2001) *BioScience*
51:933–938 (TEOW); Abell et al. (2008) *BioScience* 58:403–414 (FEOW);
UNEP-WCMC & IUCN (2026) Protected Planet; Lehner & Grill (2013)
*Hydrological Processes* 27:2171–2186 (HydroBASINS); WoRMS Editorial Board.

---

## License

Two different things are licensed two different ways:

| What | Licence |
|---|---|
| **This software** — everything in `R/`, `tests/`, and the root scripts | **GPL-3.0-or-later** (see [`LICENSE`](LICENSE)) |
| **Data packages produced by running it** — the per-species metrics, narratives, maps and citations | **CC BY 4.0**, recorded in each package's `provenance.license` |

The split is deliberate: the pipeline is copyleft so improvements stay open,
while the biodiversity products it generates are permissively licensed so they
can be reused and cited freely.

Reference layers (Natural Earth, GADM, HydroBASINS, FEOW, TEOW, WDPA) and the
underlying occurrence records remain under their own licences and are not
redistributed here.
