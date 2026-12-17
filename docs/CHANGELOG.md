# gbif_gap_finder — Changelog

## Unreleased — A marker for test servers

- **`GAP_FINDER_ENV_LABEL`** (for example `Test server`) puts a strip with that text above
  the header, a frame of the same colour round the window and the text at the start of the
  browser-tab title, so that a test or staging server cannot be mistaken for the public
  instance. Orange by default; `GAP_FINDER_ENV_COLOUR` takes a hex code or an R colour
  name, and the strip text turns white or near-black, whichever contrasts more. Unset, as
  on the public instance, the app looks as before. It is read when the app starts
  (`docker run -e …`), so the Dockerfile, and with it the dependency image, stays the same.

## Unreleased — Data on the July cube with Dyntaxa 2026-10-31

- `provenance/upstream_versions_SE.yml` records Dyntaxa 2026-10-31, the release the data is
  built with. Written with 01b's own writer from `data_sources_meta.rds` of the run of
  10 November: a new run of 01b would record the release GBIF serves on that day instead.

## Unreleased — Gaps filled, after the review

The sections and the Overview card show by default; `GAP_FINDER_SHOW_GAPS_FILLED=false`
hides them.

### Changed after the colleagues' first feedback (17 December 2026)

- **No separate tab: sections “See how the gaps have filled”.** The tab held too many
  panels. Its panels now sit at the end of the tabs they belong to, in sections that are
  closed until opened, each with its own dates and a header like the other card titles:
  - **Spatial:** the map of species gained or lost and of recording depth, with the cells
    against the low-data bar (the bar itself in the caption). It has its own class → order
    choice and follows the tab's coverage area (Land + sea, Land only, Sea only).
  - **Taxonomic:** gains and losses by class and order, and the species that lost cells.
  - **Concern → Threatened:** threatened species in new cells, with a red-list category
    choice.
  - **Temporal:** how old the records behind the new combinations are.
  - **Publishers:** the datasets of the new or of the gone combinations, one table with a
    switch.
  The Taxonomic, Concern and Temporal sections follow the tab's kingdom → order filters:
  those tabs name groups as Dyntaxa does, like the closure tables. Family, scope and the
  year range do not apply, and each section says so.
- **Overview card** “How the gaps have filled”, at the end of the Overview: new combinations (with those gone),
  species new to the data (with the red-listed ones) and cells with their first records,
  at 10 km, with its own dates; its links open each section with the same dates.
- **Data & sources: “How the numbers in ‘See how the gaps have filled’ are counted”**,
  the tab's expander moved to one place, with every pair compared, the Dyntaxa release of
  the dates, the names not in Dyntaxa per date and the missing datasets. Each section and
  the card carry one line on the pair and a link there.
- `tools/test_gaps_filled_tab.R` tests the card and the five sections (the taxonomy
  filters, the coverage area, the links); `BUNDLE=<shiny_data.rds>` runs it on a shipped
  bundle instead of the CSVs of script 14.
- **Card titles** on every tab are a little bigger (1.28 → 1.4 rem), for clearer headers.
- `.github/scripts/check_app_tabs.py` opens each section and checks the tab again; its last
  line counts the sections too (“11 tabs opened, 5 sections opened, 0 problems”). Outputs in
  a closed section do not count: the browser may lay them out, but Shiny draws them only
  once the section is open.

### Added

- **The snapshot of 1 October 2026 as a time point** (`snapshot`, keyed in the Catalogue of
  Life). Pairs are compared within one regime only: 2021 → 2024, 2021 → 2026-10-01 and
  2024 → 2026-10-01. The snapshot and the cube of the same moment are compared once, as the
  bridge (`scripts/15_bridge.R`).
- **Source types:** `configs/dataset_types_SE.csv` types every dataset of every time point
  as platform, monitoring, collection or other (1,362 datasets; the large ones by hand, the
  rest by their main record type).
- **Script 14:** losses by dataset (which datasets the lost pairs rested on), and per class
  × order tables of cells and periods for the tab's filter.
- **Gaps filled, rebuilt on the review** (in sections since 17 December, see above): tiles for pairs gained and lost, species newly
  recorded and cells filled, plus a row for cells against the low-data bar (rose above,
  fell below, stayed under); a map of the change in species or of the bar; the age of the
  records behind the gain, by period and source type; gains and losses of every class ×
  order in one sortable table; threatened species in new cells; the datasets the gain and
  the losses rest on, with titles. A class → order filter works on the tiles, the map, the
  periods and the species tables. The banner names a pair whose ends use different GBIF
  taxonomies, and `parameters.closure.timepoint_notes` names the datasets a time point
  lacks (four NRM collection datasets in the snapshot of 1 October 2026).
- `tools/preview_gaps_filled.R` shows Gaps filled on the shipped bundle plus the tables of
  script 14, without a data release.
- **Test image for the test server** (`.github/workflows/publish-test-image.yml`): a push to
  the branch `test-server` builds `ghcr.io/gbif-sweden/gap-finder:test` and
  `:test-<commit>`. It never moves `latest` and does not touch `CITATION.cff`.
- **Pairs across GBIF's switch of taxonomy** (2021 → 2026-10-01, 2024 → 2026-10-01): script 14
  counts the earlier end through GBIF's mapping of its former backbone to the Catalogue of
  Life (`parameters.closure.col_mapping_file`, COL 26.5 XR, downloaded once into
  `data/shared/gbif_col_mapping/`). Each former key reaches Dyntaxa through its COL taxon,
  else through its species name, else through its own match. Hybrids are left out at both
  ends of such a pair. For 2024 → 2026-10-01 at 10 km this brings the species new to the data
  from 9,771 to 7,583 and the threatened ones from 274 to 176. The summary records the names
  translated, those that move to another taxon and the hybrids left out; the tab states them.

### Changed

- **Periods replace "fieldwork / digitisation":** gained pairs by the year of their
  earliest record (from the earlier time point's year on, the ten years before, 1950 to
  then, before 1950, no year), within each source type.
- **The low-data bar** counts a cell with no records as under the bar: a cell that fills
  with few records stays under it, one that empties falls below it.
- The volatility flag is gone; every group shows its loss % instead.
- `tools/test_gaps_filled_tab.R` runs the code inside every plot and table (its stubs
  returned the code unrun before) and checks the numbers against the tables.
- **The Dyntaxa release of the compared dates:** script 11 reads it from each time point's
  `reference_version.yml` (`closure_reference_releases()`), and the note under the numbers
  names it, with the release the other tabs use when that one is newer.
- **Gaps filled in plain words:** every number says what it counts, with the dates of the pair
  ("new species–cell combinations", "species new to the data", "cells with their first
  records", recording depth against a bar of N records). Dates read "1 January 2024". The
  manual's section follows the same wording.

## Unreleased — Image: renv pinned, APT snapshot, shinyWidgets dropped

### Changed

- **Docker:** the image installs renv at the version `renv.lock` records (from Posit's
  package manager, current or archived) instead of the newest renv, so a rebuild of the
  same lockfile runs the same renv. `APT_SNAPSHOT` 20261116T000000Z.
- **shinyWidgets dropped:** the app has used none of its functions since v1.1.2 (native
  radio groups). Removed from `app.R`, `R/packages.R` and `renv.lock`.

Both change the dependency image; *Build deps image* builds the new one on `main`.

## Unreleased — Species on shared keys

### Added

- **Species on shared keys** — some species count as in GBIF only through a GBIF key that
  GBIF's taxonomy (Catalogue of Life) gives to them together with another taxon, so the
  records of that key count for both. The Taxonomic and Species of Concern tabs state how
  many there are and offer the list as CSV, with the GBIF name of each key and the taxa that
  share it; the Threatened coverage line says how many of the threatened species in GBIF
  count only that way; the Invasive and Sensitive tables mark them "In GBIF (shared key)".
  The figures do not change. The notes appear with the next data release; with the current
  bundle the app looks as before.

### Changed

- **`shared_key` in `taxonomic_match_summary.csv` (09b)** — set in one place for every taxon
  that the COL crosswalk or its own subspecies make present: TRUE when another taxon holds
  one of its cube keys as well (the taxon 09a matched the key to, or another taxon present
  through the same key). The taxon's own subspecies, varieties and forms do not count, so a
  species present only through them is FALSE now. The new column `shared_with` names the
  other taxa. Takes effect with the next data release.

## Unreleased — Weekly status

### Added

- **Weekly status** (`.github/workflows/weekly-status.yml`, Tuesdays, by hand, and on a
  pull request that changes the check): the network checks of the preflight, the
  georeferenced records of the NRM bird and mammal collections on GBIF, the five
  checklists against `provenance/`, and the live app: its page, version and data date,
  and every tab in a headless browser. One annotation per check; the run turns red only
  when something is broken, after one more try 5 minutes later.
  `.github/scripts/weekly_status.R` runs the checks, also on a laptop.
- **Preflight, network checks only** — `PREFLIGHT_NETWORK_ONLY=1` (or `--network-only`)
  leaves out the local checks of `scripts/00_preflight.R`, for a machine without the data
  folder. The pipeline runs the preflight as before.

## Unreleased — Tier 4 without misapplied names; radio contrast

### Fixed

- **Tier 4 (09a) leaves out misapplied names.** A synonym that the Catalogue of Life marks
  MISAPPLIED was used for the taxon in error and stands for another one, so a cube key no
  longer matches the backbone taxon of that name. On the inputs of 13 November: 5 keys
  (10 records) lose a wrong match (*Potentilla arenosa* no longer counts for *P. nivea*),
  1 key (1 record) moves to another taxon, 3 keys keep their taxon on another tier; no
  taxon becomes missing. Takes effect with the next data release.
- **Radio groups (Spatial, Publishers):** the chosen button is white on dark green, 7.4:1
  against the buttons beside it (it was light grey, 1.25:1), so the choice does not rest on
  a faint shade (WCAG 1.4.11).

### Changed

- **ROADMAP:** current state (live since v1.0.0, the checks, the data) and the launch item
  marked done.

## 2026-11-16: v1.1.2 — Accessibility, app check and pipeline fixes

**Data: unchanged.** The app bundle is still the one released with v1.0.2 (GBIF cubes of
29 July 2026, Dyntaxa 2026-09-29). The pipeline changes below, taxon matching and the
empty-cube guards, change the figures with the next data release. Until then the app shows
the same numbers, and its notes on the taxa set aside appear once the bundle has that table.

### Accessibility: radio groups and coral text

#### Fixed

- **Radio groups drawn as buttons** — "Coverage area" on Spatial, "Bar axis scale" on
  Publishers and "Resolution" on Gaps filled are native radio groups with a label for each
  choice (`seg_radio()` in `app.R`, `.seg-radio` in `styles.css`). They look as before;
  screen readers announce a named radio group, and the arrow keys move the choice.
  shinyWidgets' `radioGroupButtons()` put each radio inside a button (axe `label` and
  `nested-interactive`).
- **Coral text** — the "… datasets from … publishers" headline on Data & sources and the
  "Clear" link of the taxonomic filter use the darker coral (`--coral-ink`, 6.2:1 on white)
  instead of `--coral` (3.1:1).

### Taxon matching: infraspecific taxa and Tier 4

Two matching problems made some gaps look bigger than they are and put some records under
the wrong species.

#### Changed

- **Gap denominator: species rank** — subspecies, varieties and forms no longer count in the
  taxonomic gap. The cube groups records by species key, so no cube key carries an
  infraspecific name and most of these taxa could never match (2,707 of 3,698 counted as
  missing in v1.0.2). 09b writes them to `taxonomic_infraspecific_taxa.csv`, with the same
  kingdom and order exclusions, and `docs/metrics.md` states how many are set aside.
  `parameters.taxonomic.gap_include_infraspecific: true` puts them back in the denominator.
- **Species that CoL ranks below species** — a species-rank taxon whose own name CoL files as
  a subspecies or variety of another species (*Dactylis polygama* as *D. glomerata* subsp.
  *lobata*) is set aside as well when it has no match of its own. Its records are counted
  under that other species' key, so a species-level cube cannot say whether it has any; on
  13 Nov 2026 GBIF held 1,324 Swedish records under that subspecies. The rows carry
  `set_aside_reason` `col_infraspecific`, CoL's name and the cube key of that species.
  `parameters.taxonomic.gap_include_col_infraspecific: true` counts them as missing.
- **App: taxa set aside** — the Taxonomic and Species of Concern tabs state how many
  subspecies, varieties and forms, and how many species that CoL ranks below species, are
  set aside (on Species of Concern: how many of them are red-listed or sensitive) and offer
  the list as CSV; Data & Sources lists the table too.
  With a bundle that has no such table, the app shows no note and keeps the About wording
  that fits that bundle.

#### Fixed

- **Tier 4 names** — a cube key is matched through its COL synonyms at species rank only,
  by canonical name. Until now an infraspecific synonym was cut to its first two words, so
  *Ricasolia amplissima* (CR, sensitive; *Lobaria amplissima* in Dyntaxa) matched *Cladonia
  uncialis* through "Cladonia uncialis var. bolacina". The synonym cache stores each
  synonym's canonical name, rank, authorship and status; entries without ranks are queried
  again on the next run (once, up to about an hour).
- **Tier 4 hits** — when the synonyms of a cube key lead to more than one backbone taxon, the
  match is marked `tier4_ambiguous` instead of silently taking the first.
- **Preflight** — the Tier 4 check also asserts that GBIF's synonyms carry `rank` and
  `canonicalName`.
- **Key before name** — where the Dyntaxa–COL crosswalk links a cube key to backbone taxa and
  the Tier 4 taxon is not one of them, the crosswalk taxon replaces it (`tier5_col`, match type
  `col_crosswalk_override`). 09a lists every replacement in `taxonomic_tier4_overrides.csv`.
  This changes the Tier 1–4 counts.
- **Crosswalk overlay records** — a taxon that 09b marks present through the crosswalk takes
  the record count of its cube keys instead of showing as present with 0 records.
  `shared_key` in `taxonomic_match_summary.csv` marks the rows whose key is matched to
  another taxon as well: those records count for both.
- **Hybrids without the sign** — Tier 3 matches a cube name such as *Symphytum uplandicum* to
  the backbone hybrid *Symphytum × uplandicum* (`match_type` `hybrid_sign`), where the name
  without the sign leads to one backbone taxon.
- **Epithet endings** — Tier 3 matches names that differ only in the ending of the epithet:
  -i/-ii (*Juncus gerardi*, *J. gerardii*), -us/-a/-um (*Rhagio scolopacea*, *R. scolopaceus*)
  and -is/-e (`match_type` `ending_variant`), where the stem leads to one backbone taxon.
- **Species through their subspecies** — a species-rank taxon without a match of its own is
  present when one of its own subspecies, varieties or forms is, and takes their records
  (`best_match_tier` `infraspecific`). *Papaver radicatum* (NT) was counted missing while
  its records sat under subsp. *radicatum*.
- **Crosswalk: nominate subspecies** — CoL files many species names under the nominate
  subspecies of another name (*Lycopodium annotinum* under *Spinulum annotinum* subsp.
  *annotinum*), whose key no species-level cube has. 09a1 links such a name to the cube key
  of the species (`via_nominate`). No new GBIF queries: the cached CoL name shows it.
  The validation report counts these names and the ones filed under another infraspecific
  taxon; `col_crosswalk_infraspecific.csv` lists the species-rank taxa among the latter.
- **One taxon per cube key** — where the crosswalk links a cube key to several backbone taxa
  by their own names, 09a takes a species-rank taxon first (before: the highest confidence,
  which could be a variety of that species).
- **Spatial coverage per taxon** — a taxon with a match of its own no longer takes the cells
  and records of the other cube keys the crosswalk links it to; only a taxon that the
  crosswalk overlay recovered uses those keys. Until now `taxonomic_spatial_coverage.csv`
  gave 1,304 taxa the records of other species as well (*Betula pendula* 188,693 instead of
  78,258), and 100 taxa, 7 of them threatened, were not flagged `poorly_sampled` although
  their own records are few (*Montanelia tominii*, CR: 2 records in 1 cell).
- **Priority counts** — "Taxa - Poorly sampled" in `priority_summary.csv` counts the
  threatened taxa that are poorly sampled. It used to count the whole priority list, the
  missing threatened taxa included.

### Image build: releases no longer need the Ubuntu package servers

In November 2026 snapshot.ubuntu.com and archive.ubuntu.com were unreliable for two days.
v1.1.0 got no image, and v1.1.1 was published a day late with its system libraries from the
live archive instead of the pinned snapshot (the library versions were the same).

#### Changed

- **Dependency image** — the system libraries and R packages are built by the new
  workflow *Build deps image* when the Dockerfile or `renv.lock` changes on `main`, and
  pushed as `ghcr.io/gbif-sweden/gap-finder:deps-<hash>`. The release workflow builds only
  the app stage on top of it (build argument `RUNTIME`) and stops with a clear message if
  that image is missing. A release needs GitHub only.
- **apt** — the snapshot URL is written into apt's sources, so the pinned build contacts
  snapshot.ubuntu.com only. With `APT::Snapshot` it also needed archive.ubuntu.com and
  security.ubuntu.com. The fallback to the live archive (v1.1.1) is removed: the system
  libraries always come from the snapshot, or the build fails and is run again later.
  `--build-arg APT_SNAPSHOT=` installs from the live archive by hand.
- **Workflows** — the GitHub layer-cache settings are removed from the release and PR
  builds; no build could read those caches.

#### Added

- **App check** — *Build deps image* has a second job, `app`. It builds the app image on the
  dependency image as a release does, starts it and checks it: the page answers, every tab
  opens in a headless browser without an error and without a plot, map or table that stays
  empty, and the container log has no R error (`.github/scripts/check_app_image.sh`,
  `check_app_tabs.py`). The workflow now also runs
  when `app.R`, `www/`, the data bundle or the country config change on `main`, and it can
  be run by hand on a branch. Until now no workflow started the app: a release could publish
  an image that built and did not run.

### Empty GBIF cube: status filter and guards

On 2026-11-10 both GBIF SQL cube downloads came back with 0 rows, and nothing stopped them.
GBIF had renamed the occurrence status of presence records from PRESENT to DETECTED, so the
cube's filter `occurrencestatus = 'PRESENT'` matched nothing.

#### Fixed

- **Cube SQL** — the presence filter is `occurrencestatus IN ('DETECTED', 'PRESENT')`.
  DETECTED is GBIF's current value; PRESENT is the value in data processed before the
  change. The copies of the query in the README and `docs/data_sources_NO.Rmd`, the
  Gaps filled note in the app, the 14 message and the 04b comments say the same.
- **01a** — a cube download with 0 rows stops the run: `raw_data` errors, so every target
  downstream of it is skipped. Neither the empty CSV nor its download key is written. The
  download keys are now merged into `provenance/cube_downloads_{CC}.yml`, so a retry after a
  partial failure keeps the key of the cube still in use.
- **04** — a cube CSV with 0 rows stops the conversion; the parquet of the last good cube
  stays.
- **02** — the grid is clipped with the cell codes of the cube in `raw/cubes/` or, when
  there is none, of the converted cube in `proc/cubes/`. With neither, 02 stops instead of
  keeping every EEA cell (571,200).
- **`_targets.R`** — `grids` (02) depends on `cube_parquet`, so 02 runs after 01a and 04,
  and again after every cube refresh. Until now it could run before the downloads and keep
  a grid clipped to an older cube.

## 2026-11-11: v1.1.1 — Image build when snapshot.ubuntu.com is down

v1.1.0 was tagged, but its image could not be built while snapshot.ubuntu.com was down.
v1.1.1 is v1.1.0 plus the fix below.

**Data: unchanged.** The app bundle is the one released with v1.0.2 (GBIF cubes of 29 July
2026, Dyntaxa 2026-09-29).

### Fixed

- **Docker image build:** when the Ubuntu snapshot server (snapshot.ubuntu.com) still fails
  after one retry, the build installs the system libraries from the live Ubuntu archive
  instead of stopping, and prints a warning. `/etc/gap-finder-apt-source` in the image
  records the source: `snapshot <date>` or `live archive <time>`. On 26.04 the live archive
  differs from the snapshot only by stable and security updates.

## 2026-11-11: v1.1.0 — R 4.6.2 and a package refresh

No change to the analysis or the app's behaviour is intended; this release moves the
platform underneath them.

**Data: unchanged.** The app bundle is the one released with v1.0.2 (GBIF cubes of 29 July
2026, Dyntaxa 2026-09-29), so every figure stays the same.

### Changed

- **R 4.6.2** replaces R 4.5.2, locally (`renv.lock`) and in the Docker image. The 4.5 series
  is frozen; 4.6.2 is the current release.
- **Base image `rocker/r-ver:4.6.2`**, pinned by digest. It moves the image from Ubuntu 24.04
  (noble) to **26.04 (resolute)**, so the system libraries under `sf` and `terra` move too:
  GDAL 3.8.4 → 3.12.2, GEOS 3.12.1 → 3.14.1, PROJ 9.4.0 → 9.7.1. The runtime package names
  follow 26.04 (`libxml2-16` and the `t64` libraries). `APT_SNAPSHOT` 20261109T000000Z.
- **`renv.lock` re-resolved** for R 4.6.2: 70 of the 144 packages change version, to the
  current CRAN release or, for R's recommended packages, to the version R 4.6.2 ships with.
  Among them: arrow 26.0.1, curl 8.1.0, leaflet.providers 3.0.0, sf 1.1-3, terra 1.9-50,
  dplyr 1.2.1, shiny 1.14.0 and png 0.1-9. `rdtools` is new (roxygen2 needs it) and `MASS`
  drops out (nothing needs it any more).
- **fs 2.x** builds against the system libuv: `libuv1-dev` in the builder stage, `libuv1t64`
  at runtime.

### Added

- **Runtime library check:** the image build fails if a compiled package cannot find a
  shared library in the runtime stage (`ldd` over the site library). The runtime libraries
  are now a named stage, `runtime`, that ends before the app and its LFS bundle, and
  **Build Image (PR)** builds up to it, so a pull request checks the runtime libraries as
  well as `renv::restore()`.
- **apt retries:** the image build retries each apt download up to 8 times, up to 60 s
  apart, and runs a failed `apt-get update` again (up to 3 tries), so a short outage of
  the Ubuntu snapshot server (snapshot.ubuntu.com) no longer fails the build.

### Fixed

- **09c** — the "all" scope uses the cube itself instead of a full copy. Same outputs, less
  memory: copying the full 10 km cube (about 50 million rows) crashed the targets worker
  during the R 4.6.2 validation run.

## 2026-10-15: v1.0.2 — Citation and attribution

### Changed

- **Attribution** — the Gap Finder is credited as a collaborative GBIF Sweden project.
  `LICENSE.md` names GBIF Sweden, Swedish Museum of Natural History (NRM) as the copyright
  holder, and the data-source documents name GBIF Sweden as maintainer. The README says so in
  its introduction, adds the repository to the full citation, and asks anyone who mentions,
  reuses or adapts the Gap Finder to credit GBIF Sweden, link the repository, keep the
  copyright notice and name all authors.
- **Citation** — Veronika A. Johansson's middle initial in `CITATION.cff`, the README, the
  Overview citation card, the user manual and the summary report.

## 2026-10-15: v1.0.1 — Version number only

No changes beyond the version number and the summary report re-rendered with it. The
citation and attribution changes meant for this release are in v1.0.2.

## 2026-10-08: v1.0.0 — Launch at gbif.se/gap-finder

First official release. The app moves from <https://test.gbif.se/gap-finder/> to
<https://gbif.se/gap-finder/>.

**Data: unchanged since v0.8.0.** The app bundle is built from the GBIF occurrence cubes of
29 July 2026 (downloads `0017309-260721160103020` and `0017385-260721160103020`, recorded in
`provenance/cube_downloads_SE.yml`), so every figure matches v0.8.0. Newer cubes come in a
later release, after they have been compared with July dataset by dataset (see ROADMAP).

### Added

- **Contact and accessibility links** — a footer on every tab gives the app version, the
  GBIF Sweden contact address (gbif@nrm.se), the GBIF Sweden accessibility statement and the
  source code.
- **Citation** — four authors with ORCIDs (`CITATION.cff`, README "How to cite", the
  Overview citation card, the user manual); the app is cited at gbif.se/gap-finder, the
  repository as source code.
- **Summary report** — `analysis/gap_finder_report.Rmd` renders one page that follows the app's
  tabs, with each tab's main figure at the default settings and the same numbers as the app.
  It is served at `gap_finder_report.html` and linked from the Overview citation card. It
  replaces the eight per-topic reports (`analysis/01_overview.Rmd` … `08_record_types.Rmd`),
  which had drifted from the app; the `_targets.R` target is now `report`. The report header
  takes the data date from the bundle, like the app.
- **Self-hosted fonts** (`www/fonts/`, SIL Open Font License) replace Google Fonts, so the app
  loads nothing from third-party font servers. The Docker image copies all of `www/`.

### Changed

- **Accessibility (WCAG 2.1 AA)** — the page declares its language; every filter and toggle
  has a name that screen readers announce; decorative icons are hidden from assistive
  technology; text colours reach 4.5:1 contrast (`--*-ink` shades); links in text are
  underlined; table scroll areas can be scrolled with the keyboard. An automated axe-core
  check of every tab reports no issues (the maps were not part of the check).
- **Docker:** Ubuntu archive snapshot `APT_SNAPSHOT` 20261006T000000Z.
- **Docs:** production URL in README, `CITATION.cff` and the user manual;
  `docs/data_sources_SE.Rmd` describes the 17-column cube and its automated download and
  provenance; README "Taxonomy Architecture" lists the four scopes 09c produces.

### Fixed

- **Temporal tab** — the phylum, class and order filters now narrow the series (before, only
  kingdom and family did); the series follows the Record type selector; a selection with no
  records says so.
- **Taxonomic tab** — the species-scope note points to the Scope filter on the Species of
  Concern tab.
- **09a1** — an HTTP error from the GBIF name matcher (rate limit, outage) is no longer cached
  as "no match"; the name is retried on the next run.

## 2026-09-30: v0.8.0 — Time points, Gaps filled (hidden), Sea-only coverage

### Added

- **Historical time points** — GBIF snapshot deliveries (2021-01-01, 2024-01-01) become
  cube-schema parquet (`scripts/04b_build_historical_cubes.R`, `R/historic_io.R`,
  `R/eea_grid.R`); a time point is a directory (`GAP_FINDER_TIMEPOINT`), run with
  `run_timepoint.R`.
- **Gap closure** between time points (`scripts/14_gap_closure.R`, `R/closure.R`, tests in
  `tools/`), with the taxonomic loss rate as a churn indicator and lost taxa named. The
  closure tables ship in the app bundle; the **Gaps filled** tab stays hidden unless
  `GAP_FINDER_SHOW_GAPS_FILLED=true`.
- **Spatial tab:** "Sea only" in the Coverage area toggle (land / sea / outside, from national
  land + EEZ) and an order filter.
- **Concern tab:** family filter (class → order → family).

### Changed

- **Palette rule** — categorical charts keep Paul Tol; map counts and recency use sequential
  viridis; RdYlBu only for diverging values.
- **Threatened categories** defined once in config (`threatened_categories`); the crosswalk
  regression baseline lives in config (`crosswalk_baseline`).
- **Publisher dependency map** follows the publisher-category filter.
- Dyntaxa refreshed (release 2026-09-29).
- **Docker:** apt packages installed from a dated Ubuntu archive snapshot (`APT_SNAPSHOT`);
  Dependabot keeps the base image on R 4.5.x; pull requests build the image.

### Fixed

- **Establishment means** — reintroduced natives count as native; any unmapped value shows
  as "Other" instead of dropping out of the Overview chart.

## 2026-09-08: v0.7.0 — Upstream freshness

- **01a re-downloads a checklist** when GBIF reports a newer publication than the local copy
  (`parameters.download.auto_refresh`).
- Dyntaxa refreshed (release 2026-08-28); all outputs rebuilt.
- `CITATION.cff` uses cff-version 1.2.0.

## 2026-09-08: v0.6.0 — External-dependency guards

- **Preflight** (`scripts/00_preflight.R`) checks every external dependency and gates
  `tar_make()`.
- **Upstream provenance** — `provenance/upstream_versions_{CC}.yml` records the resolved
  release of every source, so upstream drift shows up in `git diff`.
- **One version source** — the git tag; `tools/stamp_version.R` derives every other surface.
  The analysis reports locate the per-country bundle (`R/report_helpers.R`).
- **Cache policy** — failed lookups are never cached; caches have an age limit and
  `force_refresh`.
- **Red list** — the category vocabulary is checked on ingest; one definition of the
  threatened set.
- Checklist archive URLs resolved from the GBIF registry; Dyntaxa key read from the
  environment; GADM version and resolution in config.
- **CI:** Dependabot; actions on current majors; Docker base image pinned by digest.
- `targets` tracks every script as a file dependency.

## 2026-09-07: v0.5.1 — Basemap

- All maps go through `add_basemap()`. Default `Esri.WorldGrayCanvas` (CARTO raster tiles
  require an API key); override with `GAP_FINDER_BASEMAP`.

## 2026-07-30: v0.5.0 — b-cubed cubes, Catalogue of Life backbone, marine cells

### Added

- **Cube stack** — one canonical SQL spec (`sql/gbif_occurrence_cube.sql`), downloads
  automated via `rgbif::occ_download_sql()`, b-cubed superset schema (17 columns); download
  keys auto-written to `provenance/cube_downloads_{CC}.yml`.
- **Catalogue of Life backbone** — character `specieskey`, COL-aware Tier 4, COL pinned in
  the cube SQL (`classificationdetails`), COL in the data-source provenance; the
  Dyntaxa↔COL crosswalk (`09a1`) adds Tier 5; `05` warns on legacy integer keys.
- **Marine (EEZ) cells** in the grid (config-gated, on for SE) with a Land only / Land + sea
  toggle.
- **App:** Overview key-findings strip; Swedish vernacular names; citation, version and
  contact block; publisher calls to action; per-basis last-12-month figures; Wikipedia
  links on Concern tables; CSV downloads for tables and maps; EAA accessibility (glossary
  tooltips, heading structure, methods panel, colour-blind-safe palettes);
  `docs/user_manual.md`.
- `docs/metrics.md` current figures refresh from the outputs (`scripts/13_metrics_snapshot.R`);
  `CITATION.cff` version and date sync from the pushed tag.

### Changed

- **Per-country app bundle** (`data/{CC}/shiny_data.rds`), selected by `GBIF_GAP_COUNTRY`.
- Script 11 is a pure loader (computation moved to 10); 09b reads 09a's classified backbone;
  02 caches cell-code lists; 07 caches the country boundary.
- The temporal tab defaults to the last complete year.

### Fixed

- **Headline numbers** — threatened reference counts species, not categories; "cells active
  last year" counts distinct cells; per-cell totals exclude the synthetic "all" basis; "All
  GBIF" covers every kingdom; staleness is measured from the cube snapshot date; the 50 km
  grid is clipped centroid-in-country; "poorly sampled" = bottom 10 % of occurrences or
  < 3 cells.
- **Checklist matching** — exact red-list / sensitive matching; invasive flags restricted to
  species-rank, non-hybrid taxa.
- `scripts/12_reconcile.R` runs in `tar_make()` as the `reconciliation` target.
- 06b clears its per-taxon output folders, so no orphaned species files are read.
- Hardening: the 09a → 06b dependency is declared, 04 fails loudly without parquet output,
  and the cube SQL is a tracked dependency.

## 2026-06-22 – 2026-06-24: v0.4.0 – v0.4.3 — UX, accessibility, provenance

- Overview: always-visible plain-language intro and persona routing; tabs reordered.
- Readable map legends and popups; colour-blind-safe chart palette; AA contrast; larger type.
- Cube SQL trimmed to 14 columns (`year_published` dropped).
- GRIIS invasives at species level (`isInvasive` filter).
- DOIs resolved from GBIF keys (`01b`); redesigned Data & Sources tab; `CITATION.cff`.
- CI fetches the LFS bundle and fails fast on a pointer stub (v0.4.1, v0.4.2).
- Framing and data-alignment fixes (v0.4.3).

## 2026-06-18: Rename — gbifgaps → gbif_gap_finder, Explorer App Removed

### Renamed

- **Project** — `gbifgaps` → `gbif_gap_finder` (display name "GBIF Gap Finder")
  across README, configs, `_targets.R`, `run.R`, and the changelog title.
- **Shiny app** — `shiny_app/gap_app/` → `shiny_app/gap_finder/`;
  `Dockerfile.gap_app` → `Dockerfile.gap_finder`; published GHCR image
  `gap-app` → `gap-finder`. (publish-shiny-images.yml)
- **App-prep script** — `scripts/11_prepare_gap_app_data.R` →
  `scripts/11_prepare_gap_finder_data.R`.
- **Pipeline identifiers** — target `gap_app_data` → `gap_finder_data`;
  summary field `gap_app_ready` → `gap_finder_ready`. (_targets.R)
- **Helper functions** — `launch_gap_app()` → `launch_gap_finder()`;
  `run_gap_app_prep()` → `run_gap_finder_prep()`. (run.R)
- **Environment variable** — `GBIFGAPS_COUNTRY` → `GBIF_GAP_COUNTRY`, read in
  `globals.R` and set in all configs, README, and the data-sources template.
- **Display text** — product references ("Data Gap Analysis", "Gap Analysis
  app") → "GBIF Gap Finder" / "Gap Finder app", including the app's dashboard
  header (app.R). The scientific term *gap analysis* (spatial/temporal/
  taxonomic) is retained throughout.

### Removed

- **Biodiversity Explorer app** — `shiny_app/gbif_explorer/` and its data-prep
  script `scripts/12_prepare_explorer_app_data.R`, the `explorer_app_data`
  target, the `launch_explorer_app()` / `run_explorer_app_prep()` helpers, and
  all README/ROADMAP references. The project now ships a single dashboard.
  (Note: the in-app "Data Explorer" *tab* in app.R is unrelated and retained.)

### Bug Fixes

- **CRITICAL: Script 11 still wrote to the old app folder** — after the
  `gap_app` → `gap_finder` rename, `11_prepare_gap_finder_data.R` still set its
  output to `shiny_app/gap_app/data/`, while the `gap_finder_data` target,
  `run.R`, and CI expected `shiny_app/gap_finder/data/`. The target's
  `stopifnot(file.exists(...))` would fail and `tar_make()` would error at
  app-prep. Output path corrected. (Script 11)

- **MINOR: Stale old-name references in strings/comments** — script 11's header
  comment and `created_by` metadata, and `app.R`'s data-not-found error
  message, still named `11_prepare_gap_app_data.R`; updated to
  `11_prepare_gap_finder_data.R`.

### Migration Notes

- Set `GBIF_GAP_COUNTRY` (the old `GBIFGAPS_COUNTRY` is no longer read).
- On disk: rename the app folder and Dockerfile; delete
  `shiny_app/gbif_explorer/` and `scripts/12_prepare_explorer_app_data.R`.
- Re-publishing produces a new image (`…/gap-finder`) and, if deployed, a new
  app URL — retire the old `gap-app` image/URL.
- The `gap_finder_data` rename invalidates that target's cache; `tar_make()`
  rebuilds it and its downstream once.
- Earlier entries below intentionally keep the original `gap_app` /
  `11_prepare_gap_app_data.R` names, which were correct at those releases.

## 2026-04-17: Pipeline Housekeeping — Redundancy Cleanup & Bug Fixes

### Bug Fixes

- **CRITICAL: `is_accepted` silently dropped taxa with NA `acceptedNameUsageID`**
  — In 09a and 09b, `is_accepted := (taxonID == acceptedNameUsageID)` evaluates
  to `NA` when `acceptedNameUsageID` is empty/NA (common in many DwC-A checklists
  for accepted taxa). These taxa vanished from *both* the accepted and synonym
  pools, silently reducing the matching universe. Fixed with new
  `classify_accepted()` in globals.R that uses `taxonomicStatus` as the primary
  signal and falls back to the ID comparison, treating NA/empty
  `acceptedNameUsageID` as accepted. (Scripts 09a, 09b)

- **SIGNIFICANT: Threat status resolution lost data via column-level selection**
  — In 09b, `tax_accepted[, threatStatus := get(primary_threat)]` picked the
  first non-null *column name*, not the first non-NA *value per row*. A taxon
  with `threatStatus_redlist = NA` but `threatStatus_backbone = "VU"` would
  lose the "VU". Fixed with new `resolve_threat_status()` using
  `data.table::fcoalesce()` to pick the first non-NA value across columns
  per row. (Scripts 09b, 09c)

- **MINOR: Yearmonth construction had no NA guard in 06a** — `year * 100L +
  as.integer(month)` produces garbage when year or month is NA. The consolidated
  `read_cube()` in globals.R now uses `fifelse(!is.na(year) & !is.na(month), ...)`
  consistently across all cube-reading scripts.

- **MINOR: Script 11 `add_yearmonth_cols()` wastefully overwrote year/month**
  — 09c already adds year and month columns to time summaries. Fixed to skip
  if both columns already exist.

### Redundancy Cleanup

- **Consolidated cube reader** — Four variants of "read parquet cube into
  data.table" (`read_cube` in 06a, `read_cube_cols` in 08, `load_cube_scoped`
  in 09c, `read_cube_sample` in 05) unified into a single `read_cube()` in
  globals.R with parameters for column selection, grid labeling, and taxonomy
  recoding. Script 09c's `load_cube_scoped` is now a thin wrapper.

- **Consolidated file readers** — New `read_derived_summary()` and `safe_read()`
  in globals.R replace duplicated `read_cell_summary()` (07),
  `read_time_summary()` (08), `safe_read_gap()` / `safe_read_derived()` (10),
  and `safe_read()` (11). Scripts 07 and 08 use thin wrappers.

- **Single `%||%` definition** — Removed six redundant definitions
  (01, 04, 06a, 09a, 09c, 11); one definition in globals.R.

- **Single `clean_for_filename()`** — Moved from 06b to globals.R.

- **Package loading centralised** — `00_setup.R` now calls `load_packages()`
  from packages.R. Individual scripts stripped of redundant `library()` calls
  (~70 removed), keeping only script-specific extras (arrow, httr, httr2,
  rgbif, geodata).

- **`packages.R` restructured** — Split into `required_packages` (pipeline),
  `optional_packages` (enhancing), `app_packages` (Shiny/Rmd). Added `scales`
  to required (used in every script via `scales::comma()`). Moved ggplot2,
  viridis, knitr, gt, DT, shinyWidgets, rmarkdown, forcats to app_packages.
  Moved `arrow` to optional. `load_packages()` is no longer dead code.

- **Directory creation centralised** — `ensure_dirs()` now called from
  `00_setup.R` (added `p_logs`, `p_cubes` to the directory list). Removed
  ~15 scattered `dir.create()` calls from individual scripts. Only dynamic
  per-taxon directories (06b) and the shiny output directory (11) retain
  their own `dir.create()`.

- **Stale `exists()` guards removed** — `raw_invasives_dir` and
  `raw_sensitive_dir` fallback guards in 01, 03, and run.R removed since
  globals.R always defines them.

### Files Modified
- `R/globals.R` — added `read_cube()`, `read_derived_summary()`, `safe_read()`,
  `clean_for_filename()`, `classify_accepted()`, `resolve_threat_status()`,
  `%||%`; added `p_logs` and `p_cubes` to `ensure_dirs()`
- `R/packages.R` — restructured package lists, `load_packages()` now includes
  `scales`
- `scripts/00_setup.R` — calls `load_packages()` and `ensure_dirs()`
- `scripts/01–11` — stripped redundant library calls, removed duplicate helper
  functions, applied bug fixes
- `_targets.R` — synced `tar_option_set(packages)` with restructured packages.R
- `run.R` — removed stale `exists()` guards in `status()`

### Net Effect
- globals.R grew +197 lines (new shared utilities)
- Individual scripts collectively shrank -267 lines
- Total: -70 lines, significantly reduced maintenance surface
- No changes to pipeline outputs or data schemas

---

## 2026-04-16: Scope Summaries & Recent-Period Layer (09c refactor)

### Architectural Change
Consolidated all scope-filtered and recent-period computations into a new
script **09c_scope_summaries.R**. This is a cleanup of the previous dual-scope
approach in 06a and the section 5d cube work in 11, both of which duplicated
taxonomy plumbing and spread the recent-period cutoff logic across multiple
files. After this refactor:

- **06a/06b** are taxonomy-agnostic — pure cube aggregations, no more
  `taxa_reference_current.rds` loading, no `tag_cube_taxonomy()`,
  no `write_dual_scope()`.
- **09a** still produces the 4-tier reconciliation with `in_dyntaxa`,
  `is_invasive`, `is_sensitive` flags. Tier 4 API now runs in batches
  (outer `while` loop) rather than a single-shot cap — cache persists at
  the end of every batch. Default `api_max_batches = Inf` (runs to
  completion); set to a finite value for partial runs.
- **09c (NEW)** — sibling of 09b, depends on 09a. For each of five scopes
  (`all`, `dyntaxa`, `threatened`, `invasive`, `sensitive`) and each grid
  resolution, produces: cell/time/cell-time/order-time/family-time/
  published-time/order-published-time/family-published-time summaries,
  plus the recent-period layer (cell_recency, basis_recent,
  spatial_gaps zero-filled, cell_last_year). Also writes
  `tax_cell_recency` (kingdom × class × cell, not scope-filtered),
  `recent_cutoff.rds` (pipeline constant), and `species_scope_summary.csv`
  (per-specieskey flag lookup for app runtime filtering).
- **11** — pure loader, down from 1700 → ~940 lines. No cube loading,
  no heavy computation. Loads pre-computed scope summaries under
  `<scope>_<summary_type>` names and provides backward-compat aliases
  (e.g. `time_summary_10km` → `all_time_summary`). Troudet bias now uses
  the order-level and class-level published splits from 09c
  (previously `pub_last_year`/`pub_prior` were computed per-row inline
  from the cube).

### New Features
- **Five-scope summaries** replacing the old dual-scope (full + dyntaxa)
  system. `threatened`, `invasive`, `sensitive` scopes are now first-class
  and pre-computed, enabling the new Species of Concern tab without runtime
  filtering.
- **Recent-period cutoff as pipeline constant** — derived once by 09c from
  the cube's max yearmonth, saved to `data/{CC}/proc/recent_cutoff.rds`.
  Script 11 and any downstream consumer reads this file rather than
  recomputing.
- **Order-level and family-level published-time summaries** — enable
  Troudet bias "published" toggle at class/order granularity. Previously
  `pub_last_year` / `pub_prior` were NA in the class/order bias tables.
- **Batched Tier 4 API queries in 09a** — `api_max_batches` config knob;
  cache persists between batches.

### Outputs Added (per scope × per grid, in `data/{CC}/proc/derived/`)
- `cell_summary_<scope>_<grid>.csv`
- `time_summary_<scope>_<grid>.csv`
- `cell_time_summary_<scope>_<grid>.csv`
- `order_cell_summary_<scope>_<grid>.csv`
- `order_time_summary_<scope>_<grid>.csv`
- `family_time_summary_<scope>_<grid>.csv`
- `published_time_summary_<scope>_<grid>.csv`
- `order_published_time_summary_<scope>_<grid>.csv`
- `family_published_time_summary_<scope>_<grid>.csv`
- `cell_recency_<scope>_<grid>.csv`
- `basis_recent_<scope>_<grid>.csv`
- `spatial_gaps_<scope>_<grid>.csv` (zero-filled against grid)
- `cell_last_year_<scope>_<grid>.csv`

Plus (not scope-filtered):
- `tax_cell_recency_<grid>.csv` (kingdom × class × cell)
- `species_scope_summary.csv`
- `recent_cutoff.rds`

### Outputs Removed
- `cell_summary_dyntaxa_10km.csv`, `time_summary_dyntaxa_10km.csv` etc. —
  replaced by the scope-suffix variants from 09c (the `_dyntaxa` scope).

### Files Modified
- `scripts/06a_make_core_summaries.R` — removed taxonomy lookup,
  `tag_cube_taxonomy()`, `write_dual_scope()`. Back to pure aggregation.
- `scripts/06b_make_species_summaries.R` — same treatment.
- `scripts/09a_reconcile_taxonomy.R` — batched Tier 4 loop (+41 lines).
- `scripts/09c_scope_summaries.R` — NEW (705 lines).
- `scripts/11_prepare_gap_app_data.R` — rewritten as loader (~940 lines).
- `_targets.R` — `scope_summaries` target added (sibling of
  `taxonomic_gaps`); `gap_app_data` now depends on both.
- `run.R` — `run_phase_4()` includes `scope_summaries`.
- `README.md` — Quick Start, Pipeline Phases, Taxonomy Architecture.
- `ROADMAP.Rmd`, `derived_summaries_overview.Rmd`, `metrics.md` — updated
  to reflect new architecture.

### Pipeline Re-run Order
Full re-run from 09a is required (09a output unchanged in schema, but
06a/06b outputs changed due to removed dual-scope, and 09c is brand new).
Suggested: rerun 06a → 06b → 09a → (09b, 09c) → 10 → 11.

### Known Limitation
`tax_by_order` / `tax_by_family` in the app are still derived from
match_summary (not scope-filtered per run). The scope toggles in the UI
map to the pre-computed per-scope summaries for cube-based metrics
(occurrences, cells, time) but not for taxonomic coverage ratios — the
latter only change when establishmentMeans is the scope. This matches
the pre-refactor behavior and is acceptable because taxonomic coverage
ratios are defined relative to the full backbone.

---

## 2026-04-15: Sensitive Species, Dual-Scope Summaries, New Cubes

### New Features
- **Sensitive species integration** — SLU Artdatabanken restricted access list (203 species) downloaded, ingested, and propagated as `is_sensitive` flag + `sensitivity_category` (5km/25km/50km) through the full pipeline (scripts 01 → 03 → 06a → 06b → 09a → 11 → app)
- **Dual-scope summaries** — script 06a now produces both full-GBIF and Dyntaxa-scoped variants of all core summaries (`cell_summary_10km.csv` + `cell_summary_dyntaxa_10km.csv`, etc.) via `write_dual_scope()`. Taxonomy lookup joined at cube level.
- **Primates exclusion** — `parameters.taxonomic.exclude_orders: ["Primates"]` in config. Applied in 06a/06b taxa lookup and in the app at load time.
- **Filter breadcrumb** — Taxonomic tab shows active filter path ("Animalia → Chordata → Aves") with a clear button.
- **Taxonomy flags on species summaries** — `in_dyntaxa`, `is_invasive`, `is_sensitive`, `establishmentMeans` carried through all species-level CSVs from 06b.

### Fixes
- **year_published MJD conversion** — GBIF SQL API returns Modified Julian Date, not integer year. Script 04 now converts via `as.Date(x, origin = "1858-11-17")`, controlled by `parameters.taxonomic.year_published_format: "mjd"` in config.
- **New GBIF cubes** downloaded with corrected `year_published` field (10km: `0020270-260409193756587`, 50km: `0020272-260409193756587`).

### Files Modified
- `R/globals.R` — added `raw_sensitive_dir`
- `scripts/00_setup.R` — added sensitive + invasives to path display
- `scripts/01_download_raw_data.R` — section 3c for sensitive species download
- `scripts/03_ingest_taxonomy.R` — section 3.3d for sensitive species ingestion; `taxonRemarks` fallback for sensitivity category
- `scripts/04_convert_cubes_parquet.R` — MJD→year conversion for `year_published`/`month_published`
- `scripts/06a_make_core_summaries.R` — taxonomy lookup loading, `tag_cube_taxonomy()`, `write_dual_scope()`, dual-scope output for all phases
- `scripts/06b_make_species_summaries.R` — taxonomy lookup, flag columns in `group_base`
- `scripts/09a_reconcile_taxonomy.R` — `is_sensitive` in `taxa_hier_cols` + safety net
- `scripts/11_prepare_gap_app_data.R` — `is_sensitive` + `establishmentMeans` in `species_scope_lookup`
- `shiny_app/gap_app/app.R` — Primates exclusion at load, filter breadcrumb UI + server
- `configs/config_SE.yml` — sensitive species config, cube DOIs, `exclude_orders`, `year_published_format`
- `configs/config_NO.yml` — sensitive species placeholder, `year_published_format`
- `configs/config_template.yml` — sensitive species template section
- `_targets.R`, `run.R`, `README.md`, `ROADMAP.Rmd`, `CHANGELOG.md`, `data_sources.Rmd`, `data_sources_template.Rmd`

### Pipeline Re-run Order
Full re-run from script 01 (or from 03 if only taxonomy changed).

---

# gbif_gap_finder — Taxonomy Restructuring & Feature Updates
## Changelog (Previous)

### Overview

This update implements four architectural changes and numerous feature additions:
1. **Invasive species integration** — Swedish Invasive Species Registry joined to the taxonomy backbone
2. **Dyntaxa/All GBIF toggle** — Global scope switch with `in_dyntaxa` flag propagated through all data
3. **Spatial tab taxonomic filtering** — Kingdom-level recency data for filtering out dominant groups (e.g., Aves)
4. **UI improvements** — About descriptions, heatmap scale toggle, chart fixes

---

### Files Modified

#### `R/globals.R`
- Added `raw_invasives_dir` path variable (defaults to `data/{CC}/raw/invasives`)
- Added `raw_invasives_dir` to `ensure_dirs()` function

#### `scripts/01_download_raw_data.R`
- **New section 3b**: Downloads the Swedish Invasive Species Registry DwC-A
  - Config keys: `invasives.enabled`, `invasives.dataset_key`, `invasives.export_url`, `invasives.doi`
  - Uses same `download_gbif_dataset()` helper as taxonomy and red list
- Updated summary metadata and validation checks to include invasives

#### `scripts/03_ingest_taxonomy.R`
- **New section 3.3b** (after red list enrichment): Reads invasive species checklist
  - Creates `is_invasive` boolean lookup by `scientificName`
  - Left-joins to `taxa_reference`, defaulting to `FALSE` when no match
- **New section 3.3c**: Adds `in_dyntaxa = TRUE` to all taxa in the backbone reference
  - All taxa in `taxa_reference_current.rds` get `in_dyntaxa = TRUE`
  - GBIF species not matched in script 09a get `in_dyntaxa = FALSE`
- Updated `core_columns` to include `is_invasive` and `in_dyntaxa`
- Both columns are preserved in final `taxa_reference_clean` output

#### `scripts/09a_reconcile_taxonomy.R`
- Updated `taxa_hier_cols` to include `is_invasive` and `in_dyntaxa` from accepted taxa
- After enrichment merge:
  - Sets `in_dyntaxa = FALSE` for unmatched species (`match_tier == "unmatched"`)
  - Sets `is_invasive = FALSE` for species without the flag
- Reports diagnostic counts for both flags at end of enrichment

#### `scripts/11_prepare_gap_app_data.R`
- **New**: Invasive species coverage summary (`shiny_data$tax_by_invasive`)
- **New**: Dyntaxa scope summary (`shiny_data$dyntaxa_scope`)
- **New section 5b**: Loads reconciliation table, creates `shiny_data$species_scope_lookup`
  - Lightweight lookup: specieskey → in_dyntaxa, is_invasive, kingdom, match_tier
  - Used by app's global Dyntaxa/All GBIF toggle
- **New section 5c**: Computes `shiny_data$kingdom_cell_recency` from parquet cube
  - Per-kingdom, per-cell: total_occ, max_year, max_yearmonth, staleness_months
  - Enables the spatial tab's "filter by kingdom" on the recency map
- **Fixed**: Published time summary data (`published_time_summary`)
  - Casts `year_published` / `month_published` to integer
  - Filters out NA, out-of-range (year < 1900 or > current+1, month < 1 or > 12)
  - Reports count of dropped rows
- Updated metadata flags: `has_invasive`, `has_dyntaxa_scope`, `has_kingdom_cell_recency`

#### `shiny_app/gap_app/app.R`

**Data extraction (top of file):**
- Added loading of `species_scope_lookup`, `tax_by_invasive`, `kingdom_cell_recency`
- Added derived variables: `has_dyntaxa_scope`, `has_kingdom_recency`, `spatial_kingdom_choices`

**Header UI:**
- Added global **Dyntaxa/All GBIF scope toggle** (`selectInput("dyntaxa_scope")`)
  - "Dyntaxa species (gap analysis)" — default, enables all gap metrics
  - "All GBIF Sweden (overview)" — shows all occurrences, disables gap metrics

**Server — new reactives:**
- `dyntaxa_mode()` — reactive boolean, TRUE when Dyntaxa scope is active
- `output$scope_info_banner` — warning banner shown on Taxonomic tab when in All GBIF mode

**Spatial tab:**
- Added expandable **About description** explaining coverage map, kingdom filter, recency interpretation
- Added **kingdom filter** (`selectInput("spatial_kingdom_filter")`) in display panel
- Updated `observe()` for map rendering:
  - When kingdom filter is active and `map_var == "stale"`, uses `kingdom_cell_recency` filtered to selected kingdom
  - Legend title shows selected kingdom name
  - Falls back to full `cell_recency` when no kingdom filter

**Temporal tab:**
- Added expandable **About description** explaining trend, heatmap, seasonal pattern
- Added **heatmap scale toggle** (`radioButtons("heatmap_scale")`) with three modes:
  - "Log scale" — `log10(occ + 1)`, default (existing behaviour)
  - "Linear" — raw occurrence counts
  - "Count labels" — linear scale with numeric annotations on each cell

**Basis of Record tab:**
- Added expandable **About description** explaining record types and their significance

**Taxonomic tab:**
- Added expandable **About description** explaining Dyntaxa reference, Troudet bias, scope filter
- Added `scope_info_banner` display for All GBIF mode

**Threatened tab:**
- Added expandable **About description** explaining Red List categories and missing species

**Publisher tab:**
- Added expandable **About description** explaining publisher dependency and mobilisation timeline
- **Fixed Published Over Time chart**:
  - Explicit `as.integer(year_published)` cast
  - Filters year range to `[2000, current_year+1]`
  - Handles empty data with placeholder message
  - Added `dtick = 1` for clean x-axis labels

**Priorities tab:**
- Added expandable **About description** explaining priority types and targeting

---

### Configuration Required

Add to `configs/config_SE.yml` (see `config_SE_additions.yml`):
```yaml
invasives:
  enabled: true
  dataset_key: "c1a61294-6195-4055-9b22-a2e48e5e16d7"
  export_url: "https://api.gbif.org/v1/dataset/c1a61294-6195-4055-9b22-a2e48e5e16d7/export"
  doi: "https://doi.org/10.15468/yxfse8"
  name: "Swedish Invasive Species Registry"
```

### Pipeline Re-run Order

After applying these changes, re-run scripts in this order:
1. `01_download_raw_data.R` — downloads invasive species DwC-A
2. `03_ingest_taxonomy.R` — rebuilds taxa_reference with is_invasive + in_dyntaxa
3. `09a_reconcile_taxonomy.R` — propagates flags to reconciliation table
4. `09b_taxonomic_gaps.R` — no changes needed, uses updated reconciliation
5. `11_prepare_gap_app_data.R` — builds shiny_data bundle with new datasets
6. Restart Shiny app

Scripts 02, 04–08, 10 do not need re-running unless underlying data has changed.

---

### Known Remaining Items (not implemented in this batch)

1. **Dyntaxa filter bug (Primates)**: Needs investigation of `establishmentMeans` / `occurrenceStatus` values for Primates in the Dyntaxa distribution table. May require an explicit exclusion list.

2. **Restricted species obfuscation**: Requires a data source for ArtDatabanken sensitivity classifications. Once available, add coordinate stripping/coarsening in the pipeline.

3. **Climate correlation (SMHI data)**: Deferred to v2. Requires new pipeline script to download and spatially join SMHI gridded temperature/precipitation data.

4. **Publisher type classification**: The GBIF Organization API returns institution metadata. A classification step (museums, universities, citizen science platforms, agencies) could be added to `06a` when resolving publisher names.

5. **BasisOfRecord "last 12 months" stats**: The data infrastructure exists (`overview_last_year`), but per-basis breakdowns need computation in script 11.

6. **Default kingdom view on Taxonomic tab**: The initial view should match GBIF's country page kingdom breakdown. Currently requires the user to select a kingdom manually.
