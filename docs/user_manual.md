# GBIF Gap Finder — User Manual

*A field guide to reading the dashboard and turning gaps into action. For Sweden.*

The Gap Finder is an interactive dashboard that shows **where Sweden's GBIF‑mediated
biodiversity data is thin** — geographically, over time, and across the tree of life — and
turns that into a prioritised, actionable picture. It is built for the people who can help
close those gaps: **data holders and collection managers** deciding what to digitise or
publish, and the biodiversity‑informatics community coordinating national coverage.

The deployed app lives at the GBIF Sweden site, <https://gbif.se/gap-finder/>. This manual
explains what each part means and how to read it honestly.

---

## Start here (the 60‑second version)

- **What it shows.** How much biodiversity occurrence data has been published to GBIF for
  Sweden, and — measured against the national species checklist (Dyntaxa) — where the
  holes are: empty map cells, out‑of‑date areas, under‑recorded species groups, and
  threatened / invasive species with no records at all.
- **The one caveat that matters most.** A *gap* means **missing GBIF records** — not that a
  species is absent, unstudied, or unmonitored. Recent or non‑digitised data may exist
  outside GBIF. Every number here describes the *data*, not nature.
- **If you hold data:** jump to *For data holders* below. In short — filter to your
  taxonomic group, look at the **Spatial** map and the **Priorities** tab to see where your
  records would matter most, then publish them to GBIF (via GBIF Sweden).
- **If you're prioritising work internally:** start on **Overview**, then **Priorities**.

---

## For data holders: using it to decide what to mobilise

You do not need to read every tab. This is the shortest path from "we have some data" to
"here's where it fills a national gap":

1. **Narrow to your world.** Use the taxonomic filters (Kingdom → Phylum → Class → Order →
   Family) and, where offered, the **scope** filter to focus on your group. Bird records
   dominate Swedish GBIF data, so if you work on anything else, filtering *out* Aves is
   what makes the real gaps visible.
2. **See the geographic holes for that group.** On the **Spatial** tab, filter down to your
   kingdom, class or order; grey and pale cells are places with no or few GBIF records for
   your selection — candidate areas where your observations or specimens would add coverage
   that currently doesn't exist.
3. **Check what's most urgent.** The **Priorities** tab ranks the gaps: never‑sampled and
   long‑stale cells, and the taxonomic groups furthest below their fair share of records.
4. **Look at species of concern.** On **Species of Concern**, "missing" threatened or
   invasive species have **zero** GBIF records — the highest‑value records you could
   possibly mobilise.
5. **Act.** If you hold relevant data, publishing it to GBIF (through GBIF Sweden / an IPT)
   is how it lands here. See *Contributing data* at the end.

A gap you can fill is an opportunity, not a criticism of anyone's dataset — most cells that
depend on a single publisher simply haven't had a second contributor yet.

---

## The tabs, one by one

The dashboard has nine tabs. Most tabs carry an **"About this tab"** expander and a short
plain‑language summary at the top; this section mirrors and extends those. How the gaps have
filled between dates is not a tab of its own: see the end of this section.

### Overview

The landing page. Headline totals (occurrences, species in GBIF, year range, number of
10 km cells) and four gap summaries — Spatial, Temporal, Taxonomic, Threatened — each with
a link straight to the detailed tab. A **"Last 12 months in review"** row highlights recent
activity (records *dated* in the last 12 months, by observation date), and the card **How
the gaps have filled** ends the page (see *Gaps filled* below). The **"Methods,
limitations & glossary"** expander here is the canonical reference for how every figure is
produced.

### Priorities

Turns what the other tabs found into a ranked to‑do list for the people who decide where
survey effort and mobilisation money go. It surfaces never‑sampled and **stale** cells (no
GBIF records newer than ~5 years — worth resurvey *after* checking whether recent data
exists outside GBIF), the most **under‑sampled orders and families** (largest gap between
known species and GBIF coverage), and infrastructure risks (single‑publisher cells). A
**"Next 12 months"** section projects realistic targets at ~1.5× the rate achieved in the
last 12 months. For a data holder, this is the shortlist of where a contribution moves the
national needle most.

### Spatial

How biodiversity observations are distributed across Sweden's **10 km EEA reference grid**.
Each cell is coloured by a metric you choose: total occurrences, data **recency**, species
richness, or observations in the last 12 months. Read it as: **grey cells have no data,
pale cells have few or old records, dark cells many or recent ones.** In the recency view the
palest cells have no GBIF records from the last 10 years, and light cells none from the last
5–10 years.

- **Coverage area:** *Land + sea*, *Land only* or *Sea only*. Land only shows Swedish land;
  Sea only shows Swedish waters (the EEZ plus archipelago and internal waters). A few cells
  along the Norwegian and Finnish borders and just beyond the EEZ lie outside Sweden; they
  appear only in Land + sea, because part of each cell holds Swedish records.
- **Taxonomic filter:** kingdom → class → order. It changes the Occurrences and Data recency
  maps (all record types). Species richness and the last‑12‑months view are not split by
  taxon.

Filtering to non‑Aves groups reveals sampling gaps that bird data otherwise hides. The
distribution histogram shows whether many cells hold only token data (1–10 records). Target
grey and pale cells for fieldwork or data mobilisation — but for stale cells, check
national/regional sources first before treating them as true survey gaps.

### Temporal

**When** the records were collected — the distribution of occurrences by **observation
(event) date, not GBIF publication date.** Switch between log scale (spotting patterns
across orders of magnitude) and linear (comparing absolute numbers), and filter by group.
The sharp rise in recent decades is largely citizen science (Artportalen / iNaturalist).
Two honest reading rules: dips and a falling recent tail mark periods with little digitised
data, and the **current year always looks low because it is still incomplete** — compare
trends using complete years only. For data holders, under‑covered periods are where
digitising historical collections pays off.

### Taxonomic

How much of the **national checklist** has GBIF records — by rank, kingdom, and group.
**This is the one family of tabs measured *relative to* Dyntaxa:** unlike Spatial,
Temporal, Record Types and Publishers (which show all GBIF records with no reference
filter), every completeness and gap figure here asks "of the species Dyntaxa lists, how
many have GBIF records, and how is effort distributed?" The **Troudet sampling‑bias** chart
(after Troudet et al., 2017) shows whether a group is over‑ or under‑represented relative to
its share of known species — 10% of known species but 1% of records means under‑sampled
(red); over‑represented groups show green. Toggle **GBIF‑style groups** (Birds, Mammals,
Insects, Vascular Plants, Fungi…) or standard **Kingdoms**, drill down through the
hierarchy, and exclude dominant groups (e.g. Aves) to see the rest. Completeness uses
species‑rank Dyntaxa taxa as the denominator, excluding microbial kingdoms (Bacteria,
Archaea, Viruses) and *Homo sapiens*; a species counts as "in GBIF" when at least one
occurrence resolves to it. Subspecies, varieties and forms are set aside, because the cube
counts their records under the species; so are species that GBIF's taxonomy (Catalogue of
Life) ranks as a subspecies or variety of another species. The tab says how many there are
and offers the list. Some species count as "in GBIF" only through a GBIF key that GBIF's
taxonomy gives to them together with another taxon: the records of that key count for
both, so such a species may have no records of its own. A note says how many there are and
offers the list, with the GBIF name of each key.

### Species of Concern

GBIF coverage of the species that most need it, across three sub‑tabs sharing one taxonomy
filter (kingdom → phylum → class → order → family). A species shown as **missing /
unmonitored has no GBIF records at all** — the highest conservation‑data priority. Tables
show the Swedish name where Dyntaxa has one. Reintroduced native species count as native.

- **Threatened** — national Red List species in the IUCN categories CR, EN, VU, NT (and DD
  reported separately, not counted as threatened). Missing threatened species can't support
  range modelling, trend analysis, or habitat assessment. Source: SLU Artdatabanken's Red
  List, matched at the rank each list publishes. A subspecies, variety or form on the Red
  List or the sensitive list is set aside and counted in the note under the filters; so
  is a listed species that GBIF's taxonomy ranks below species. The coverage line says how
  many of the threatened species in GBIF count only through a GBIF key they share with
  another taxon; a second note lists them, and the Invasive and Sensitive tables mark
  such species "In GBIF (shared key)".
- **Invasive** — species GRIIS explicitly flags as invasive for Sweden (not all introduced
  or alien taxa). Because cubes aggregate at species level, this flag is rolled up to
  species: it answers "which species have an invasive form that may warrant monitoring,"
  not whether one specific subspecies is invasive. Missing species are blind spots in
  invasive‑species surveillance.
- **Sensitive** — species whose precise locations GBIF restricts to protect them from
  collection, disturbance, or trade. Their maps use **generalised coordinates** (e.g.
  country centroid or a coarse grid), so spatial gap analysis for them is approximate and
  the true distribution may be far better known than GBIF shows.

*Prioritisation tip (from the app):* start with the Threatened sub‑tab for missing CR/EN
species, then check the Invasive sub‑tab for unmonitored invasives in the same groups.

### Publishers

Which organisations publish Sweden's GBIF data, and how concentrated that publishing is. A
few publishers usually dominate the volume. The **dependency map** flags **single‑publisher
cells** — a 10 km cell whose records all come from one organisation. That's both an
infrastructure vulnerability (if one publisher stops, the cell goes dark) and a partnership
opportunity (a second contributor safeguards it). Use the taxonomic filters (kingdom →
class → order) to see which publishers cover which groups, and the **publisher category**
filter (citizen science, research data, private sector) to see how the map looks when only
one kind of publisher is counted.

### Record Types

Occurrences broken down by **basis of record** — human observation, preserved specimen,
material (DNA) sample, machine observation, and so on — with a **last‑12‑months** toggle to
compare recent activity against the all‑time picture per record type, plus spatial,
temporal, and per‑basis species views. This reveals where a whole evidence type is thin:
areas or taxa covered only by observations and not by specimens (or vice versa) are fragile,
and are natural targets for collection digitisation.

### Data & Sources

Every dataset behind the dashboard, resolved to the exact GBIF‑published editions with their
**DOIs** — the provenance travels inside the data bundle. Use this tab to cite sources and
to confirm exactly which edition of each list (Red List, GRIIS, sensitive species, taxonomy)
a given run used.

### Gaps filled: "See how the gaps have filled"

*A deployment can hide all of it (`GAP_FINDER_SHOW_GAPS_FILLED=false`).*

What changed in GBIF's data for Sweden between two dates. Each date is a complete copy of
GBIF's data for Sweden as it stood that day: 1 January 2021, 1 January 2024 and 1 October
2026. These copies are separate from the occurrence cube the rest of the app shows, so their
numbers do not add up with the numbers next to them.

**Where it is.** A card at the end of the **Overview** gives the headline numbers. Five tabs
end with a section **See how the gaps have filled**, closed until you open it:

| Tab | The section shows | Its choices |
|---|---|---|
| Spatial | map of species gained or lost, or of recording depth; cells against the low-data bar | dates, 10/50 km, class and order (as in Dyntaxa); follows the tab's coverage area |
| Taxonomic | gains and losses by class and order; species that lost cells | dates, 10/50 km; follows the tab's kingdom → order filters |
| Concern → Threatened | threatened species in new cells | dates, 10/50 km, red-list category; follows the tab's kingdom → order filters |
| Temporal | how old the records behind the new combinations are | dates, 10/50 km; follows the tab's kingdom → order filters |
| Publishers | which datasets the new, or the gone, combinations come from | dates, 10/50 km, new or gone; all species |

Each section has its own dates. A link on the Overview card opens the section with the
card's dates. One line at the top of every section names the two dates, what kind of
comparison they make, missing datasets and the group counted, and links to **How the numbers
are counted** on the Data & sources tab. Family, scope and the year range of a tab do not
apply in its section: the numbers come by class and order only.

**The unit: a species–cell combination.** One species with at least one record in one grid
cell (10 km × 10 km, or 50 km × 50 km). A species recorded in 100 cells gives 100
combinations.

- **New combination:** the species has a record in the cell at the later date and had none
  there at the earlier date. That is better knowledge of where the species lives, not a new
  species for Sweden.
- **Gone combination:** the species had records in the cell at the earlier date and has none
  there at the later date.

**Overview card** (10 km cells):

- **New species–cell combinations:** how many new combinations, their share of all
  combinations at the earlier date, and how many are gone.
- **Species new to the data:** species with records at the later date and none anywhere at
  the earlier date, and how many of them are red-listed. New to this data, not to Sweden.
- **Cells with their first records:** cells with no record at the earlier date and at least
  one at the later date.

**Spatial section.** *Map — species gained or lost:* in each cell, the number of species at
the later date minus the number at the earlier date (blue: more species now, red: fewer).
*Map — recording depth:* each cell against the bar; strong colours crossed the bar between
the two dates, pale colours stayed on the same side. The bar is a fixed number of records
per cell, set at the earlier date: a tenth of the cells that had records then had this many
or fewer. A cell with this many records or fewer counts as poorly recorded; one with no
records counts as below the bar. The same bar is used at both dates, so a cell crosses it
only when its own number of records changes. Next to the map: **cells now above the bar**,
**cells now below the bar** and **cells below the bar at both dates** (cells with no records
at either date are counted apart). Records and the bar count all species, whatever class or
order is chosen.

**Taxonomic section.**

- **Gains and losses by class and order:** for each group, the species now, the species new
  to the data, the combinations at each date, the new and the gone combinations, and both as
  a share of the group's combinations at the earlier date.
- **Species that lost cells:** complete for species that only lost cells and for red-listed
  species. Species that also gained cells are listed when they are among the 1,000 with the
  most cells gone or the most new cells.

**Concern → Threatened section. Threatened species in new cells:** red-listed species (CR,
EN, VU, NT, or one category) with at least one new cell: new to the data, new cells with
none gone, or new cells with some gone.

**Temporal section. How old are the records behind the new combinations?** For each new
combination, the year of its oldest record, shown for each kind of source: reporting
platforms (open websites and apps where anyone can report), monitoring and surveys
(monitoring programmes, inventories, surveys and sampling series, DNA-based ones included),
collections (museum and herbarium specimens) and other sources. When even the oldest record
was collected in the year of the earlier date or later, the combination comes from new
observations. Older records were collected long ago and published only since, for example
digitised museum specimens. A combination with records from two kinds of source counts once
in each, so the kinds add up to more than "All sources".

**Publishers section.** *New:* "Combinations it adds to" counts the new combinations the
dataset has at least one record for; "Only from this dataset" counts the new combinations no
other dataset has a record for, which would not be new without it. *Gone:* the same for the
gone combinations, counted from the data of the earlier date; datasets missing from a date
are marked.

**Two naming systems.** GBIF names records by a reference list of species. The data of
1 January 2021 and 1 January 2024 use GBIF's own former list, the data of 1 October 2026 the
Catalogue of Life. Species are counted as Dyntaxa species at both dates. For two dates on
either side of the change, the names of the earlier date are translated into the Catalogue
of Life with GBIF's official conversion table, so the same species is counted the same way
at both dates. Names the table cannot translate keep their own match. Hybrids are left out
at both dates: the former list had no entries for them, so all of them would look new. A few
species that GBIF lists under two names can still show up as new although they had records
before. The line at the top of each section gives the numbers for the pair shown; the text on
Data & sources gives them for every pair, with the version of Dyntaxa the dates were compared
with and the names in the data that have no entry in Dyntaxa.

**Reading rule.** Read a group's gains next to its losses. A combination can be gone because
records were re-identified as another species, or because a dataset was withdrawn,
republished or is missing from one of the two dates, not only because a species disappeared.
Datasets missing from a date are named (four NRM collection datasets are missing from the
data of 1 October 2026).

---

## Controls you'll use everywhere

- **Scope / national‑backbone toggle.** Switch between gap analysis *against the Dyntaxa
  backbone* and a *full‑GBIF overview*, and narrow to sub‑populations: **threatened**,
  **invasive**, **sensitive**, or by **establishment means** (native, introduced, invasive).
  Scope switching is a fast lookup, not a recomputation.
- **Taxonomic cascade filters.** Kingdom → Phylum → Class → Order → Family on Temporal,
  Taxonomic and Species of Concern; kingdom → class → order on Spatial and Publishers. The
  single most useful move on most tabs is removing Aves.
- **Grid resolution.** Maps and cell metrics use the **10 km** EEA grid (primary) with a
  **50 km** option for a coarser national view. Grids are Europe‑wide (EPSG:3035, ETRS89‑
  LAEA) clipped to Sweden via GADM boundaries; the Swedish EEZ adds sea cells, and the
  **Coverage area** toggle on Spatial switches between land + sea, land only and sea only
  (it also drives the Overview coverage figures and the Priorities cells).
- **Last 12 months.** A recent‑activity window (by observation date) available on Overview,
  Record Types, and the concern tabs — use it to see whether recent effort is closing
  historical gaps or reinforcing them.
- **Log / linear scales** on volume charts, and **CSV download** buttons on the data tables
  and maps.

---

## Reading the numbers honestly

These are the interpretation rules the dashboard is built around. They matter most for
anyone deciding where to spend effort.

- **A gap is a data gap.** A grey cell means *no GBIF records for the current selection* —
  not that nothing lives there or that no one has studied it. Non‑digitised, embargoed, or
  outside‑GBIF data may exist. Always sanity‑check striking gaps against national/regional
  knowledge before acting.
- **Coverage ≠ completeness.** Coverage reflects what has been *published to GBIF*. Apparent
  under‑recording and taxonomic bias are properties of the data pipeline and of collecting
  effort, not necessarily of nature.
- **Two different denominators.** Spatial / Temporal / Record Types / Publishers describe
  *all* GBIF records for Sweden. Taxonomic / Species of Concern describe coverage *of the
  national checklist*. Don't compare a percentage from one family against the other.
- **Birds dominate.** Aves is so heavily recorded it flattens everything else; filter it out
  to see real structure in most other groups.
- **The current year is incomplete.** It will always look like a drop. Compare complete
  years.
- **Stale isn't automatically a gap.** A cell with nothing new in 5–10 years may simply not
  have had its recent data digitised yet — check before scheduling a resurvey.
- **Sensitive‑species maps are approximate** by design (generalised coordinates).
- **Invasive flags are species‑level** rollups from GRIIS, not subspecies‑specific.
- **Subspecies, varieties and forms are not assessed.** The cube counts their records under
  the species, so they are set aside from the taxonomic figures and listed separately. The
  same holds for species that GBIF's taxonomy (Catalogue of Life) ranks as a subspecies or
  variety of another species.
- **Threatened = CR/EN/VU/NT.** Data Deficient (DD) is shown separately and not counted as
  threatened.
- **Matching is conservative.** Taxonomic matching to the backbone is deliberately cautious,
  so coverage is more likely to be *under*‑ than over‑stated.

---

## Glossary

- **Occurrence cube** — a GBIF export that pre‑aggregates records into counts per species ×
  10 km cell × month × basis of record, instead of one row per record.
- **Taxonomy backbone** — the national species checklist (Dyntaxa) used as the reference
  against which GBIF coverage is measured.
- **Basis of record** — how a record was made: human observation, preserved specimen,
  material (DNA) sample, machine observation, etc.
- **Establishment means** — whether a taxon is native, introduced, naturalised, or invasive
  in the country.
- **Scope‑filtered summary** — a summary restricted to a subset of taxa (e.g. only
  threatened, invasive, or sensitive species) rather than all of GBIF.
- **Single‑publisher cell** — a 10 km cell whose records all come from one publisher; an
  infrastructure vulnerability and a partnership opportunity.
- **Troudet sampling bias** — a comparison of each group's share of known species against
  its share of GBIF records; negative bias = under‑recorded relative to its richness.
- **Stale cell** — a cell with no GBIF records within the recency window (e.g. the last 5 or
  10 years), measured from the data snapshot date.
- **Observed vs published** — records are counted by when the organism was recorded (event /
  observation date), not by when the dataset was published to GBIF.
- **`in_dyntaxa`** — whether a GBIF species matches the national backbone; gap metrics apply
  only to these.

---

## Data sources

The dashboard integrates five national sources for Sweden (each resolved to a specific DOI,
listed live on the **Data & Sources** tab):

| Source | Role | Sweden edition |
|---|---|---|
| National taxonomy backbone | Reference species pool | [Dyntaxa](https://doi.org/10.15468/j43wfc) |
| National Red List | Threat status (CR, EN, VU, NT, DD) | [Swedish Red List 2025](https://doi.org/10.15468/zbbyqv) |
| Invasive species register | `is_invasive` flag | [GRIIS Sweden](https://doi.org/10.15468/i57bff) |
| Sensitive species list | `is_sensitive` + generalisation category | [Restricted Access Species](https://doi.org/10.15468/jwbtsb) |
| GBIF occurrence cubes | Aggregated occurrences per cell | GBIF SQL API |

Spatial reference: EEA 10 km + 50 km grids; administrative boundaries from GADM.

Under the hood, every GBIF species is matched to the backbone through a 5‑tier
reconciliation (accepted name → synonym → local name variants → GBIF API synonym →
Catalogue of Life crosswalk), reaching ~99.8% of occurrences — so the taxonomic figures are
robust to naming differences.

---

## How to cite

If you use the Gap Finder or its outputs, please cite:

> Thöle, L. M., Holston, K. C., Shah, M., & Johansson, V. A. *GBIF Gap Finder: a reproducible
> pipeline for biodiversity data gap analysis.*
> Version 1.1.2 (2026-11-16). GBIF Sweden, Swedish Museum of Natural History (NRM).
> https://gbif.se/gap-finder/ · source code: https://github.com/GBIF-Sweden/gbif_gap_finder

Please also cite the underlying data sources by their DOIs (above / on the Data & Sources
tab). Full machine‑readable citation metadata is in `CITATION.cff` at the repository root.

---

## Contributing data

The most direct way to close a gap you can see here is to publish the relevant records to
GBIF. If you hold occurrence data for Swedish taxa — especially for under‑covered areas, or
for threatened or invasive species shown as missing — GBIF Sweden can help you publish it
(for example via an IPT / Darwin Core Archive). Contact GBIF Sweden at the Swedish Museum of
Natural History ([gbif@nrm.se](mailto:gbif@nrm.se)), or open an issue on the
[project repository](https://github.com/GBIF-Sweden/gbif_gap_finder).

---

## Getting help & feedback

Questions about a metric or a definition are answered in each tab's **About** expander and
in the Overview **Methods, limitations & glossary** panel. For issues, corrections, or
suggestions, email [gbif@nrm.se](mailto:gbif@nrm.se) or use the project repository. To report
an accessibility problem, see the GBIF Sweden
[accessibility statement](https://www.gbif.se/accessibility/). This manual describes the
dashboard's content and interpretation; the repository README covers installation and the
analysis pipeline.

*Last updated: 2026‑10‑06.*
