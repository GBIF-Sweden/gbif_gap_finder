#!/usr/bin/env Rscript
# ============================================================================
# tools/test_gaps_filled_tab.R - server-side test for "See how the gaps have filled"
# ============================================================================
# Runs every output of the Overview card and of the five sections (Spatial,
# Taxonomic, Concern > Threatened, Temporal, Publishers), for every pair x
# resolution and the sections' own choices, against the REAL closure tables, and
# then checks the numbers rather than only the absence of errors. Expected values
# are re-read from the tables, so the test stays valid after script 14 is re-run.
#
# The rendering libraries (leaflet, plotly, DT, sf) are stubbed.
# What needs testing here is data plumbing - column names, joins, factor levels,
# summary lookups, the taxonomy filters - not whether plotly draws. Every stub
# FORCES its arguments and evaluates leaflet/plotly formulas against the data, so
# a wrong column inside a plot call fails here exactly as it would in the browser.
#
#   Rscript tools/test_gaps_filled_tab.R                  # closure CSVs of script 14
#   BUNDLE=shiny_app/gap_finder/data/SE/shiny_data.rds Rscript tools/test_gaps_filled_tab.R
#   APP=... CLOSURE_DIR=... CLOSURE_R=... CONFIG=... Rscript tools/test_gaps_filled_tab.R
#
# Without BUNDLE it reads the CSVs that scripts/14_gap_closure.R writes, and the
# Taxonomic tab's groups and the coverage area from the shipped bundle when there
# is one. With BUNDLE it reads everything from that bundle (no CSVs needed).
# ============================================================================
# The sections are behind a release switch in app.R; switch it on here.
Sys.setenv(GAP_FINDER_SHOW_GAPS_FILLED = "true")

suppressPackageStartupMessages({
  library(shiny); library(dplyr); library(tidyr); library(tibble)
  library(data.table); library(cli); library(scales); library(stringr)
  library(glue); library(lubridate)
})
`%||%` <- function(a, b) if (is.null(a)) b else a

BUNDLE    <- Sys.getenv("BUNDLE", "")
APP       <- Sys.getenv("APP", "")
CLOSURE   <- Sys.getenv("CLOSURE_DIR", "")
CLOSURE_R <- Sys.getenv("CLOSURE_R", "")
CONFIG    <- Sys.getenv("CONFIG", "")
TP_DIR    <- Sys.getenv("TIMEPOINTS_DIR", "")
if (!nzchar(BUNDLE) && (!nzchar(APP) || !nzchar(CLOSURE) || !nzchar(CLOSURE_R) || !nzchar(CONFIG) || !nzchar(TP_DIR))) {
  source(here::here("scripts", "00_setup.R"))
  if (!nzchar(TP_DIR))    TP_DIR    <- here::here(p_data_proc, "timepoints")
  if (!nzchar(CLOSURE))   CLOSURE   <- here::here(p_data_proc, "closure")
  if (!nzchar(CLOSURE_R)) CLOSURE_R <- here::here("R", "closure.R")
  if (!nzchar(CONFIG))    CONFIG    <- here::here("configs", paste0("config_", COUNTRY_CODE, ".yml"))
}
if (!nzchar(APP)) {
  APP <- if (requireNamespace("here", quietly = TRUE)) here::here("shiny_app", "gap_finder", "app.R")
         else file.path("shiny_app", "gap_finder", "app.R")
}

pass <- 0L; fail <- 0L
ok <- function(cond, what) {
  if (isTRUE(cond)) { pass <<- pass + 1L; cat("  ok    ", what, "\n") }
  else { fail <<- fail + 1L; cat("  FAIL  ", what, "\n") }
}
try_out <- function(expr, what) {
  r <- tryCatch({ force(expr); TRUE },
                error = function(e) { cat("         -> ", conditionMessage(e), "\n"); FALSE })
  ok(r, what)
  invisible(r)
}

# ---- stubs: force arguments, return something plausible --------------------
force_all <- function(...) invisible(lapply(list(...), function(x) tryCatch(force(x), error = function(e) stop(e))))
mk <- function(ret = invisible(NULL)) function(...) { force_all(...); ret }

leaflet <- function(data = NULL, ...) { force(data); structure(list(data = data), class = "lstub") }
add_basemap <- function(map, ...) map
# Formulas in leaflet are evaluated against map$data - do it, so a wrong
# column name fails here exactly as it would in the browser.
eval_formulas <- function(args, data) {
  for (a in args) if (inherits(a, "formula")) eval(a[[2]], data, environment(a))
}
addPolygons <- function(map, ...) { eval_formulas(list(...), map$data); map }
addLegend   <- function(map, ...) { eval_formulas(list(...), map$data); map }
setView <- function(map, ...) map
colorFactor <- function(palette, domain, na.color = NULL, ...) {
  force(palette); force(domain); function(x) rep(palette[1], length(x))
}
colorBin <- colorNumeric <- colorFactor
labelOptions <- mk(list())
# Run the expression (so the data pipeline really runs and can really fail),
# then return an inert string so nothing hits shiny's HTML serialiser. The
# expression is handed over already quoted: exprToFunction() would otherwise
# quote the quoting call and return the code without running it.
render_fun <- function(expr, env, quoted) {
  shiny::exprToFunction(expr, env, quoted = TRUE)
}
render_stub <- function(expr, env = parent.frame(), quoted = FALSE, ...) {
  f <- render_fun(if (quoted) expr else substitute(expr), env)
  shiny::renderText({ invisible(f()); "ok" })
}
# The same, returning the plot's, map's or table's data as JSON, so a test reads
# the output itself.
render_data <- function(expr, env = parent.frame(), quoted = FALSE, ...) {
  f <- render_fun(if (quoted) expr else substitute(expr), env)
  shiny::renderText({
    x <- f()
    d <- x$data
    if (inherits(d, "sf")) d <- sf::st_drop_geometry(d)
    as.character(jsonlite::toJSON(d, dataframe = "rows", na = "null", factor = "string", digits = NA))
  })
}
as_data <- function(json) tibble::as_tibble(jsonlite::fromJSON(json))
leafletOutput <- function(id, ...) div(id = id, class = "leaflet-stub")
renderLeaflet <- render_data
leafletProxy <- mk(structure(list(data = NULL), class = "lstub"))
clearGroup <- function(map, ...) map

plot_ly <- function(data = NULL, ...) {
  force(data)
  eval_formulas(list(...), data)
  structure(list(data = data), class = "pstub")
}
add_bars <- function(p, ...) {
  args <- list(...)
  eval_formulas(args, if (!is.null(args$data)) args$data else p$data)
  p
}
add_trace <- add_markers <- add_lines <- add_bars
layout <- function(p, ...) { force_all(...); p }
plotlyOutput <- function(id, ...) div(id = id, class = "plotly-stub")
renderPlotly <- render_data
plotly_layout <- function(p, ..., dl_title = NULL) { force_all(...); p }

datatable <- function(data, ...) {
  force(data); force_all(...)
  structure(list(data = data), class = "dtstub")
}
DTOutput <- function(id, ...) div(id = id, class = "dt-stub")
renderDT <- render_data
formatStyle <- formatRound <- formatPercentage <- function(x, ...) { force_all(...); x }

st_drop_geometry <- function(x, ...) x
st_read <- st_simplify <- st_transform <- st_centroid <- st_join <- st_crs <- mk(NULL)
comma <- scales::comma

# UI helpers that app.R defines outside the closure block.
sr_label <- function(input) div(class = "sr-label", input)
seg_radio <- function(inputId, label, choices, selected = NULL) {
  div(class = "seg-radio", radioButtons(inputId, label, choices = choices, selected = selected, inline = TRUE))
}
map_dl_btn <- function(id, label = "Download cell data (CSV)") div(downloadButton(id, label))
icon <- function(...) shiny::icon(...)

# ---- the closure tables ----------------------------------------------------
# cb: tables (data.tables) and pairs, as closure_bundle() returns them.
if (nzchar(BUNDLE)) {
  cat("reading the closure tables from", BUNDLE, "\n")
  shipped <- readRDS(BUNDLE)
  nms <- sub("^closure_", "", grep("^closure_", names(shipped), value = TRUE))
  cb <- list(tables = setNames(lapply(nms, function(n) data.table::as.data.table(shipped[[paste0("closure_", n)]])), nms),
             pairs = shipped$metadata$closure_pairs)
  NOTES    <- shipped$metadata$closure_timepoint_notes %||% list()
  RELEASES <- shipped$metadata$closure_reference_releases %||% character()
  MAIN_RELEASE <- shipped$metadata$data_sources$checklists$taxonomy$published %||% NA_character_
  closure_meta <- shipped$metadata[grep("^closure_|^threatened_codes$|^taxonomy_name$", names(shipped$metadata))]
  closure_meta$has_closure <- TRUE
} else {
  if (!dir.exists(CLOSURE) || !length(list.files(CLOSURE, "^closure_summary_"))) {
    stop("No closure tables in ", CLOSURE, " - run scripts/14_gap_closure.R first, or set BUNDLE.", call. = FALSE)
  }
  source(CLOSURE_R)
  cfg <- yaml::read_yaml(CONFIG)
  types_file <- file.path(dirname(dirname(CONFIG)),
                          cfg$parameters$closure$source_types_file %||% "configs/dataset_types_SE.csv")
  NOTES <- cfg$parameters$closure$timepoint_notes
  cb <- closure_bundle(CLOSURE, keep_top = 1000L,
                       datasets_meta = closure_read_dataset_meta(types_file))
  # The checklist releases of the compared dates, and a later one for the rest of
  # the bundle, so the text has to say both.
  MAIN_RELEASE <- "2026-10-31T00:00:00.000+00:00"
  RELEASES <- closure_reference_releases(
    c(cb$tables$pair_index$from_date, cb$tables$pair_index$to_date), TP_DIR,
    live_release = MAIN_RELEASE)
  closure_meta <- closure_bundle_meta(cb, keep_top = 1000L, notes = NOTES, reference_releases = RELEASES)
  # The Taxonomic tab's groups and the coverage area come from the shipped bundle.
  cc <- if (exists("COUNTRY_CODE")) COUNTRY_CODE else Sys.getenv("GBIF_GAP_COUNTRY", "SE")
  shipped_path <- file.path(dirname(APP), "data", cc, "shiny_data.rds")
  shipped <- if (file.exists(shipped_path)) tryCatch(readRDS(shipped_path), error = function(e) list()) else list()
}
stopifnot(length(cb$pairs) > 0)

cells10 <- unique(as.character(cb$tables$cells$eeacellcode[cb$tables$cells$resolution == "10km"]))
cells50 <- unique(as.character(cb$tables$cells$eeacellcode[cb$tables$cells$resolution == "50km"]))

# tax_by_order as the Taxonomic tab has it; without a shipped bundle, the closure
# groups under one kingdom (enough for the filter plumbing).
TAX_BY_ORDER <- shipped$tax_by_order %||% {
  g <- unique(cb$tables$group[, .(class, order)])
  tibble(kingdom = "Animalia", phylum = "Unknown",
         class = ifelse(g$class == "", "Unclassified", g$class),
         order = ifelse(g$order == "", "Unclassified", g$order))
}
CML <- shipped$cell_marine_lookup

bundle <- list(
  grid_10km = tibble(eeacellcode = cells10),
  grid_50km = tibble(eeacellcode = cells50),
  metadata = c(list(
    snapshot_date = as.Date("2026-07-29"), recent_label = "2025",
    country_name = "Sweden", country_adjective = "Swedish",
    threatened_codes = c("CR", "EN", "VU", "NT"),
    data_sources = list(checklists = list(taxonomy = list(published = MAIN_RELEASE)))),
    closure_meta[setdiff(names(closure_meta), c("threatened_codes"))])
)
for (nm in names(cb$tables)) bundle[[paste0("closure_", nm)]] <- as_tibble(cb$tables[[nm]])

# ---- pull the closure code out of app.R ------------------------------------
# The block runs from the closure tables to the end of the section modules.
src <- readLines(APP, encoding = "UTF-8")
d0 <- grep("^# GAP CLOSURE \\(from 14 via 11\\)", src)
d1 <- grep("^has_kingdom_recency   <- ", src)
stopifnot(length(d0) == 1, length(d1) == 1)
DATA_BLOCK <- parse(text = paste(src[(d0 + 1):(d1 - 2)], collapse = "\n"))
cat("extracted", d1 - d0, "lines of closure code\n\n")

# helpers the app defines elsewhere and the block relies on
app_data <- bundle
safe_get <- function(name) if (name %in% names(app_data)) app_data[[name]] else NULL
metadata <- bundle$metadata
grid_10km <- bundle$grid_10km
tax_by_order <- TAX_BY_ORDER
marine_codes  <- if (!is.null(CML)) as.character(CML$eeacellcode[CML$marine %in% TRUE]) else character(0)
outside_codes <- if (!is.null(CML) && "area" %in% names(CML)) as.character(CML$eeacellcode[CML$area %in% "outside"]) else character(0)
has_marine <- length(marine_codes) > 0
pal <- list(sage = "#2A7F62", slate = "#4477AA", sand = "#CCBB44",
            coral = "#EE6677", plum = "#AA3377", text = "#2d2d2d", muted = "#6b6b6b")
PAL_NODATA <- "#dddddd"
country_name <- "Sweden"; country_adjective <- "Swedish"
PAL_DIV    <- c("#d7191c", "#fdae61", "#ffffbf", "#abd9e9", "#2c7bb6")
taxon_ref <- function(x) rep("", length(x))
dl_csv <- function(data_fun, prefix) {
  force(data_fun)
  shiny::renderText({ d <- data_fun(); sprintf("%d rows", NROW(d)) })
}
eval(DATA_BLOCK)

cat("has_closure:", has_closure, "| pairs:", length(closure_pair_choices), "| marine cells:", length(marine_codes), "\n")
ok(isTRUE(has_closure), "has_closure is TRUE with real tables present")
ok(length(closure_pair_choices) == length(cb$pairs), "one dates entry per pair")

PI <- closure_pair_index
latest <- PI[PI$regime_boundary == 0, ]
latest <- latest[order(latest$to_date, latest$from_date, decreasing = TRUE), ][1, ]
ok(identical(closure_default_pair, latest$pair_id),
   sprintf("a section opens on the latest like-built step (%s)", closure_default_pair))

cat("\n=== the class / order choices (Spatial section) ===\n")
ok(identical(unname(closure_class_choices[1]), CLOSURE_ALL), "classes start with All classes")
ok(!any(closure_class_choices == ""), "no class choice has an empty value (selectize reads it as none)")
oc_all <- closure_order_choices(CLOSURE_ALL)
ok(length(oc_all) == nrow(closure_groups) + 1L, "under All classes every class x order is an order choice")
ins <- closure_order_choices("Insecta")
ok(all(startsWith(unname(ins[-1]), "Insecta|")), "the orders of Insecta are Insecta's only")
ok("Diptera" %in% names(ins), "Diptera is among them, labelled without its class")
if (CLOSURE_NONE %in% closure_class_choices) {
  nc <- closure_order_choices(CLOSURE_NONE)
  ok(all(startsWith(unname(nc[-1]), paste0(CLOSURE_NONE, "|"))),
     "orders with no class in Dyntaxa have their own bucket")
  ok(any(names(nc) == "Squamata"), "Squamata sits in that bucket by name")
}
ok(!any(grepl("\\|$", unname(oc_all))), "a blank order is encoded, never left empty")
pg <- closure_picker_groups("Insecta", "Insecta|Diptera")
ok(identical(pg$keys, "Insecta\rDiptera") && pg$label == "Insecta / Diptera", "the picker's order gives one group")
pg <- closure_picker_groups("Insecta", CLOSURE_ALL)
ok(length(pg$keys) == sum(closure_groups$class == "Insecta") && pg$label == "Insecta",
   "the picker's class gives all its orders")
ok(is.null(closure_picker_groups(CLOSURE_ALL, CLOSURE_ALL)), "no choice, no group")

cat("\n=== a tab's taxonomy filter as the sections read it ===\n")
ok(is.null(closure_tab_groups("", "", "", "")), "no tab filter, no group")
tg <- closure_tab_groups("", "", "Insecta", "")
ok(tg$label == "Insecta" && all(startsWith(tg$keys, "Insecta\r")), "a class from the tab keeps its orders")
tg <- closure_tab_groups("Animalia", "", "Insecta", "Diptera")
ok(identical(tg$keys, "Insecta\rDiptera") && tg$label == "Insecta / Diptera", "kingdom, class and order give one group")
if (any(TAX_BY_ORDER$class == "Unclassified")) {
  tg <- closure_tab_groups("", "", "Unclassified", "")
  ok(all(startsWith(tg$keys, "\r")), "the tab's Unclassified class is the closure tables' blank class")
}
if ("Fungi" %in% TAX_BY_ORDER$kingdom) {
  tg <- closure_tab_groups("Fungi", "", "", "")
  ok(tg$label == "Fungi" && length(tg$keys) == nrow(unique(TAX_BY_ORDER[TAX_BY_ORDER$kingdom == "Fungi", c("class", "order")])),
     "a kingdom from the tab gives the groups of the kingdom")
}
if (!is.null(shipped$tax_by_order)) {
  all_keys <- {
    b <- function(x) { x <- as.character(x); x[is.na(x) | x == "Unclassified"] <- ""; x }
    unique(paste(b(TAX_BY_ORDER$class), b(TAX_BY_ORDER$order), sep = "\r"))
  }
  share <- mean(paste(closure_groups$class, closure_groups$order, sep = "\r") %in% all_keys)
  ok(share > 0.9, sprintf("the tab's groups and the closure groups share names (%.1f %% of closure groups)", 100 * share))
}

if (has_marine) {
  cat("\n=== the coverage area ===\n")
  k <- closure_area_keep(cells10, "land_only")
  ok(!any(cells10[k] %in% marine_codes) && !any(cells10[k] %in% outside_codes), "Land only keeps no sea and no outside cells")
  k <- closure_area_keep(cells10, "sea_only")
  ok(all(cells10[k] %in% marine_codes), "Sea only keeps sea cells only")
  ok(all(closure_area_keep(cells10, "land_sea")), "Land + sea keeps every cell")
}

cat("\n=== the UI ===\n")
for (tp in names(GF_SECTIONS)) {
  h <- as.character(gf_section_ui(paste0("gf_", tp), tp))
  ok(grepl(sprintf('<details class="gf-section" id="gf_%s-box">', tp), h, fixed = TRUE),
     sprintf("%s: a closed <details> with its own id", tp))
  ok(grepl("See how the gaps have filled", h, fixed = TRUE) && grepl(sprintf('id="gf_%s-pair"', tp), h, fixed = TRUE),
     sprintf("%s: the title and its own dates", tp))
}
h <- as.character(gf_card_ui("gf_card"))
ok(all(vapply(names(GF_SECTIONS), function(tp) grepl(sprintf('id="gf_card-go_%s"', tp), h, fixed = TRUE), TRUE)),
   "the card links to every section")
h <- gsub("\\s+", " ", gsub("<[^>]*>", "", as.character(gf_method_ui())))
rels <- unique(stats::na.omit(unname(RELEASES[as.character(c(PI$from_date, PI$to_date))])))
if (length(rels) == 1) {
  ok(grepl(sprintf("as published on %s", closure_date(rels)), h, fixed = TRUE),
     sprintf("the method text names the Dyntaxa release of the dates (%s)", closure_date(rels)))
}
for (n in NOTES) ok(grepl(substr(n$text, 1, 40), h, fixed = TRUE), sprintf("the method text carries the note on %s", n$timepoint))
for (pid in cb$pairs) {
  off <- cb$tables$summary[pair_id == pid & resolution == "10km" & key_space == "dyntaxa" &
                             source_group == "total" & metric == "species_off_checklist_to", value]
  if (length(off)) ok(grepl(sprintf("%s names in the data of %s", comma(off[1]), closure_date(PI$to_date[PI$pair_id == pid])), h,
                            fixed = TRUE), sprintf("%s: the method text counts the names not in Dyntaxa", pid))
}

# ---- the outputs ------------------------------------------------------------
htxt <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("\\s+", " ", gsub("<[^>]*>", "", paste(as.character(x), collapse = " ")))
}
num <- function(pid, res, m) {
  s <- cb$tables$summary
  s$value[s$pair_id == pid & s$resolution == res & s$key_space == "dyntaxa" &
            s$source_group == "total" & s$metric == m][1]
}
jumps <- list()
jump_rec <- function(...) jumps[[length(jumps) + 1L]] <<- list(...)

# Runs `code` in a section's server, where the caller's variables are visible.
run_section <- function(topic, inputs, code, groups = NULL, area = "land_sea", env = parent.frame()) {
  testServer(gf_section_server,
    args = list(topic = topic, tab_groups = reactive(groups), area = reactive(area), jump = jump_rec), {
      do.call(session$setInputs, inputs)
      e <- new.env(parent = env)
      e$output <- output; e$session <- session
      eval(code, e)
    })
}
run_card <- function(inputs, code, env = parent.frame()) {
  testServer(gf_card_server, args = list(jump = jump_rec), {
    do.call(session$setInputs, inputs)
    e <- new.env(parent = env)
    e$output <- output; e$session <- session
    eval(code, e)
  })
}

OUTPUTS <- list(
  spatial    = c("context", "bar_caption", "tile_rose", "tile_fell", "tile_under", "map_note", "map", "map_dl"),
  taxonomic  = c("context", "group_note", "group_table", "species_note", "species_table"),
  threatened = c("context", "threat_note", "threat_table"),
  temporal   = c("context", "periods_note", "periods"),
  publishers = c("context", "dataset_note", "dataset_table"))
DIPTERA_TAB <- closure_tab_groups("", "", "Insecta", "Diptera")

cat("\n=== every output, every pair and cell size ===\n")
for (pid in cb$pairs) for (res in c("10km", "50km")) {
  cat(sprintf("\n-- %s | %s\n", pid, res))
  run_card(list(pair = pid), quote(for (o in c("context", "tile_gained", "tile_species", "tile_cells")) try_out(output[[o]], paste("card", o))))
  for (layer in c("species", "bar")) for (pk in list(c(CLOSURE_ALL, CLOSURE_ALL), c("Insecta", "Insecta|Diptera"))) {
    run_section("spatial", list(pair = pid, res = res, layer = layer, class = pk[1], order = pk[2]), quote(
      for (o in OUTPUTS$spatial) try_out(output[[o]], sprintf("spatial %s %s %s", layer, pk[2], o))))
  }
  for (g in list(NULL, DIPTERA_TAB)) {
    for (tp in c("taxonomic", "temporal")) run_section(tp, list(pair = pid, res = res), groups = g, quote(
      for (o in OUTPUTS[[tp]]) try_out(output[[o]], sprintf("%s %s %s", tp, if (is.null(g)) "all" else "Diptera", o))))
    for (th in c("all", "EN")) run_section("threatened", list(pair = pid, res = res, threat = th), groups = g, quote(
      for (o in OUTPUTS$threatened) try_out(output[[o]], sprintf("threatened %s %s %s", th, if (is.null(g)) "all" else "Diptera", o))))
  }
  for (side in c("new", "gone")) run_section("publishers", list(pair = pid, res = res, side = side), quote(
    for (o in OUTPUTS$publishers) try_out(output[[o]], sprintf("publishers %s %s", side, o))))
}

cat("\n=== the card shows the summary's numbers ===\n")
for (pid in cb$pairs) {
  st <- cb$tables$species_totals[pair_id == pid & resolution == "10km" & key_space == "dyntaxa" &
                                   status == "new" & threat %in% c("CR", "EN", "VU", "NT")]
  run_card(list(pair = pid), quote({
    ok(grepl(comma(num(pid, "10km", "pairs_gained")), htxt(output$tile_gained), fixed = TRUE),
       sprintf("%s: new combinations %s", pid, comma(num(pid, "10km", "pairs_gained"))))
    ok(grepl(sprintf("%s gone", comma(num(pid, "10km", "pairs_lost"))), htxt(output$tile_gained), fixed = TRUE),
       sprintf("%s: the same tile names the %s gone", pid, comma(num(pid, "10km", "pairs_lost"))))
    ok(grepl(comma(num(pid, "10km", "species_newly_recorded")), htxt(output$tile_species), fixed = TRUE),
       sprintf("%s: species new %s", pid, comma(num(pid, "10km", "species_newly_recorded"))))
    ok(grepl(sprintf("%s of them red-listed", comma(sum(st$n_species))), htxt(output$tile_species), fixed = TRUE),
       sprintf("%s: of them red-listed %s", pid, comma(sum(st$n_species))))
    ok(grepl(comma(num(pid, "10km", "cells_filled")), htxt(output$tile_cells), fixed = TRUE),
       sprintf("%s: cells with first records %s", pid, comma(num(pid, "10km", "cells_filled"))))
  }))
}

cat("\n=== the card's links and the method link ===\n")
jumps <- list()
run_card(list(pair = cb$pairs[1]), quote({
  for (tp in names(GF_SECTIONS)) do.call(session$setInputs, setNames(list(1), paste0("go_", tp)))
  session$setInputs(how = 1)
}))
ok(length(jumps) == length(GF_SECTIONS) + 1L, "every link asks to jump")
ok(identical(jumps[[1]][[1]], "spatial") && identical(jumps[[1]][[2]], "gf_spatial-box") &&
     identical(jumps[[1]]$pair, cb$pairs[1]), "the Spatial link opens the Spatial tab at its section, with the card's dates")
thr <- Filter(function(j) identical(j[[2]], "gf_threatened-box"), jumps)
ok(length(thr) == 1 && identical(thr[[1]]$subtab, "threatened"), "the Threatened link opens the Concern sub-tab too")
ok(identical(jumps[[length(jumps)]][[2]], GF_METHOD_ID), "How the numbers are counted opens the method text")

cat("\n=== Spatial: the low-data bar counts the cells ===\n")
for (pid in cb$pairs) for (res in c("10km", "50km")) for (area in c("land_sea", if (has_marine) "land_only")) {
  cl <- cb$tables$cells[pair_id == pid & resolution == res & key_space == "dyntaxa"]
  cl <- cl[closure_area_keep(cl$eeacellcode, area)]
  want <- c(tile_rose = sum(cl$bar_status == "rose_above"), tile_fell = sum(cl$bar_status == "fell_below"),
            tile_under = sum(cl$bar_status == "stayed_under"))
  run_section("spatial", list(pair = pid, res = res, layer = "species"), area = area, code = quote({
    for (nm in names(want)) {
      ok(startsWith(trimws(htxt(output[[nm]])), comma(want[[nm]])),
         sprintf("%s | %s | %-9s | %-10s = %s", substr(pid, 1, 21), res, area, nm, comma(want[[nm]])))
    }
    n_empty <- sum(cl$bar_status == "still_empty")
    ok(grepl(sprintf("another %s %s no records at either date", comma(n_empty), if (n_empty == 1) "cell has" else "cells have"),
             htxt(output$tile_under), fixed = TRUE), "below the bar names the cells with no records")
    bar <- format(floor(cl$q_frozen[1]), big.mark = ",")
    ok(grepl(sprintf("A cell with %s records or fewer", bar), htxt(output$bar_caption), fixed = TRUE),
       sprintf("the caption names the bar, rounded down (%s records)", bar))
    m <- as_data(output$map)
    ok(nrow(m) == nrow(cl), sprintf("the map draws the %s cells of the area", comma(nrow(cl))))
    if (area == "land_sea") {
      ok(grepl(sprintf("%s cells have no records at all", comma(num(pid, res, "cells_empty_now"))), htxt(output$map_note),
               fixed = TRUE), "the map note counts the empty cells as the summary does")
    } else {
      ok(grepl("Land only", htxt(output$context), fixed = TRUE), "the context line names the coverage area")
    }
  }))
}

cat("\n=== Spatial: its own class / order choice ===\n")
P <- closure_default_pair
cg <- cb$tables$cells_group[pair_id == P & resolution == "10km" & as.character(class) == "Insecta" & as.character(order) == "Diptera"]
run_section("spatial", list(pair = P, res = "10km", layer = "species", class = "Insecta", order = "Insecta|Diptera"), quote({
  m <- as_data(output$map)
  i <- match(as.character(cg$eeacellcode), m$eeacellcode)
  ok(all(m$n_species_to[i] == cg$n_species_to), "the map counts Diptera's species per cell")
  ok(sum(m$n_species_to) == sum(cg$n_species_to), "and no other group's")
  ok(grepl("Insecta / Diptera", htxt(output$map_note), fixed = TRUE), "the map note names the group")
  ok(grepl("Species of Insecta / Diptera, as chosen here", htxt(output$context), fixed = TRUE), "so does the context line")
}))

cat("\n=== Taxonomic: follows the tab's filter ===\n")
run_section("taxonomic", list(pair = P, res = "10km"), quote({
  tb <- as_data(output$group_table)
  g <- cb$tables$group[pair_id == P & resolution == "10km" & key_space == "dyntaxa"]
  ok(nrow(tb) == nrow(g), "without a filter: one row per class x order")
  ok(sum(tb$New) == num(P, "10km", "pairs_gained"), "the rows add up to the new combinations")
  ok(!any(tb$Class == "" | tb$Order == ""), "blank ranks are labelled")
  ok(!"churn_flag" %in% names(tb) && !any(grepl("volatil", names(tb), ignore.case = TRUE)), "no volatility flag")
  ok(grepl("The family filter is not used here", htxt(output$context), fixed = TRUE), "the context line says family does not apply")
}))
run_section("taxonomic", list(pair = P, res = "10km"), groups = DIPTERA_TAB, code = quote({
  tb <- as_data(output$group_table)
  g <- cb$tables$group[pair_id == P & resolution == "10km" & key_space == "dyntaxa" & class == "Insecta" & order == "Diptera"]
  ok(nrow(tb) == 1 && tb$Class == "Insecta" && tb$Order == "Diptera", "under Insecta > Diptera: one row")
  ok(tb$New == g$pairs_gained && tb$Gone == g$pairs_lost, "with Diptera's gained and lost combinations")
  ok(grepl("Group: Insecta / Diptera, from the filters at the top of the tab", htxt(output$context), fixed = TRUE),
     "the context line names the group")
  sp <- as_data(output$species_table)
  ok(nrow(sp) > 0 && all(sp$Order == "Diptera"), "species that lost cells: Diptera only")
}))

cat("\n=== Concern > Threatened ===\n")
run_section("threatened", list(pair = P, res = "10km", threat = "all"), quote({
  st <- cb$tables$species_totals[pair_id == P & resolution == "10km" & key_space == "dyntaxa" &
                                   threat %in% c("CR", "EN", "VU", "NT")]
  t <- htxt(output$threat_note)
  for (s in c("new", "expanded", "shifted")) {
    n <- sum(st[status == s, n_species])
    ok(grepl(comma(n), t, fixed = TRUE), sprintf("the note counts %s threatened species %s", comma(n), s))
  }
  tb <- as_data(output$threat_table)
  ok(all(tb$`Red list` %in% c("CR", "EN", "VU", "NT")), "the table lists CR, EN, VU and NT only")
  ok(all(tb$`New cells` > 0), "every listed species has new cells")
  ok(identical(as.character(tb$`What changed`[1]), "New to the data"), "species new to the data come first")
  ok(sum(tb$`What changed` == "New to the data") == sum(st[status == "new", n_species]),
     "every red-listed species new to the data is listed")
  ok(grepl("Family and scope are not used here", htxt(output$context), fixed = TRUE), "the context line says what does not apply")
}))
run_section("threatened", list(pair = P, res = "10km", threat = "EN"), quote({
  tb <- as_data(output$threat_table)
  st <- cb$tables$species_totals[pair_id == P & resolution == "10km" & key_space == "dyntaxa" & threat == "EN"]
  ok(nrow(tb) > 0 && all(tb$`Red list` == "EN"), "the EN choice lists EN species only")
  ok(grepl(sprintf("%s are new to the data", comma(sum(st[status == "new", n_species]))), htxt(output$threat_note), fixed = TRUE),
     "and the note counts EN only")
}))

cat("\n=== Temporal: the age of the records ===\n")
run_section("temporal", list(pair = P, res = "10km"), quote({
  d <- as_data(output$periods)
  sh <- tapply(d$share, d$bar, sum)
  ok(all(abs(sh - 100) < 1e-6), "each type's periods add up to 100 %")
  yr <- num(P, "10km", "mechanism_boundary_year")
  ok(paste0("Collected ", yr, " or later") %in% d$period_label, sprintf("the newest period reads 'Collected %s or later'", yr))
  ok(paste0("Collected ", yr - 10, "–", yr - 1) %in% d$period_label, "the decade before is labelled by its years")
  tot <- sum(d$n_pairs[d$source_group == "total"])
  ok(tot == num(P, "10km", "pairs_gained"), "all types together hold every gained pair")
  ok(any(grepl(comma(tot), d$bar, fixed = TRUE)), "the bar label carries the pair count")
  ok(grepl("Family and the year range are not used here", htxt(output$context), fixed = TRUE),
     "the context line says what does not apply")
}))
run_section("temporal", list(pair = P, res = "10km"), groups = DIPTERA_TAB, code = quote({
  d <- as_data(output$periods)
  g <- cb$tables$group[pair_id == P & resolution == "10km" & key_space == "dyntaxa" & class == "Insecta" & order == "Diptera"]
  ok(sum(d$n_pairs[d$source_group == "total"]) == g$pairs_gained,
     "under the tab's Diptera filter the periods hold Diptera's gained pairs")
}))

cat("\n=== Publishers: the datasets ===\n")
for (pid in cb$pairs) {
  row <- PI[PI$pair_id == pid, ]
  nts <- Filter(function(n) n$timepoint %in% c(row$from_date, row$to_date), NOTES)
  dl <- cb$tables$datasets_lost[pair_id == pid & resolution == "10km" & key_space == "dyntaxa"]
  dn <- cb$tables$datasets[pair_id == pid & resolution == "10km" & key_space == "dyntaxa"]
  run_section("publishers", list(pair = pid, res = "10km", side = "new"), quote({
    tb <- as_data(output$dataset_table)
    ok(nrow(tb) == nrow(dn), sprintf("%s: new side, one row per dataset", pid))
    ok(grepl(comma(num(pid, "10km", "pairs_gained")), htxt(output$dataset_note), fixed = TRUE),
       sprintf("%s: the note names all new combinations", pid))
  }))
  run_section("publishers", list(pair = pid, res = "10km", side = "gone"), quote({
    note <- htxt(output$dataset_note)
    tb <- as_data(output$dataset_table)
    if (length(nts)) {
      keys <- unique(unlist(lapply(nts, `[[`, "datasets")))
      alone <- sum(dl$vanish_if_dropped[dl$datasetkey %in% keys])
      ok(grepl(comma(alone), note, fixed = TRUE),
         sprintf("%s: counts the %s lost pairs that rested on the noted datasets alone", pid, comma(alone)))
      ok(grepl(substr(nts[[1]]$text, 1, 40), note, fixed = TRUE), sprintf("%s: shows the note's text", pid))
      ok(sum(nzchar(tb$Note)) == sum(dl$datasetkey %in% keys),
         sprintf("%s: the table marks the noted datasets it lists", pid))
      ok(grepl("the table of gone combinations marks them", htxt(output$context), fixed = TRUE),
         sprintf("%s: the context line points to the table", pid))
    } else {
      ok(!grepl("Data of ", note, fixed = TRUE), sprintf("%s: no delivery note", pid))
      ok(!"Note" %in% names(tb), sprintf("%s: no Note column", pid))
    }
    ok(nrow(tb) == nrow(dl), sprintf("%s: gone side, one row per dataset the losses rested on", pid))
    ok(all(grepl("^<a href=\"https://www.gbif.org/dataset/", tb$Dataset)),
       sprintf("%s: every dataset links to its GBIF page", pid))
    if ("38b4c89f-584c-41bb-bd8f-cd1def33e92f" %in% dl$datasetkey) {
      ok(any(grepl(">Artportalen</a>", tb$Dataset, fixed = TRUE)), sprintf("%s: datasets are shown by title (Artportalen)", pid))
    }
  }))
}

cat("\n=== the context line follows the pair ===\n")
for (pid in cb$pairs) {
  row <- PI[PI$pair_id == pid, ]
  run_section("taxonomic", list(pair = pid, res = "10km"), quote({
    b <- htxt(output$context)
    ok(grepl(sprintf("on %s and on %s", closure_date(row$from_date), closure_date(row$to_date)), b, fixed = TRUE),
       sprintf("%s: names both dates", pid))
    if (row$key_backbone_differs == 1) {
      ok(grepl("Names translated", b, fixed = TRUE), sprintf("%s: names translated", pid))
      rate <- 100 * num(pid, "10km", "pairs_lost") / num(pid, "10km", "pairs_from")
      ok(grepl(sprintf("%.1f %% are gone", rate), b, fixed = TRUE), sprintf("%s: names the share gone (%.1f %%)", pid, rate))
      routed <- num(pid, "10km", "col_route_keys")
      if (!is.na(routed) && routed > 0) {
        ok(grepl(sprintf("%s names", comma(routed)), b, fixed = TRUE), sprintf("%s: how many names were translated (%s)", pid, comma(routed)))
        ok(grepl(sprintf("%s hybrids left out", comma(num(pid, "10km", "hybrids_left_out"))), b, fixed = TRUE),
           sprintf("%s: how many hybrids were left out", pid))
      }
    } else {
      ok(grepl("Same method at both dates", b, fixed = TRUE), sprintf("%s: same method", pid))
    }
    has_note <- any(vapply(NOTES, function(n) n$timepoint %in% c(row$from_date, row$to_date), TRUE))
    ok(grepl("lacks", b, fixed = TRUE) == has_note,
       sprintf("%s: the missing-datasets line %s", pid, if (has_note) "is there" else "is not there"))
  }))
}

cat("\n=== a pair across regimes gets the method warning and caveats ===\n")
X <- PI$pair_id[1]
closure_pair_index$regime_boundary[closure_pair_index$pair_id == X] <- 1
run_section("temporal", list(pair = X, res = "10km"), quote({
  b <- htxt(output$context)
  ok(grepl("Two different kinds of GBIF data", b, fixed = TRUE), "a cross-regime pair gets the method warning")
  ok(grepl("50 km is the safer choice", b, fixed = TRUE), "and the advice on cell size")
  ok(grepl("cannot tell new data from old", htxt(output$periods_note), fixed = TRUE), "the age chart's note warns too")
}))
run_card(list(pair = X), quote({
  for (nm in c("tile_gained", "tile_cells")) {
    h <- output[[nm]]; if (is.list(h) && !is.null(h$html)) h <- h$html
    ok(grepl("Caveat:", paste(as.character(h), collapse = " "), fixed = TRUE), sprintf("card %s carries a caveat", nm))
  }
}))
closure_pair_index$regime_boundary[closure_pair_index$pair_id == X] <- 0
run_card(list(pair = X), quote({
  h <- output$tile_gained; if (is.list(h) && !is.null(h$html)) h <- h$html
  ok(!grepl("Caveat:", paste(as.character(h), collapse = " "), fixed = TRUE), "a like-built pair carries no caveat")
}))

cat(sprintf("\n%d/%d checks passed\n", pass, pass + fail))
if (fail) quit(status = 1)
