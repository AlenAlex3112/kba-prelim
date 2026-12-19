setwd("C:/Users/alena/Desktop/kba-prelim")

library(tidyverse)
library(readxl)
library(sf)
library(jsonlite)
library(openxlsx)

# Builds an HTML map of the change in reporting frequency of each bird species between
# KBA wet season v1 (2015-2020) and v2 (2026), by KBA cell.
#
# Reporting frequency = share of complete checklists in a cell that recorded the species.
# Change = v2 frequency - v1 frequency, shown as +/- % (percentage points).
# Cells shown: those with at least as many complete checklists in v2 as in v1 (complete coverage).
# The partial-coverage view (all cells with checklists in both versions, switchable in the page)
# is commented out below and in the HTML; uncomment the lines marked "partial" to bring it back.
# Only species recorded in both versions.
#
# The page itself is small: the cell grid, the frequencies, the species details and the photos
# are written to site_dir, which is pushed with the project to GitHub, and the page loads them from there
# through jsDelivr. site_dir also gets a copy of the page as index.html (for GitHub Pages).


# Settings --------------------------------------------------------------------

repo_user   <- "AlenAlex3112"
repo_name   <- "kba-prelim"
repo_branch <- "main"
site_dir    <- "site"                                   # folder of the GitHub repo the page loads from
base_url    <- sprintf("https://cdn.jsdelivr.net/gh/%s/%s@%s/%s/", repo_user, repo_name, repo_branch, site_dir)

season      <- "wet"
out_html    <- file.path("output", paste0("kba_atlas_", season, ".html"))

ebd_v1_file  <- paste0("data/kba_ebd_", season, "_v1.rds")
ebd_v2_file  <- paste0("data/kba_ebd_", season, "_v2.rds")
cells_file   <- "kba-v1/Shapefile/Shapefile/KBA.Cells.shp"
districts_file <- "data/kerala_districts.geojson"       # 14 Kerala districts, from OpenStreetMap
image_dir    <- "data/cropped_480x320"                  # <COMMON NAME>.jpg
credits_file <- "data/image-contributors.xlsx"          # COMMON.NAME, SCIENTIFIC.NAME, contributor
soib_file    <- "data/SoIB_2023_main_2025.xlsx"         # Kerala sheet, India sheet as fallback

#categories counted as a record of the species (subspecies groups and domestic forms already
#carry the species name in COMMON.NAME); spuh, slash and hybrid records are left out
species_categories <- c("species", "issf", "domestic", "form")

#species on the page are chosen in curation_file (column `view`, yours to edit); species new to
#it are suggested for the page only if recorded in at least min_cells complete-coverage cells
#(in either version), the others are data deficient
min_cells     <- 5
curation_file <- file.path("data", paste0("species_curation_", season, ".xlsx"))

#eBird names that differ from SoIB (taxonomy changes after SoIB 2023): eBird name = SoIB English name
soib_name_fixes <- c("Little Heron" = "Striated Heron")

#SoIB columns shown in the species panel, with their labels
soib_fields <- c("SoIB 2023 Priority Status"             = "SoIB priority",
                 "SoIB 2023 Long-term Trend Status"      = "Long-term trend",
                 "SoIB 2023 Current Annual Trend Status" = "Current annual trend",
                 "IUCN Category"                         = "IUCN category",
                 "Endemicity"                            = "Endemicity",
                 "Habitat Specialization"                = "Habitat",
                 "Migratory Status within India"         = "Migratory status",
                 "Diet Guild"                            = "Diet",
                 "WPA Schedule"                          = "WPA schedule")


# Data --------------------------------------------------------------------------

ebd_v1 <- readRDS(ebd_v1_file)
ebd_v2 <- readRDS(ebd_v2_file)

#complete checklists and their cell (zero-species checklists are complete lists too)
complete_lists <- function(ebd) {
  ebd %>%
    filter(ALL.SPECIES.REPORTED, !is.na(cell_id)) %>%
    distinct(list_id = SAMPLING.EVENT.IDENTIFIER, cell_id)
}

#one row per species per checklist
species_records <- function(ebd) {
  ebd %>%
    filter(ALL.SPECIES.REPORTED, !is.na(cell_id), CATEGORY %in% species_categories,
           !is.na(COMMON.NAME)) %>%
    distinct(list_id = SAMPLING.EVENT.IDENTIFIER, cell_id, species = COMMON.NAME,
             scientific = SCIENTIFIC.NAME, TAXONOMIC.ORDER)
}

lists_v1 <- complete_lists(ebd_v1)
lists_v2 <- complete_lists(ebd_v2)
rec_v1   <- species_records(ebd_v1)
rec_v2   <- species_records(ebd_v2)

message("Incomplete checklists left out: v1 ",
        n_distinct(ebd_v1$SAMPLING.EVENT.IDENTIFIER) - nrow(lists_v1), ", v2 ",
        n_distinct(ebd_v2$SAMPLING.EVENT.IDENTIFIER) - nrow(lists_v2))

#complete checklists per cell, for cells with checklists in both versions
cell_effort <- inner_join(count(lists_v1, cell_id, name = "n1"),
                          count(lists_v2, cell_id, name = "n2"), by = "cell_id")

#two views of the map, each written to its own folder in site_dir:
#  complete: cells with at least as many checklists in v2 as in v1 (v2 sampling complete)
#  partial:  all cells with checklists in both versions, including cells where v2 has fewer
#            checklists than v1 (still being sampled; the page draws these with a dashed outline)
coverage_cells <- list(complete = cell_effort$cell_id[cell_effort$n2 >= cell_effort$n1]#,
                       # partial  = cell_effort$cell_id
                       )

#species recorded in both versions
common_species <- intersect(rec_v1$species, rec_v2$species)

message(nrow(cell_effort), " cells in both versions: ", length(coverage_cells$complete),
        " with complete v2 coverage, ", nrow(cell_effort) - length(coverage_cells$complete),
        " partial; ", length(common_species), " species in both versions")


# Cells ---------------------------------------------------------------------------

cells <- read_sf(cells_file)

cell_table_all <- cells %>%
  filter(Cell_ID %in% cell_effort$cell_id) %>%
  mutate(xmin = round(map_dbl(geometry, ~ st_bbox(.x)[["xmin"]]), 5),
         ymin = round(map_dbl(geometry, ~ st_bbox(.x)[["ymin"]]), 5)) %>%
  st_drop_geometry() %>%
  select(cell_id = Cell_ID, xmin, ymin) %>%
  left_join(cell_effort, by = "cell_id") %>%
  arrange(ymin, xmin)

#cells of one view, numbered from 0 in the order the page draws them
cell_table_for <- function(cell_ids) {
  cell_table_all %>%
    filter(cell_id %in% cell_ids) %>%
    mutate(index = row_number() - 1)
}

cell_size <- 0.0625


# Species details -------------------------------------------------------------------

slugify <- function(x) str_replace_all(str_to_lower(x), "[^a-z0-9]+", "-") %>% str_remove_all("^-|-$")

species_table <- bind_rows(rec_v1, rec_v2) %>%
  filter(species %in% common_species) %>%
  group_by(species) %>%
  summarise(scientific = first(scientific),
            tax_order  = min(TAXONOMIC.ORDER, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(slug = slugify(species))

#SoIB: matched on eBird English name, then SoIB English name, then scientific name;
#Kerala sheet first, India sheet for species not in the Kerala sheet
soib_sheets <- list(Kerala = read_excel(soib_file, sheet = "Kerala"),
                    India  = read_excel(soib_file, sheet = "India"))

soib_keys <- imap_dfr(soib_sheets, function(sheet, sheet_name) {
  sheet <- mutate(sheet, soib_row = row_number(), soib_sheet = sheet_name)
  bind_rows(transmute(sheet, key = `eBird English Name`,    key_type = 1, soib_sheet, soib_row),
            transmute(sheet, key = `English Name`,          key_type = 2, soib_sheet, soib_row),
            transmute(sheet, key = `eBird Scientific Name`, key_type = 3, soib_sheet, soib_row))
}) %>%
  filter(!is.na(key)) %>%
  mutate(sheet_rank = match(soib_sheet, names(soib_sheets)))

soib_match <- bind_rows(transmute(species_table, species, key = coalesce(unname(soib_name_fixes[species]), species),
                                  name_type = "species"),
                        transmute(species_table, species, key = scientific, name_type = "scientific")) %>%
  inner_join(soib_keys, by = "key", relationship = "many-to-many") %>%
  filter((name_type == "species" & key_type %in% 1:2) | (name_type == "scientific" & key_type == 3)) %>%
  arrange(species, sheet_rank, key_type) %>%
  group_by(species) %>%
  slice(1) %>%
  ungroup() %>%
  select(species, soib_sheet, soib_row)

soib_details <- soib_match %>%
  mutate(details = map2(soib_sheet, soib_row, function(sheet_name, row) {
    values <- soib_sheets[[sheet_name]][row, names(soib_fields)] %>% unlist() %>% as.character()
    keep <- !is.na(values) & values != ""
    set_names(as.list(values[keep]), soib_fields[keep])
  })) %>%
  select(species, soib_sheet, details)

no_soib <- setdiff(species_table$species, soib_match$species)
if (length(no_soib) > 0) {
  warning(length(no_soib), " species not found in SoIB: ", paste(no_soib, collapse = ", "), call. = FALSE)
}

#photo credits and images
credits <- read_excel(credits_file) %>%
  distinct(COMMON.NAME, .keep_all = TRUE) %>%
  select(species = COMMON.NAME, credit = contributor)

species_table <- species_table %>%
  left_join(credits, by = "species") %>%
  left_join(soib_details, by = "species") %>%
  mutate(image_source = file.path(image_dir, paste0(species, ".jpg")),
         has_image    = file.exists(image_source),
         image        = if_else(has_image, paste0("images/", slug, ".jpg"), NA_character_))

no_image <- species_table$species[!species_table$has_image]
if (length(no_image) > 0) {
  warning(length(no_image), " species without an image: ", paste(no_image, collapse = ", "), call. = FALSE)
}


# Reporting frequency per cell ---------------------------------------------------------

#number of checklists with the species, per species per cell (all cells with checklists in both)
detections <- full_join(
  rec_v1 %>% filter(cell_id %in% cell_effort$cell_id, species %in% common_species) %>% count(species, cell_id, name = "d1"),
  rec_v2 %>% filter(cell_id %in% cell_effort$cell_id, species %in% common_species) %>% count(species, cell_id, name = "d2"),
  by = c("species", "cell_id")) %>%
  mutate(across(c(d1, d2), ~ replace_na(.x, 0L)))

#total checklists with the species in complete-coverage cells, so the page can open on a
#well-recorded species
species_table <- species_table %>%
  left_join(detections %>%
              filter(cell_id %in% coverage_cells$complete) %>%
              group_by(species) %>%
              summarise(n_lists = sum(d1 + d2), .groups = "drop"),
            by = "species") %>%
  mutate(n_lists = replace_na(n_lists, 0L)) %>%
  arrange(tax_order)

#state-wide change per species and view: the per-cell change (v2 - v1 reporting frequency, in
#percentage points) averaged over the cells of the view where the species was recorded in
#either version (cells without a record in both are left out, they would only pull it to 0)
state_change <- imap_dfr(coverage_cells, function(cell_ids, view) {
  detections %>%
    filter(cell_id %in% cell_ids) %>%
    inner_join(cell_effort, by = "cell_id") %>%
    mutate(change = 100 * (d2 / n2 - d1 / n1)) %>%
    group_by(species) %>%
    summarise(change = round(mean(change), 1), cells = n(), .groups = "drop") %>%
    mutate(view = view)
})

species_table <- species_table %>%
  left_join(state_change %>%
              group_by(species) %>%
              summarise(state = list(setNames(map2(change, cells, ~ list(change = .x, cells = .y)), view)),
                        .groups = "drop"),
            by = "species")

message("State-wide change (complete cells): ",
        state_change %>% filter(view == "complete") %>%
          summarise(up = sum(change > 0), down = sum(change < 0)) %>%
          glue::glue_data("{up} species up, {down} down"))


# Species curation ---------------------------------------------------------------------

#One row per species recorded in both versions, with its numbers, its SoIB status and a `view`
#column that decides whether it is on the page. The file is yours to curate: on every run the
#numbers are refreshed, but `view` and `notes` are kept as you left them. Species new to the
#file get `view` = `suggested_view`, which is FALSE for data deficient species (recorded in
#fewer than min_cells complete-coverage cells).

complete_cells <- coverage_cells$complete
total_complete <- cell_effort %>% filter(cell_id %in% complete_cells) %>% summarise(n1 = sum(n1), n2 = sum(n2))
pct <- function(x, n) round(100 * x / n, 2)
total_all <- c(v1 = nrow(lists_v1), v2 = nrow(lists_v2))   # every complete checklist with a cell

curation_stats <- species_table %>%
  select(species, scientific, tax_order) %>%
  #complete-coverage cells
  left_join(detections %>%
              filter(cell_id %in% complete_cells) %>%
              inner_join(cell_effort, by = "cell_id") %>%
              mutate(change = 100 * (d2 / n2 - d1 / n1)) %>%
              group_by(species) %>%
              summarise(cells_complete = n(),
                        cells_v1 = sum(d1 > 0), cells_v2 = sum(d2 > 0),
                        cells_both = sum(d1 > 0 & d2 > 0),
                        cells_v1_only = sum(d1 > 0 & d2 == 0), cells_v2_only = sum(d1 == 0 & d2 > 0),
                        lists_v1 = sum(d1), lists_v2 = sum(d2),
                        mean_change = round(mean(change), 1), median_change = round(median(change), 1),
                        cells_up = sum(change > 10), cells_down = sum(change < -10),
                        cells_little = sum(abs(change) <= 10),
                        .groups = "drop"),
            by = "species") %>%
  #all cells with checklists in both versions (complete and partial coverage)
  left_join(detections %>% group_by(species) %>% summarise(cells_in_both_versions = n(), .groups = "drop"),
            by = "species") %>%
  #every complete checklist, in any cell
  left_join(rec_v1 %>% group_by(species) %>% summarise(all_lists_v1 = n_distinct(list_id)), by = "species") %>%
  left_join(rec_v2 %>% group_by(species) %>% summarise(all_lists_v2 = n_distinct(list_id)), by = "species") %>%
  mutate(across(c(cells_complete:cells_little, -mean_change, -median_change, cells_in_both_versions,
                  all_lists_v1, all_lists_v2), ~ replace_na(.x, 0L)),
         freq_v1     = pct(lists_v1, total_complete$n1),
         freq_v2     = pct(lists_v2, total_complete$n2),
         freq_change = round(freq_v2 - freq_v1, 2),
         all_freq_v1 = pct(all_lists_v1, total_all[["v1"]]),
         all_freq_v2 = pct(all_lists_v2, total_all[["v2"]]),
         suggested_view = cells_complete >= min_cells,
         reason = case_when(cells_complete == 0       ~ "No records in complete-coverage cells",
                            cells_complete < min_cells ~ paste0("Data deficient: recorded in ", cells_complete,
                                                                " of ", length(complete_cells), " complete-coverage cells"),
                            TRUE                       ~ "")) %>%
  #SoIB status and photo
  left_join(species_table %>%
              transmute(species,
                        soib_priority = map_chr(details, ~ .x[["SoIB priority"]] %||% NA_character_),
                        long_term_trend = map_chr(details, ~ .x[["Long-term trend"]] %||% NA_character_),
                        current_trend = map_chr(details, ~ .x[["Current annual trend"]] %||% NA_character_),
                        iucn = map_chr(details, ~ .x[["IUCN category"]] %||% NA_character_),
                        endemicity = map_chr(details, ~ .x[["Endemicity"]] %||% NA_character_),
                        habitat = map_chr(details, ~ .x[["Habitat"]] %||% NA_character_),
                        migratory_status = map_chr(details, ~ .x[["Migratory status"]] %||% NA_character_),
                        soib_source = soib_sheet, photo = has_image, photo_credit = credit),
            by = "species") %>%
  arrange(tax_order)

#your choices from the last run
read_logical <- function(x) as.logical(toupper(trimws(as.character(x))))
curated <- if (file.exists(curation_file)) {
  read_excel(curation_file, sheet = "Species") %>%
    transmute(species, view = read_logical(view), notes = as.character(notes)) %>%
    filter(!is.na(species))
} else tibble(species = character(), view = logical(), notes = character())

curation <- curation_stats %>%
  left_join(curated, by = "species") %>%
  mutate(new_species = !species %in% curated$species,
         view = if_else(is.na(view), suggested_view, view),
         notes = replace_na(notes, "")) %>%
  relocate(species, scientific, view, suggested_view, reason, notes, .before = 1) %>%
  relocate(new_species, tax_order, .after = last_col())

curation_notes <- tibble(
  column = c("view", "suggested_view", "reason", "notes",
             "cells_complete", "cells_v1 / cells_v2", "cells_both / cells_v1_only / cells_v2_only",
             "lists_v1 / lists_v2", "freq_v1 / freq_v2 / freq_change",
             "mean_change / median_change", "cells_up / cells_down / cells_little",
             "cells_in_both_versions", "all_lists_v1 / all_lists_v2", "all_freq_v1 / all_freq_v2",
             "soib_priority ... migratory_status", "soib_source", "photo / photo_credit",
             "new_species", "tax_order"),
  meaning = c("TRUE: on the page; FALSE: left out. Edit this column; your values are kept on the next run",
              paste0("TRUE if recorded in at least ", min_cells, " complete-coverage cells (min_cells in kba-atlas.R)"),
              "Why suggested_view is FALSE",
              "Your notes; kept on the next run",
              paste0("Complete-coverage cells (v2 checklists >= v1; ", length(complete_cells),
                     " cells) where the species was recorded in either version"),
              "Complete-coverage cells with a record in v1 / v2",
              "Complete-coverage cells with a record in both versions / only v1 / only v2",
              "Complete checklists with the species in complete-coverage cells",
              paste0("Pooled reporting frequency (%) in complete-coverage cells (", total_complete$n1, " v1 and ",
                     total_complete$n2, " v2 checklists), and v2 - v1 in percentage points"),
              "Mean (the Kerala average on the page) and median of the per-cell change, percentage points",
              "Complete-coverage cells with a change above +10, below -10, or within +/-10 percentage points",
              "Cells with checklists in both versions (complete and partial coverage) with a record",
              "Complete checklists with the species anywhere (all cells)",
              paste0("Reporting frequency (%) over all complete checklists (", total_all[["v1"]], " v1 and ",
                     total_all[["v2"]], " v2)"),
              "State of India's Birds 2023 status",
              "SoIB sheet used: Kerala, or India for species not assessed for Kerala",
              "Photo available for the page / photographer",
              "TRUE if the species was not in the file before this run (view set to suggested_view)",
              "eBird taxonomic order"))

write_curation <- function() {
  wb <- createWorkbook()
  addWorksheet(wb, "Species")
  writeData(wb, "Species", curation, headerStyle = createStyle(textDecoration = "bold", fgFill = "#D9D9D9",
                                                                border = "bottom"), withFilter = TRUE)
  freezePane(wb, "Species", firstRow = TRUE, firstCol = TRUE)
  setColWidths(wb, "Species", cols = seq_along(curation), widths = "auto")
  setColWidths(wb, "Species", cols = match(c("species", "scientific", "reason", "notes"), names(curation)),
               widths = c(28, 30, 50, 30))
  view_col <- match("view", names(curation))
  addStyle(wb, "Species", createStyle(fgFill = "#FFC7CE"), rows = which(!curation$view) + 1, cols = view_col)
  addStyle(wb, "Species", createStyle(fgFill = "#C6EFCE"), rows = which(curation$view) + 1, cols = view_col)
  dataValidation(wb, "Species", cols = view_col, rows = 2:(nrow(curation) + 1), type = "list",
                 value = "\"TRUE,FALSE\"")
  addWorksheet(wb, "Notes")
  writeData(wb, "Notes", curation_notes, headerStyle = createStyle(textDecoration = "bold", fgFill = "#D9D9D9"))
  setColWidths(wb, "Notes", cols = 1:2, widths = c(44, 120))
  saveWorkbook(wb, curation_file, overwrite = TRUE)
}
tryCatch(write_curation(),
         error = function(e) warning("Could not update ", curation_file, " (open in Excel?): ",
                                     conditionMessage(e), call. = FALSE))

#the page shows the species with view = TRUE
hidden <- curation %>% filter(!view)
species_table <- species_table %>% filter(species %in% curation$species[curation$view])
detections    <- detections %>% filter(species %in% species_table$species)

message(curation_file, ": ", nrow(curation), " species, ", nrow(species_table), " on the page, ",
        nrow(hidden), " left out (", sum(!curation$suggested_view), " data deficient); ",
        sum(curation$new_species), " new to the file")


# Write the site folder ----------------------------------------------------------------

#no stale files from an earlier run (freq/ and cells.json were used before the two views)
#(partial/ is removed too while the partial view is switched off)
unlink(file.path(site_dir, c("freq", "cells.json", "partial", names(coverage_cells))), recursive = TRUE)
dir.create(file.path(site_dir, "images"), recursive = TRUE, showWarnings = FALSE)

#per view, in site_dir/<view>/:
#  cells.json        [cell_id, xmin, ymin, complete lists v1, complete lists v2], in index order
#  freq/<slug>.json  [cell index, checklists with the species v1, v2], cells with a record only
write_coverage <- function(view, cell_ids) {
  view_dir <- file.path(site_dir, view)
  dir.create(file.path(view_dir, "freq"), recursive = TRUE, showWarnings = FALSE)

  cell_table <- cell_table_for(cell_ids)
  write_json(list(size  = cell_size,
                  cells = pmap(select(cell_table, cell_id, xmin, ymin, n1, n2), function(...) unname(list(...)))),
             file.path(view_dir, "cells.json"), auto_unbox = TRUE, digits = NA)

  view_detections <- detections %>%
    inner_join(select(cell_table, cell_id, index), by = "cell_id")
  walk(split(view_detections, view_detections$species), function(d) {
    write_json(list(c = pmap(select(d, index, d1, d2), function(...) unname(list(...)))),
               file.path(view_dir, "freq", paste0(slugify(d$species[1]), ".json")), auto_unbox = TRUE)
  })

  message(view, ": ", nrow(cell_table), " cells, ", n_distinct(view_detections$species),
          " species with records")
}

iwalk(coverage_cells, ~ write_coverage(.y, .x))

#species list with photo credit and SoIB details, in taxonomic order
write_json(pmap(species_table, function(species, scientific, slug, credit, soib_sheet, details,
                                        image, n_lists, state, ...) {
             list(name = species, sci = scientific, slug = slug, image = image, credit = credit,
                  n = n_lists, soib_sheet = soib_sheet, soib = details %||% NULL,
                  state = state %||% NULL)
           }),
           file.path(site_dir, "species.json"), auto_unbox = TRUE, null = "null", na = "null")

#district boundaries for the map, simplified so the file stays small (no names: no labels on the map)
sf_use_s2(FALSE)
districts <- read_sf(districts_file) %>%
  {suppressWarnings(st_simplify(., dTolerance = 0.002, preserveTopology = TRUE))} %>%
  select(geometry)
districts_json <- file.path(site_dir, "districts.json")
unlink(districts_json)
suppressWarnings(st_write(districts, districts_json, driver = "GeoJSON", quiet = TRUE,
                          layer_options = c("COORDINATE_PRECISION=4", "RFC7946=YES")))

#the map is locked to Kerala: the districts and every cell, whichever is larger
kerala_bbox <- st_bbox(districts)
kerala_bounds <- list(c(min(kerala_bbox[["ymin"]], cell_table_all$ymin), min(kerala_bbox[["xmin"]], cell_table_all$xmin)),
                      c(max(kerala_bbox[["ymax"]], cell_table_all$ymin + cell_size),
                        max(kerala_bbox[["xmax"]], cell_table_all$xmin + cell_size)))

#photos of the species in the page only (and none left over from species no longer on it)
old_images <- setdiff(list.files(file.path(site_dir, "images")), basename(species_table$image))
invisible(file.remove(file.path(site_dir, "images", old_images)))
invisible(file.copy(species_table$image_source[species_table$has_image],
                    file.path(site_dir, species_table$image[species_table$has_image]), overwrite = TRUE))

#period labels for the page
period_label <- function(ebd) {
  years <- range(lubridate::year(ebd$OBSERVATION.DATE), na.rm = TRUE)
  if (years[1] == years[2]) as.character(years[1]) else paste0(years[1], "\u2013", years[2])
}
#"last updated" = when this page was built; the data date is when data-source.R last pulled eBird
ist <- function(t) format(t, "%d %b %Y, %H:%M IST", tz = "Asia/Kolkata")
labels <- list(v1 = period_label(ebd_v1), v2 = period_label(ebd_v2), season = str_to_title(season),
               min_cells = min_cells, n_hidden = nrow(hidden), n_dd = sum(!curation$suggested_view),
               updated = ist(Sys.time()), data_pulled = ist(max(file.mtime(c(ebd_v1_file, ebd_v2_file)))))


# HTML ---------------------------------------------------------------------------------

html_template <- r"---(<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>KBA Kerala Atlas</title>
<link rel="stylesheet" href="https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.css">
<script src="https://cdnjs.cloudflare.com/ajax/libs/leaflet/1.9.4/leaflet.min.js"></script>
<style>
  :root {
    --bg: #ffffff; --panel: #f7f7f5; --text: #1f1f1f; --muted: #666666; --line: #dddddd;
    --accent: #1b64be; --hover: #eaf2fc;
  }
  @media (prefers-color-scheme: dark) {
    :root:not([data-theme="light"]) {
      --bg: #191919; --panel: #222222; --text: #eeeeee; --muted: #a8a8a8; --line: #3a3a3a;
      --accent: #84b9f3; --hover: #24334a;
    }
  }
  :root[data-theme="dark"] {
    --bg: #191919; --panel: #222222; --text: #eeeeee; --muted: #a8a8a8; --line: #3a3a3a;
    --accent: #84b9f3; --hover: #24334a;
  }
  * { box-sizing: border-box; }
  html, body { margin: 0; height: 100%; background: var(--bg); color: var(--text);
               font: 14px/1.4 system-ui, -apple-system, "Segoe UI", Roboto, sans-serif; }
  .app { display: flex; height: 100vh; height: 100dvh; }
  .map-wrap { flex: 1; display: flex; flex-direction: column; min-width: 0; }
  header { padding: 10px 16px; border-bottom: 1px solid var(--line); display: flex; gap: 12px;
           align-items: flex-start; }
  .head-text { flex: 1; min-width: 0; }
  .about-btn { flex: none; font: inherit; font-size: 13px; padding: 5px 12px; margin-top: 2px; color: var(--text);
               background: var(--bg); border: 1px solid var(--line); border-radius: 6px; cursor: pointer; }
  .about-btn:hover { background: var(--hover); }
  dialog.about { max-width: 560px; width: calc(100% - 32px); max-height: calc(100% - 32px); padding: 20px 22px;
                 color: var(--text); background: var(--bg); border: 1px solid var(--line); border-radius: 10px;
                 box-shadow: 0 8px 30px rgba(0,0,0,0.35); }
  dialog.about::backdrop { background: rgba(0,0,0,0.45); }
  dialog.about h2 { margin: 0 0 10px; font-size: 18px; }
  dialog.about p, dialog.about li { font-size: 13.5px; line-height: 1.5; }
  dialog.about ul { padding-left: 18px; margin: 8px 0; }
  .warning { margin: 12px 0; padding: 10px 12px; border-radius: 8px; font-size: 13.5px; line-height: 1.5;
             background: #fff4d6; color: #5c4200; border: 1px solid #e8c25a; }
  .warning b { color: #4a3500; }
  .about-close { display: block; margin: 14px 0 0 auto; font: inherit; padding: 6px 16px; color: var(--bg);
                 background: var(--accent); border: 0; border-radius: 6px; cursor: pointer; }
  header h1 { margin: 0; font-size: 17px; }
  .disclaimer { margin: 6px 0 0; padding: 4px 8px; border-radius: 6px; font-size: 12px; line-height: 1.4;
                background: #fff4d6; color: #5c4200; border: 1px solid #e8c25a; }
  .disclaimer b { color: #4a3500; }
  .updated { margin: 4px 0 0; font-size: 11.5px; color: var(--muted); }
  header p { margin: 2px 0 0; color: var(--muted); font-size: 13px; }
  /* partial coverage switch (off)
  .coverage { display: inline-flex; margin-top: 8px; border: 1px solid var(--line); border-radius: 6px;
              overflow: hidden; }
  .coverage button { font: inherit; font-size: 13px; padding: 5px 12px; background: var(--bg);
                     color: var(--text); border: 0; cursor: pointer; }
  .coverage button + button { border-left: 1px solid var(--line); }
  .coverage button:hover { background: var(--hover); }
  .coverage button[aria-pressed="true"] { background: var(--accent); color: var(--bg); }
  */
  #map { flex: 1; background: #f0f0ee; }
  aside { width: 380px; border-left: 1px solid var(--line); background: var(--panel);
          display: flex; flex-direction: column; min-height: 0; }
  .search { padding: 12px 16px 8px; display: flex; gap: 6px; }
  .search input { flex: 1; min-width: 0; }
  .step { flex: none; width: 36px; font: inherit; font-size: 20px; line-height: 1; color: var(--text);
          background: var(--bg); border: 1px solid var(--line); border-radius: 6px; cursor: pointer; }
  .step:hover { background: var(--hover); }
  .step:focus-visible { outline: 2px solid var(--accent); outline-offset: 1px; }
  .step-hint { font-size: 11px; color: var(--muted); padding: 0 16px 6px; }
  .search input { width: 100%; padding: 8px 10px; font: inherit; color: var(--text);
                  background: var(--bg); border: 1px solid var(--line); border-radius: 6px; }
  #list { list-style: none; margin: 0; padding: 0 8px; height: 180px; overflow-y: auto;
          border-bottom: 1px solid var(--line); position: relative; }
  #list li { padding: 5px 8px; border-radius: 4px; cursor: pointer; }
  #list li:hover { background: var(--hover); }
  #list li.active { background: var(--accent); color: var(--bg); }
  #list li.empty { color: var(--muted); cursor: default; }
  .card { flex: 1; overflow-y: auto; padding: 16px; }
  .photo { width: 100%; aspect-ratio: 3 / 2; border-radius: 6px; background: var(--line);
           object-fit: cover; display: block; }
  .no-photo { display: flex; align-items: center; justify-content: center; color: var(--muted); }
  .credit { font-size: 12px; color: var(--muted); margin: 4px 0 12px; }
  .card h2 { margin: 0; font-size: 20px; }
  .sci { margin: 2px 0 14px; font-style: italic; color: var(--muted); }
  table.soib { width: 100%; border-collapse: collapse; font-size: 13px; }
  table.soib th { text-align: left; font-weight: normal; color: var(--muted); padding: 5px 8px 5px 0;
                  width: 45%; vertical-align: top; }
  table.soib td { padding: 5px 0; }
  table.soib tr + tr { border-top: 1px solid var(--line); }
  .source { font-size: 12px; color: var(--muted); margin-top: 8px; }
  .legend { background: rgba(255,255,255,0.94); color: #1f1f1f; padding: 8px 10px; border-radius: 6px;
            font-size: 12px; line-height: 1.5; box-shadow: 0 1px 4px rgba(0,0,0,0.2); }
  .legend b { display: block; margin-bottom: 4px; }
  .legend i { display: inline-block; width: 14px; height: 14px; margin-right: 6px; vertical-align: -2px;
              border: 1px solid #9a9a9a; }
  .legend-toggle { display: none; font: inherit; font-weight: 600; color: #1f1f1f; background: none;
                   border: 0; padding: 2px 0; cursor: pointer; }
  .state { background: rgba(255,255,255,0.95); color: #1f1f1f; padding: 8px 12px; border-radius: 8px;
           box-shadow: 0 1px 6px rgba(0,0,0,0.25); text-align: center; min-width: 150px; }
  .state .state-label { font-size: 11px; text-transform: uppercase; letter-spacing: 0.04em; color: #555; }
  .state .state-value { display: inline-block; margin: 4px 0 2px; padding: 2px 12px; border-radius: 6px;
                        font-size: 26px; font-weight: 700; line-height: 1.25; }
  .state .state-note { font-size: 11px; color: #555; }
  .card .state-card { display: flex; align-items: center; gap: 12px; margin: 0 0 14px; padding: 10px 12px;
                      border: 1px solid var(--line); border-radius: 8px; background: var(--bg); }
  .card .state-card .state-value { font-size: 24px; font-weight: 700; padding: 2px 10px; border-radius: 6px;
                                   white-space: nowrap; }
  .card .state-card .state-text { font-size: 12px; color: var(--muted); line-height: 1.35; }
  .card .state-card .state-text b { color: var(--text); font-size: 13px; }
  .leaflet-tooltip, .leaflet-popup-content { font-size: 12px; line-height: 1.45; }
  .leaflet-popup-content { margin: 10px 14px; }
  /* Kerala average as a strip above the map, used on phones instead of the box on the map */
  .state-bar { display: none; }
  html { -webkit-text-size-adjust: 100%; text-size-adjust: 100%; }
  button, #list li, .leaflet-control a { touch-action: manipulation; }   /* no double-tap zoom delay */

  /* tablets: narrower species panel */
  @media (max-width: 1024px) { aside { width: 320px; } }

  /* phones: header, species search (stays on top), map, species card, one under the other */
  @media (max-width: 760px) {
    html, body { height: auto; }
    .app { flex-direction: column; height: auto; }
    .map-wrap, aside { display: contents; }
    header { order: 1; padding: 10px 16px 8px; border-bottom: 0; }
    header h1 { font-size: 16px; }
    header p { font-size: 12px; }
    .disclaimer { font-size: 11.5px; }
    /* partial coverage switch (off)
    .coverage { display: flex; }
    .coverage button { flex: 1; padding: 8px 6px; }
    */
    .search { order: 2; position: sticky; top: 0; z-index: 1001; background: var(--panel);
              padding: 8px 16px; border-top: 1px solid var(--line); border-bottom: 1px solid var(--line); }
    .search input { font-size: 16px; padding: 10px 12px; }   /* 16px stops iOS zooming in */
    .step { width: 44px; font-size: 24px; }
    .step-hint { display: none; }
    #list { order: 3; display: none; height: auto; max-height: 45vh; background: var(--panel);
            position: sticky; top: 61px; z-index: 1001; box-shadow: 0 4px 8px rgba(0,0,0,0.15); }
    .app.picking #list { display: block; }
    #list li { padding: 11px 8px; }
    .state-bar { order: 4; display: flex; align-items: center; gap: 10px; padding: 8px 16px;
                 background: var(--panel); border-bottom: 1px solid var(--line); font-size: 12px;
                 color: var(--muted); line-height: 1.3; }
    .state-bar b { color: var(--text); font-size: 13px; }
    .state-bar .state-value { font-size: 20px; font-weight: 700; padding: 1px 10px; border-radius: 6px;
                              white-space: nowrap; }
    .leaflet-control.state { display: none; }          /* the strip above the map shows it */
    #map { order: 5; flex: none; height: 62vh; height: 62svh; min-height: 320px; }
    .leaflet-touch .leaflet-bar a { width: 36px; height: 36px; line-height: 36px; font-size: 20px; }
    .leaflet-popup-content { margin: 10px 12px; font-size: 13px; }
    .leaflet-control-attribution { font-size: 9px; }   /* one line, clear of the legend button */
    .card { order: 6; flex: none; overflow: visible; background: var(--panel);
            border-top: 1px solid var(--line); padding: 16px 16px 24px; }
    .card h2 { font-size: 18px; }
    .legend { font-size: 11px; padding: 6px 8px; }
    .legend-toggle { display: block; }
    .legend b { display: none; }
    .legend .legend-body { display: none; margin-top: 4px; }
    .legend.open .legend-body { display: block; }
  }

  /* phones on their side: drop the subtitle and give the map most of the screen */
  @media (max-width: 760px) and (max-height: 500px) {
    header p { display: none; }
    #map { height: 85vh; height: 85svh; min-height: 240px; }
  }
</style>
</head>
<body>
<div class="app">
  <div class="map-wrap">
    <header>
      <div class="head-text">
        <h1 id="title">Change in reporting frequency</h1>
        <p id="subtitle"></p>
        <div class="disclaimer" role="note"><b>Preliminary:</b> the time difference between the two
          sampling efforts is not accounted for; trends might change in future versions of this summary.</div>
        <div class="updated">Last updated: <span class="lbl-updated"></span></div>
      </div>
      <button class="about-btn" id="about-btn" type="button" aria-haspopup="dialog">About</button>
      <!-- partial coverage switch (off)
      <div class="coverage" role="group" aria-label="Cells shown">
        <button type="button" data-view="complete" aria-pressed="true">Complete coverage</button>
        <button type="button" data-view="partial" aria-pressed="false">Partial coverage</button>
      </div>
      -->
    </header>
    <div class="state-bar" id="state-bar"></div>
    <div id="map"></div>
  </div>
  <aside>
    <div class="search">
      <button class="step" id="prev" type="button" aria-label="Previous species" title="Previous species (←)">&lsaquo;</button>
      <input id="search" type="search" placeholder="Search species" autocomplete="off">
      <button class="step" id="next" type="button" aria-label="Next species" title="Next species (→)">&rsaquo;</button>
    </div>
    <div class="step-hint">&lsaquo; &rsaquo; or the arrow keys go to the previous or next species</div>
    <ul id="list"></ul>
    <div class="card" id="card"></div>
  </aside>
</div>
<dialog class="about" id="about" aria-labelledby="about-title">
  <h2 id="about-title">About this map</h2>
  <div class="warning" role="note">
    <b>Preliminary analysis.</b> The time difference between the two sampling efforts
    (v1: <span class="lbl-v1"></span>, v2: <span class="lbl-v2"></span>) is not accounted for in this
    preliminary analysis, and the trends might change in future versions of this summary.
  </div>
  <p>The map shows how often each species was reported in each Kerala Bird Atlas cell in the
     <span class="lbl-season"></span> season, comparing the first atlas (v1) with the current survey (v2).</p>
  <ul>
    <li><b>Reporting frequency</b>: the share of complete checklists in a cell that recorded the species.</li>
    <li><b>Change</b>: v2 reporting frequency minus v1, in percentage points.</li>
    <li><b>Cells shown</b>: only cells where v2 has at least as many complete checklists as v1. Cells still being sampled are left out.</li>
    <li><b>Kerala average change</b>: the change averaged over the cells where the species was recorded in either version.</li>
    <li><b>Species left out</b>: <span class="lbl-nhidden"></span> species, mostly data deficient ones
        recorded in fewer than <span class="lbl-min"></span> of the cells shown. They will be added as v2 data comes in.</li>
  </ul>
  <p style="color:var(--muted);font-size:12px">Last updated: <span class="lbl-updated"></span>
     (eBird data pulled <span class="lbl-pulled"></span>).<br>Data: eBird checklists from the Kerala Bird Atlas. Species status: State of India's Birds 2023.
     District boundaries: &copy; OpenStreetMap contributors.</p>
  <button class="about-close" type="button">Close</button>
</dialog>
<script>
const BASE = "__BASE_URL__";
const LABELS = __LABELS__;
const KERALA = L.latLngBounds(__KERALA_BOUNDS__);   // [[south, west], [north, east]]

// change in percentage points (v2 - v1); decreases red, increases blue, little change grey
const BINS = [
  { max: -50,      color: "#b8292a", label: "\u221250% or more" },
  { max: -25,      color: "#ec4647", label: "\u221225% to \u221250%" },
  { max: -10,      color: "#f4a3a3", label: "\u221210% to \u221225%" },
  { max:  10,      color: "#d9d9d9", label: "Little change (\u00b110%)" },
  { max:  25,      color: "#9dc8f7", label: "+10% to +25%" },
  { max:  50,      color: "#338ced", label: "+25% to +50%" },
  { max: Infinity, color: "#1757ac", label: "+50% or more" }
];
const NOT_RECORDED = "#ffffff";
const binFor = d => BINS.find(b => d <= b.max) || BINS[BINS.length - 1];

// two views, each with its own files in BASE/<view>/: cells.json and freq/<species>.json
const VIEWS = {
  complete: n => `${n} cells where v2 has at least as many checklists as v1.`
  // partial:  n => `${n} cells surveyed in both versions; dashed cells have fewer v2 checklists than v1 (still being sampled).`
};
const partialCell = (n1, n2) => n2 < n1;

const isPhone = () => window.matchMedia("(max-width: 760px)").matches;

// locked to Kerala: no zooming out past the whole state, no panning away from it
const map = L.map("map", { zoomSnap: 0.25, maxBounds: KERALA.pad(0.04), maxBoundsViscosity: 1.0 });
const fitPadding = () => (isPhone() ? [8, 8] : [20, 20]);
function lockToKerala() {
  map.setMinZoom(map.getBoundsZoom(KERALA, false, L.point(fitPadding()).multiplyBy(2)));
}
map.fitBounds(KERALA, { padding: fitPadding() });
lockToKerala();
map.on("resize", lockToKerala);   // window resized or phone rotated

// district boundaries, drawn above the cells and not clickable
map.createPane("districts");
map.getPane("districts").style.zIndex = 450;
map.getPane("districts").style.pointerEvents = "none";
L.tileLayer("https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}", {
  maxZoom: 16, attribution: "&copy; Esri, HERE, Garmin, &copy; OpenStreetMap contributors"
}).addTo(map);
fetch(BASE + "districts.json").then(r => r.json()).then(g =>
  L.geoJSON(g, { pane: "districts", interactive: false,
                 style: { color: "#3d3d3d", weight: 1.3, opacity: 0.8, fill: false } }).addTo(map))
  .catch(() => {});   // the map works without them

const noHover = window.matchMedia("(hover: none)").matches;   // touch screens: tap a cell for details

// legend; on phones it folds into a "Legend" button
const legend = L.control({ position: "bottomleft" });
legend.onAdd = () => {
  const div = L.DomUtil.create("div", "legend");
  div.innerHTML = '<button class="legend-toggle" type="button" aria-expanded="false">Legend ▴</button>' +
    "<b>Change in reporting frequency</b>" +
    '<div class="legend-body">' +
    BINS.slice().reverse().map(b => `<i style="background:${b.color}"></i>${b.label}`).join("<br>") +
    `<br><i style="background:${NOT_RECORDED}"></i>Not recorded in either` +
    // partial: '<span class="legend-partial"><br><i style="background:#fff;border:1.5px dashed #555"></i>v2 still being sampled</span>' +
    "</div>";
  const toggle = div.querySelector(".legend-toggle");
  toggle.onclick = () => {
    const open = div.classList.toggle("open");
    toggle.setAttribute("aria-expanded", open);
    toggle.textContent = open ? "Legend ▾" : "Legend ▴";
  };
  L.DomEvent.disableClickPropagation(div);
  return div;
};
legend.addTo(map);

// state-wide change of the species shown, on the map
const stateBox = L.control({ position: "topright" });
stateBox.onAdd = () => {
  const div = L.DomUtil.create("div", "state");
  L.DomEvent.disableClickPropagation(div);
  return div;
};
stateBox.addTo(map);

// the bin colour as a badge, with text that stays readable on it
const darkBins = ["#b8292a", "#ec4647", "#338ced", "#1757ac"];
function badgeStyle(d) {
  const c = binFor(d).color;
  return `background:${c};color:${darkBins.includes(c) ? "#ffffff" : "#1f1f1f"}`;
}
function stateFor(sp) { return sp.state && sp.state[view]; }

function showState(sp) {
  const st = stateFor(sp), box = stateBox.getContainer();
  box.innerHTML = st
    ? `<div class="state-label">Kerala average change</div>` +
      `<div class="state-value" style="${badgeStyle(st.change)}">${signed(st.change)}</div>` +
      `<div class="state-note">mean over ${st.cells} cell${st.cells === 1 ? "" : "s"} with records</div>`
    : `<div class="state-label">Kerala average change</div><div class="state-note">No records in these cells yet</div>`;
  document.getElementById("state-bar").innerHTML = st
    ? `<span class="state-value" style="${badgeStyle(st.change)}">${signed(st.change)}</span>` +
      `<span><b>Kerala average change</b><br>mean over ${st.cells} cell${st.cells === 1 ? "" : "s"} with records</span>`
    : `<span><b>Kerala average change</b><br>No records in these cells yet</span>`;
}

let view = "complete";   // partial: location.hash === "#partial" ? "partial" : "complete";
let cells = [], rects = [], species = [], current = null;
const cellLayer = L.layerGroup().addTo(map);
const viewCache = {}, freqCache = {};
const pct = x => `${Math.round(x)}%`;
const signed = x => { const r = Math.round(x); return (r > 0 ? "+" : r < 0 ? "\u2212" : "\u00b1") + `${Math.abs(r)}%`; };

function drawCells(size) {
  cellLayer.clearLayers();
  rects = cells.map(([id, x, y, n1, n2]) => {
    const partial = partialCell(n1, n2);
    return L.rectangle([[y, x], [y + size, x + size]], {
      weight: partial ? 1.2 : 0.5, color: partial ? "#555555" : "#8a8a8a", dashArray: partial ? "3 3" : null,
      fillColor: NOT_RECORDED, fillOpacity: 0.85
    }).addTo(cellLayer);
  });
}

// switches between complete and partial coverage, keeping the species and the map position
async function loadView(v) {
  if (!viewCache[v]) viewCache[v] = await fetch(`${BASE}${v}/cells.json`).then(r => r.json());
  view = v;
  cells = viewCache[v].cells;
  drawCells(viewCache[v].size);
  document.getElementById("subtitle").textContent =
    `${LABELS.season} season, v1 (${LABELS.v1}) to v2 (${LABELS.v2}). ${VIEWS[v](cells.length)}`;
  /* partial coverage switch (off)
  document.querySelectorAll(".coverage button").forEach(b =>
    b.setAttribute("aria-pressed", b.dataset.view === v));
  document.querySelector(".legend-partial").style.display = v === "partial" ? "" : "none";
  try { history.replaceState(null, "", v === "partial" ? "#partial" : location.pathname + location.search); }
  catch (e) { } // some browsers refuse this for pages opened from disk
  */
  map.closePopup();
  if (current) { showCard(current); showState(current); await colourSpecies(current); }
}

// partial coverage switch (off)
// document.querySelectorAll(".coverage button").forEach(b =>
//   b.addEventListener("click", () => { if (b.dataset.view !== view) loadView(b.dataset.view); }));

function colourCells(freq) {
  const byIndex = new Map(freq.c.map(([i, d1, d2]) => [i, [d1, d2]]));
  cells.forEach(([id, x, y, n1, n2], i) => {
    const hit = byIndex.get(i);
    let fill = NOT_RECORDED, tip;
    if (hit) {
      const f1 = 100 * hit[0] / n1, f2 = 100 * hit[1] / n2, d = f2 - f1;
      fill = binFor(d).color;
      tip = `<b>${signed(d)}</b> change<br>v1: ${pct(f1)} of ${n1} lists<br>v2: ${pct(f2)} of ${n2} lists`;
    } else {
      tip = `Not recorded<br>v1: ${n1} lists, v2: ${n2} lists`;
    }
    if (partialCell(n1, n2)) tip += "<br><i>v2 still being sampled</i>";
    rects[i].setStyle({ fillColor: fill });
    const html = `${tip}<br><span style="color:#777">Cell ${id}</span>`;
    if (noHover) rects[i].unbindPopup().bindPopup(html, { closeButton: false, autoPanPadding: [16, 16] });
    else rects[i].unbindTooltip().bindTooltip(html, { sticky: true });
  });
}

function el(tag, props = {}, text) {
  const e = Object.assign(document.createElement(tag), props);
  if (text !== undefined) e.textContent = text;
  return e;
}

function showCard(sp) {
  const card = document.getElementById("card");
  card.replaceChildren();
  if (sp.image) {
    card.append(el("img", { className: "photo", src: BASE + sp.image, alt: sp.name, loading: "lazy" }));
    card.append(el("div", { className: "credit" }, sp.credit ? `Photo: ${sp.credit}` : ""));
  } else {
    card.append(el("div", { className: "photo no-photo" }, "No photo"));
    card.append(el("div", { className: "credit" }, ""));
  }
  card.append(el("h2", {}, sp.name));
  card.append(el("div", { className: "sci" }, sp.sci));
  const st = stateFor(sp), box = el("div", { className: "state-card" });
  if (st) {
    const value = el("span", { className: "state-value" }, signed(st.change));
    value.style.cssText = badgeStyle(st.change);
    const text = el("div", { className: "state-text" });
    text.append(el("b", {}, "Kerala average change"), el("br"),
      document.createTextNode(`Change in reporting frequency (v2 \u2212 v1) averaged over the ${st.cells} ` +
        `cell${st.cells === 1 ? "" : "s"} where it was recorded in either version`));
    box.append(value, text);
  } else {
    box.append(el("div", { className: "state-text" }, "No records yet in the cells shown, so no Kerala average."));
  }
  card.append(box);
  if (sp.soib) {
    const table = el("table", { className: "soib" });
    Object.entries(sp.soib).forEach(([k, v]) => {
      const tr = el("tr");
      tr.append(el("th", {}, k), el("td", {}, v));
      table.append(tr);
    });
    card.append(table);
    card.append(el("div", { className: "source" },
      `State of India's Birds 2023 (${sp.soib_sheet === "Kerala" ? "Kerala" : "India, not assessed for Kerala"})`));
  } else {
    card.append(el("div", { className: "source" }, "Not in State of India's Birds 2023"));
  }
}

// About panel (a <dialog>: Esc or the Close button shuts it, as does a tap outside it)
const about = document.getElementById("about");
document.querySelectorAll(".lbl-v1").forEach(e => e.textContent = LABELS.v1);
document.querySelectorAll(".lbl-v2").forEach(e => e.textContent = LABELS.v2);
document.querySelectorAll(".lbl-season").forEach(e => e.textContent = LABELS.season.toLowerCase());
document.querySelectorAll(".lbl-min").forEach(e => e.textContent = LABELS.min_cells);
document.querySelectorAll(".lbl-nhidden").forEach(e => e.textContent = LABELS.n_hidden);
document.querySelectorAll(".lbl-updated").forEach(e => e.textContent = LABELS.updated);
document.querySelectorAll(".lbl-pulled").forEach(e => e.textContent = LABELS.data_pulled);
document.getElementById("about-btn").addEventListener("click", () => about.showModal());
about.querySelector(".about-close").addEventListener("click", () => about.close());
about.addEventListener("click", e => { if (e.target === about) about.close(); });

const app = document.querySelector(".app");
const search = document.getElementById("search");
const list = document.getElementById("list");

// scrolls the list (not the page) so the selected species is in view
function scrollListToActive() {
  const li = list.querySelector("li.active");
  if (li) list.scrollTop = li.offsetTop - list.clientHeight / 2 + li.offsetHeight / 2;
}

// previous / next species in the list (taxonomic order), wrapping round at the ends
function step(by) {
  if (!species.length) return;
  const i = species.indexOf(current);
  const sp = species[((i < 0 ? 0 : i + by) + species.length) % species.length];
  app.classList.remove("picking");
  search.value = "";
  selectSpecies(sp);
  scrollListToActive();
}
document.getElementById("prev").addEventListener("click", () => step(-1));
document.getElementById("next").addEventListener("click", () => step(1));
// arrow keys, except while typing in the search box
document.addEventListener("keydown", e => {
  if (e.target === search || e.altKey || e.ctrlKey || e.metaKey) return;
  if (e.key === "ArrowRight") { e.preventDefault(); step(1); }
  if (e.key === "ArrowLeft")  { e.preventDefault(); step(-1); }
});
// phones: swipe the species card left or right
let touchStart = null;
document.getElementById("card").addEventListener("touchstart", e => {
  touchStart = e.touches.length === 1 ? [e.touches[0].clientX, e.touches[0].clientY] : null;
}, { passive: true });
document.getElementById("card").addEventListener("touchend", e => {
  if (!touchStart) return;
  const dx = e.changedTouches[0].clientX - touchStart[0], dy = e.changedTouches[0].clientY - touchStart[1];
  touchStart = null;
  if (Math.abs(dx) > 60 && Math.abs(dx) > 2 * Math.abs(dy)) step(dx < 0 ? 1 : -1);
}, { passive: true });

// picked from the list: on phones close the list and bring the map into view
function pickSpecies(sp) {
  selectSpecies(sp);
  if (isPhone()) {
    app.classList.remove("picking");
    search.value = "";
    search.blur();
    renderList();
    document.getElementById("map").scrollIntoView({ behavior: "smooth", block: "start" });
    map.closePopup();
  }
}

async function selectSpecies(sp) {
  current = sp;
  renderList();
  showCard(sp);
  showState(sp);
  search.placeholder = "Search species";
  document.getElementById("title").textContent = `Change in reporting frequency: ${sp.name}`;
  await colourSpecies(sp);
}

// species with no records in the cells of a view have no file there: all cells "not recorded"
async function colourSpecies(sp) {
  const v = view, key = `${v}/${sp.slug}`;
  if (!freqCache[key]) {
    const r = await fetch(`${BASE}${v}/freq/${sp.slug}.json`);
    freqCache[key] = r.ok ? await r.json() : { c: [] };
  }
  if (current === sp && view === v) colourCells(freqCache[key]);
}

function renderList() {
  const q = search.value.trim().toLowerCase();
  const shown = species.filter(s => !q || s.name.toLowerCase().includes(q) || s.sci.toLowerCase().includes(q));
  list.replaceChildren(...shown.map(s => {
    const li = el("li", { className: s === current ? "active" : "" }, s.name);
    li.onclick = () => pickSpecies(s);
    return li;
  }));
  if (!shown.length) list.append(el("li", { className: "empty" }, "No species found"));
}

search.addEventListener("input", () => { app.classList.add("picking"); renderList(); });
search.addEventListener("focus", () => { app.classList.add("picking"); scrollListToActive(); });
search.addEventListener("keydown", e => {
  if (e.key === "Escape") { app.classList.remove("picking"); search.blur(); }
  if (e.key === "Enter") { const first = list.querySelector("li:not(.empty)"); if (first) first.click(); }
});
// tapping outside the search box and the list closes the list
document.addEventListener("click", e => {
  if (!e.target.closest(".search") && !e.target.closest("#list")) app.classList.remove("picking");
});

Promise.all([loadView(view), fetch(BASE + "species.json").then(r => r.json())])
  .then(([, s]) => {
    // only species with records in the cells shown (the rest stay in species.json for when data comes in)
    species = s.filter(sp => sp.state && sp.state[view]);
    const start = species.reduce((a, b) => (b.n > a.n ? b : a));
    selectSpecies(start);
    scrollListToActive();
  })
  .catch(err => {
    document.getElementById("subtitle").textContent = "Could not load the data: " + err.message;
  });
</script>
</body>
</html>
)---"

write_page <- function(path, base) {
  html <- html_template %>%
    str_replace(fixed("__BASE_URL__"), base) %>%
    str_replace(fixed("__LABELS__"), as.character(toJSON(labels, auto_unbox = TRUE))) %>%
    str_replace(fixed("__KERALA_BOUNDS__"), as.character(toJSON(kerala_bounds, digits = 4)))
  writeLines(html, path, useBytes = TRUE)
}

dir.create(dirname(out_html), recursive = TRUE, showWarnings = FALSE)
#both pages load the data from GitHub through jsDelivr, so they also work when opened as a file
#(a page loading from its own folder is blocked by the browser when opened from disk)
write_page(out_html, base_url)                         # the page to share
write_page(file.path(site_dir, "index.html"), base_url)  # same page, for GitHub Pages

#README for site_dir: written only if it does not exist yet, so edits made to it are kept
if (!file.exists(file.path(site_dir, "README.md"))) writeLines(c(paste0("# ", repo_name),
             "",
             paste0("Data for the KBA Kerala atlas: change in reporting frequency of bird species ",
                    "between wet season v1 (", labels$v1, ") and v2 (", labels$v2, "), by KBA cell."),
             "",
             "- `cells.json`: cells with checklists in both versions: [cell id, west, south, complete lists v1, v2]",
             "- `species.json`: species recorded in both versions, with photo credit and State of India's Birds 2023 details",
             "- `freq/<species>.json`: per cell [cell index, checklists with the species v1, v2]",
             "- `images/`: species photos",
             "",
             "Generated by kba-atlas.R."),
           file.path(site_dir, "README.md"))

message("Wrote ", out_html, " (", round(file.size(out_html) / 1024), " KB) and ", site_dir, "/ (",
        round(sum(file.size(list.files(site_dir, recursive = TRUE, full.names = TRUE))) / 1024^2, 1), " MB)")
