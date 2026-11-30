setwd("C:/Users/alena/Desktop/kba-prelim")

library(tidyverse)
library(googlesheets4)
library(openxlsx)

source("C:/Users/alena/Documents/Work/server_test/private.R")   # provides `con` to the ebd database

source("private-kba.R")   # gs4_email and sheet IDs, kept out of git

gs4_auth(email = gs4_email, cache = TRUE)

#sheets from where data is sourced from

kba_sheet_wet_v2 <- kba_feeder_sheets$wet_v2_old
kba_sheet_wet_v2.1 <- kba_feeder_sheets$wet_v2

# Compares the "Birds Lists" tab of every district between V1 and V2.
#
# Step 1: V1 codes are swapped for the project copy of the checklist.
#   Each V1 code (S123...) is looked up in ebd; from its GROUP.IDENTIFIER we take
#   the checklist in that group submitted by one of the project observer accounts
#   and write that SAMPLING.EVENT.IDENTIFIER into the cell instead. Codes with no
#   group, or no project observer in their group, are left as they are.
#
# Step 2: codes are compared by row (order within the row does not matter):
#   green  = same code in the same row in V1 and V2
#   red    = code in V1 that is missing from V2 (shown on the V1 tab)
#   yellow = code in both versions, but in a different row
#   orange = code new in V2 (shown on the V2 tab)
#
# Output: one workbook per district (tabs V1, V2, Summary) + an overall summary.


# Settings --------------------------------------------------------------------

season <- "wet"
v1_feeder <- kba_sheet_wet_v2
v2_feeder <- kba_sheet_wet_v2.1

tab_name     <- "Birds Lists"
id_pattern   <- "S[0-9]{8,}"
id_cols      <- 3:6     # columns C:F, same area data-source.R reads
id_first_row <- 2

# project observer accounts whose copy of a shared checklist replaces the V1 code
project_observers <- c("obsr785050", "obsr943742", "obsr692727", "obsr10587059",
                       "obsr10171686", "obsr938426", "obsr778167", "obsr639338",
                       "obsr779050", "obsr861314", "obsr10621120", "obsr779737",
                       "obsr778160", "obsr861394")

db_batch_size <- 2000   # V1 codes sent to the database per query

out_dir <- file.path("output", paste0("compare_", season))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

status_fill <- c(same    = "#C6EFCE",   # green
                 removed = "#FFC7CE",   # red
                 moved   = "#FFEB9C",   # yellow
                 new     = "#F8CBAD")   # orange

# if one cell holds several codes with different results, the cell gets the
# colour of the most serious one
status_rank <- c(same = 1, moved = 2, removed = 3, new = 3)


# Reading the sheets ----------------------------------------------------------

# district -> link of its sheet, for the districts marked 1 in the feeder
get_district_links <- function(feeder_id) {
  read_sheet(feeder_id, range = "A:C", col_types = "c") %>%
    filter(.[[2]] == "1") %>%
    transmute(district = .[[1]], link = .[[3]])
}

# every non-empty cell of the tab with its exact row and column
read_tab_cells <- function(link) {
  cells <- range_read_cells(link, sheet = tab_name)
  tibble(row   = cells$row,
         col   = cells$col,
         value = map_chr(cells$cell, ~ .x$formattedValue %||% NA_character_))
}

empty_cells <- tibble(row = integer(), col = integer(), value = character())

in_id_area <- function(cells) {
  cells$col %in% id_cols & cells$row >= id_first_row & !is.na(cells$value)
}

# one row per code per cell, inside the compared area
extract_ids <- function(cells) {
  cells[in_id_area(cells), ] %>%
    mutate(id = str_extract_all(value, id_pattern)) %>%
    select(row, col, id) %>%
    unnest(id) %>%
    distinct()
}


# Swapping V1 codes for the project checklist ---------------------------------

# Looks up the V1 codes in ebd, in batches, and picks the project checklist from
# each code's group. If a group has several project checklists, the code itself
# wins if it is one, then one that appears in V2 (`prefer`), then the lowest code.
lookup_project_lists <- function(list_ids, prefer = character()) {
  observers_sql <- paste(DBI::dbQuoteString(con, project_observers), collapse = ", ")
  sql <- paste0('
    WITH grp AS (
      SELECT DISTINCT e."SAMPLING.EVENT.IDENTIFIER"     AS list_id,
                      NULLIF(e."GROUP.IDENTIFIER", \'\') AS group_id,
                      e."OBSERVER.ID"                   AS own_observer
      FROM ebd e
      JOIN kba_v1_ids k ON e."SAMPLING.EVENT.IDENTIFIER" = k.list_id)
    SELECT DISTINCT g.list_id, g.group_id, g.own_observer,
                    m."SAMPLING.EVENT.IDENTIFIER" AS project_id,
                    m."OBSERVER.ID"               AS project_observer
    FROM grp g
    LEFT JOIN ebd m
      ON m."GROUP.IDENTIFIER" = g.group_id
     AND m."OBSERVER.ID" IN (', observers_sql, ')')

  batches <- split(list_ids, ceiling(seq_along(list_ids) / db_batch_size))

  found <- imap_dfr(batches, function(batch, i) {
    message("Database batch ", i, " of ", length(batches))
    DBI::dbWriteTable(con, "kba_v1_ids", tibble(list_id = batch),
                      temporary = TRUE, overwrite = TRUE)
    on.exit(DBI::dbRemoveTable(con, "kba_v1_ids", temporary = TRUE))
    as_tibble(DBI::dbGetQuery(con, sql))
  })

  chosen <- found %>%
    filter(!is.na(project_id)) %>%
    group_by(list_id) %>%
    mutate(n_candidates = n_distinct(project_id)) %>%
    arrange(desc(project_id == list_id), desc(project_id %in% prefer), project_id,
            .by_group = TRUE) %>%
    slice(1) %>%
    ungroup() %>%
    select(list_id, project_id, project_observer, n_candidates)

  tibble(list_id = list_ids) %>%
    left_join(distinct(found, list_id, group_id, own_observer), by = "list_id") %>%
    left_join(chosen, by = "list_id") %>%
    mutate(n_candidates = replace_na(n_candidates, 0L),
           outcome = case_when(
             !list_id %in% found$list_id                ~ "not found in ebd, kept",
             !is.na(project_id) & project_id != list_id ~ "rewritten",
             own_observer %in% project_observers        ~ "already a project list",
             is.na(group_id)                            ~ "not shared (no group), kept",
             TRUE                                       ~ "no project observer in group, kept"),
           new_id = if_else(outcome == "rewritten", project_id, list_id))
}

# writes the swapped codes into the cell text
rewrite_cells <- function(cells, id_map) {
  area <- in_id_area(cells)
  cells$value[area] <- str_replace_all(cells$value[area], id_pattern,
                                       function(m) coalesce(unname(id_map[m]), m))
  cells
}


# Comparing -------------------------------------------------------------------

# status of each code in `ids` relative to `other`; position = row
classify_ids <- function(ids, other, missing_label) {
  same_row <- other %>% distinct(row, id) %>% mutate(same_row = TRUE)
  ids %>%
    left_join(same_row, by = c("row", "id")) %>%
    mutate(status = case_when(!is.na(same_row)  ~ "same",
                              id %in% other$id  ~ "moved",
                              TRUE              ~ missing_label)) %>%
    select(-same_row)
}

# counts are of distinct codes; a code counts as "same" if any of its rows match
summarise_ids <- function(v1_status, v2_status) {
  u1 <- unique(v1_status$id)
  u2 <- unique(v2_status$id)
  n_union  <- length(union(u1, u2))
  n_shared <- length(intersect(u1, u2))
  n_same   <- n_distinct(v1_status$id[v1_status$status == "same"])
  pct <- function(x) if (n_union == 0) NA_real_ else round(100 * x / n_union, 1)

  tibble(ids_v1         = length(u1),
         v1_rewritten   = n_distinct(v1_status$original_id[v1_status$original_id != v1_status$id]),
         ids_v2         = length(u2),
         ids_total      = n_union,
         same_row       = n_same,
         different_row  = n_shared - n_same,
         removed_in_v2  = length(setdiff(u1, u2)),
         new_in_v2      = length(setdiff(u2, u1)),
         pct_similarity = pct(n_same),      # same code, same row
         pct_shared_ids = pct(n_shared))    # same code, any row
}


# Writing ---------------------------------------------------------------------

# copies the tab cell-for-cell and colours the cells holding codes
write_copy_tab <- function(wb, sheet, cells, id_status, note = NULL) {
  addWorksheet(wb, sheet)

  if (!is.null(note)) {
    writeData(wb, sheet, note)
    return(invisible())
  }
  if (nrow(cells) == 0) return(invisible())

  grid <- matrix(NA_character_, nrow = max(cells$row), ncol = max(cells$col))
  grid[cbind(cells$row, cells$col)] <- cells$value
  writeData(wb, sheet, as.data.frame(grid), colNames = FALSE)

  cell_status <- id_status %>%
    mutate(rank = status_rank[status]) %>%
    group_by(row, col) %>%
    slice_max(rank, n = 1, with_ties = FALSE) %>%
    ungroup()

  for (s in names(status_fill)) {
    hits <- filter(cell_status, status == s)
    if (nrow(hits) > 0) {
      addStyle(wb, sheet, createStyle(fgFill = status_fill[[s]]),
               rows = hits$row, cols = hits$col, gridExpand = FALSE, stack = TRUE)
    }
  }
}

legend <- tibble(
  colour  = c("Green", "Red", "Yellow", "Orange"),
  meaning = c("Same code in the same row in V1 and V2",
              "Code in V1 that is missing from V2 (V1 tab)",
              "Code in both versions but in a different row",
              "Code new in V2 (V2 tab)"),
  status  = c("same", "removed", "moved", "new"))

legend_note <- "V1 codes are replaced by the project observer's copy of the checklist (same GROUP.IDENTIFIER) before comparing."

write_summary_tab <- function(wb, district, summary) {
  addWorksheet(wb, "Summary")
  measures <- summary %>%
    pivot_longer(everything(), names_to = "measure", values_transform = as.character)
  writeData(wb, "Summary", measures)

  legend_row <- nrow(measures) + 3
  writeData(wb, "Summary", select(legend, colour, meaning), startRow = legend_row)
  for (i in seq_len(nrow(legend))) {
    addStyle(wb, "Summary", createStyle(fgFill = status_fill[[legend$status[i]]]),
             rows = legend_row + i, cols = 1)
  }
  writeData(wb, "Summary", legend_note, startRow = legend_row + nrow(legend) + 2)
  setColWidths(wb, "Summary", cols = 1:2, widths = c(18, 50))
}

safe_file_name <- function(x) str_replace_all(x, "[^A-Za-z0-9 _-]", "_")


# Run -------------------------------------------------------------------------

districts <- full_join(get_district_links(v1_feeder) %>% rename(link_v1 = link),
                       get_district_links(v2_feeder) %>% rename(link_v2 = link),
                       by = "district")

read_or_empty <- function(district, link, version) {
  message("Reading ", version, " ", district)
  if (is.na(link)) empty_cells else read_tab_cells(link)
}

districts <- districts %>%
  mutate(cells_v1 = map2(district, link_v1, read_or_empty, version = "V1"),
         cells_v2 = map2(district, link_v2, read_or_empty, version = "V2"))

# one database pass for all V1 codes of all districts
all_ids_v1 <- unique(unlist(map(districts$cells_v1, ~ extract_ids(.x)$id)))
all_ids_v2 <- unique(unlist(map(districts$cells_v2, ~ extract_ids(.x)$id)))

v1_lookup <- lookup_project_lists(all_ids_v1, prefer = all_ids_v2)
id_map    <- set_names(v1_lookup$new_id, v1_lookup$list_id)

print(count(v1_lookup, outcome))

compare_district <- function(district, link_v1, link_v2, cells_v1, cells_v2) {
  message("Comparing ", district)

  ids_v1 <- extract_ids(cells_v1) %>%
    mutate(original_id = id, id = coalesce(unname(id_map[id]), id)) %>%
    distinct(row, col, id, .keep_all = TRUE)
  ids_v2 <- extract_ids(cells_v2) %>%
    mutate(original_id = id)

  v1_status <- classify_ids(ids_v1, ids_v2, "removed")
  v2_status <- classify_ids(ids_v2, ids_v1, "new")
  summary   <- summarise_ids(v1_status, v2_status)

  wb <- createWorkbook()
  write_copy_tab(wb, "V1", rewrite_cells(cells_v1, id_map), v1_status,
                 note = if (is.na(link_v1)) "District not listed in the V1 feeder sheet")
  write_copy_tab(wb, "V2", cells_v2, v2_status,
                 note = if (is.na(link_v2)) "District not listed in the V2 feeder sheet")
  write_summary_tab(wb, district, summary)
  saveWorkbook(wb, file.path(out_dir, paste0(safe_file_name(district), ".xlsx")),
               overwrite = TRUE)

  list(summary = mutate(summary, district = district, .before = 1),
       details = bind_rows(mutate(v1_status, version = "V1"),
                           mutate(v2_status, version = "V2")) %>%
                 mutate(district = district, .before = 1))
}

results <- pmap(select(districts, district, link_v1, link_v2, cells_v1, cells_v2),
                compare_district)

summary_all <- map_dfr(results, "summary")
details_all <- map_dfr(results, "details") %>%
  mutate(cell = paste0(int2col(col), row)) %>%
  select(district, version, id, original_id, cell, row, col, status)

# overall row: totals of the per-district counts
overall <- summary_all %>%
  summarise(across(ids_v1:new_in_v2, sum)) %>%
  mutate(district = "ALL DISTRICTS", .before = 1,
         pct_similarity = round(100 * same_row / ids_total, 1),
         pct_shared_ids = round(100 * (same_row + different_row) / ids_total, 1))

summary_all <- bind_rows(summary_all, overall)

wb <- createWorkbook()
addWorksheet(wb, "Summary")
writeData(wb, "Summary", summary_all)
addStyle(wb, "Summary", createStyle(textDecoration = "bold"),
         rows = nrow(summary_all) + 1, cols = seq_along(summary_all), gridExpand = TRUE)
addWorksheet(wb, "ID details")
writeData(wb, "ID details", details_all)
addWorksheet(wb, "V1 code lookup")
writeData(wb, "V1 code lookup",
          select(v1_lookup, list_id, new_id, outcome, group_id, own_observer,
                 project_observer, n_candidates))
addWorksheet(wb, "Legend")
writeData(wb, "Legend", select(legend, colour, meaning))
writeData(wb, "Legend", legend_note, startRow = nrow(legend) + 3)
saveWorkbook(wb, file.path(out_dir, paste0("_summary_", season, ".xlsx")), overwrite = TRUE)

print(summary_all, n = Inf, width = Inf)
