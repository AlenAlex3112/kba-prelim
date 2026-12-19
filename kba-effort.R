setwd("C:/Users/alena/Desktop/kba-prelim")

library(tidyverse)
library(openxlsx)

# Cell-wise comparison of survey effort between KBA wet season v1 (2015-2020) and v2 (2026).
#
# Counts complete checklists (ALL.SPECIES.REPORTED) per subcell and per KBA cell in each
# version, the same checklists used for reporting frequency in kba-atlas.R.
# Subcells use the v2 names; v1 subcells are translated to v2 names in data-source.R.
#
# Output: one Excel file with
#   Cells    - one row per cell: subcells, checklists in v1 and v2, difference, atlas status
#   Subcells - one row per subcell: cell, district, v1 name, checklists in v1 and v2
#   Notes    - what the columns mean


# Settings --------------------------------------------------------------------

season   <- "wet"
ebd_v1   <- readRDS(paste0("data/kba_ebd_", season, "_v1.rds"))
ebd_v2   <- readRDS(paste0("data/kba_ebd_", season, "_v2.rds"))
out_file <- file.path("output", paste0("effort_by_cell_", season, ".xlsx"))


# Checklists per subcell ----------------------------------------------------------

#one row per complete checklist with its cell and subcell
complete_lists <- function(ebd) {
  ebd %>%
    filter(ALL.SPECIES.REPORTED, !is.na(cell_id)) %>%
    distinct(list_id = SAMPLING.EVENT.IDENTIFIER, cell_id, subcell = subcell_v2, districts,
             subcell_v1 = if ("subcell_v1" %in% names(ebd)) subcell_v1 else NA_character_)
}

lists_v1 <- complete_lists(ebd_v1)
lists_v2 <- complete_lists(ebd_v2)

collapse <- function(x) paste(sort(unique(na.omit(x))), collapse = "; ")

subcells <- full_join(
  lists_v1 %>% group_by(cell_id, subcell) %>%
    summarise(subcell_v1 = collapse(subcell_v1), districts_v1 = collapse(districts),
              lists_v1 = n_distinct(list_id), .groups = "drop"),
  lists_v2 %>% group_by(cell_id, subcell) %>%
    summarise(districts_v2 = collapse(districts), lists_v2 = n_distinct(list_id), .groups = "drop"),
  by = c("cell_id", "subcell")) %>%
  mutate(across(c(lists_v1, lists_v2), ~ replace_na(.x, 0L)),
         district   = map2_chr(districts_v1, districts_v2,
                               ~ collapse(str_split(c(.x, .y), "; |, ") %>% unlist())),
         difference = lists_v2 - lists_v1) %>%
  select(cell_id, subcell, subcell_v1, district, lists_v1, lists_v2, difference) %>%
  arrange(cell_id, subcell)


# Checklists per cell ---------------------------------------------------------------

cell_status <- function(n1, n2) {
  case_when(n1 == 0          ~ "v2 only",
            n2 == 0          ~ "v1 only",
            n2 > n1          ~ "v2 > v1 (in atlas)",
            n2 == n1         ~ "v2 = v1 (in atlas)",
            TRUE             ~ "v2 < v1 (not in atlas)")
}

cells <- subcells %>%
  group_by(cell_id) %>%
  summarise(district       = collapse(str_split(district, "; ") %>% unlist()),
            subcells       = paste(subcell, collapse = " | "),
            n_subcells     = n(),
            subcells_v1    = sum(lists_v1 > 0),
            subcells_v2    = sum(lists_v2 > 0),
            lists_v1       = sum(lists_v1),
            lists_v2       = sum(lists_v2),
            .groups = "drop") %>%
  mutate(difference = lists_v2 - lists_v1,
         status     = cell_status(lists_v1, lists_v2)) %>%
  arrange(cell_id)

#the cell totals equal the checklists per cell (a checklist sits in one subcell)
stopifnot(sum(cells$lists_v1) == n_distinct(lists_v1$list_id),
          sum(cells$lists_v2) == n_distinct(lists_v2$list_id))

print(count(cells, status))


# Excel ---------------------------------------------------------------------------

status_fill <- c("v2 > v1 (in atlas)"     = "#A9D08E",   # darker green
                 "v2 = v1 (in atlas)"     = "#C6EFCE",   # green
                 "v2 < v1 (not in atlas)" = "#FFEB9C",   # yellow
                 "v1 only"                = "#FFC7CE",   # red
                 "v2 only"                = "#DDEBF7")   # blue

notes <- tibble(
  column = c("cell_id", "subcell", "subcell_v1", "district", "subcells", "n_subcells",
             "subcells_v1 / subcells_v2", "lists_v1 / lists_v2", "difference", "status"),
  meaning = c("KBA cell from KBA.Cells.shp ([centre longitude, centre latitude])",
              "Subcell name used in the v2 sheets",
              "Subcell name in the v1 sheets (matched to v2 on its coordinates)",
              "District sheet(s) the subcell is listed in (border subcells can be in two)",
              "Subcells of the cell with checklists in either version",
              "Number of those subcells",
              "Subcells of the cell with at least one checklist in v1 / v2",
              "Complete checklists (all species reported) in v1 / v2",
              "lists_v2 - lists_v1",
              "v2 > v1 / v2 = v1: more / as many checklists in v2, cell used in the atlas; v2 < v1: still being sampled, not in the atlas; v1 only / v2 only: checklists in one version only"))

header_style <- createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = "bottom")

add_table_sheet <- function(wb, name, data, widths) {
  addWorksheet(wb, name)
  writeData(wb, name, data, headerStyle = header_style, withFilter = TRUE)
  freezePane(wb, name, firstRow = TRUE)
  setColWidths(wb, name, cols = seq_along(widths), widths = widths)
}

wb <- createWorkbook()

add_table_sheet(wb, "Cells", cells, c(15, 22, 60, 11, 12, 12, 10, 10, 11, 24))
for (s in names(status_fill)) {
  rows <- which(cells$status == s) + 1
  if (length(rows) > 0) {
    addStyle(wb, "Cells", createStyle(fgFill = status_fill[[s]]), rows = rows,
             cols = which(names(cells) == "status"), gridExpand = TRUE)
  }
}

add_table_sheet(wb, "Subcells", subcells, c(15, 14, 16, 22, 10, 10, 11))

addWorksheet(wb, "Notes")
writeData(wb, "Notes", notes, headerStyle = header_style)
writeData(wb, "Notes", paste0("v1: ", paste(range(ebd_v1$OBSERVATION.DATE), collapse = " to "),
                              "   v2: ", paste(range(ebd_v2$OBSERVATION.DATE), collapse = " to ")),
          startRow = nrow(notes) + 3)
setColWidths(wb, "Notes", cols = 1:2, widths = c(26, 110))

dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
saveWorkbook(wb, out_file, overwrite = TRUE)
message("Wrote ", out_file, ": ", nrow(cells), " cells, ", nrow(subcells), " subcells")
