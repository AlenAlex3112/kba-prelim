setwd("C:/Users/alena/Desktop/kba-prelim")

library(tidyverse)
library(openxlsx)

# Species accumulation per KBA cell (all its subcells combined), wet season v1 (2015-2020)
# vs v2 (2026).
#
# For each cell and version, the expected number of species after k checklists is calculated
# by exact rarefaction (no random resampling): with N checklists in the cell and a species on
# n_i of them, the chance it is in k checklists picked at random is 1 - C(N - n_i, k) / C(N, k),
# and expected species S(k) is the sum of these chances over all species. S(N) is the observed
# number of species.
#
# Species richness of the two versions is compared at equal effort: S(k) at k = the smaller of
# the two checklist counts, so a cell with more checklists in one version does not look richer
# only because it was sampled more.
#
# Uses complete checklists (ALL.SPECIES.REPORTED) and the same species records as kba-atlas.R
# (subspecies groups and domestic forms count as their species; spuh, slash and hybrid records
# are left out).
#
# Output: one Excel file (not committed to git)
#   Cells    - one row per cell: checklists, species, shared species, richness at equal effort
#   Curves   - one row per cell and number of checklists: expected species in v1 and v2
#   Species  - one row per cell and species: checklists with the species in v1 and v2
#   Summary  - average accumulation curve over complete-coverage cells (chart), and notes


# Settings --------------------------------------------------------------------

season   <- "wet"
ebd_v1   <- readRDS(paste0("data/kba_ebd_", season, "_v1.rds"))
ebd_v2   <- readRDS(paste0("data/kba_ebd_", season, "_v2.rds"))
out_file <- file.path("output", paste0("species_accumulation_", season, ".xlsx"))

species_categories <- c("species", "issf", "domestic", "form")


# Checklists and species records ------------------------------------------------------

complete_lists <- function(ebd) {
  ebd %>%
    filter(ALL.SPECIES.REPORTED, !is.na(cell_id)) %>%
    distinct(list_id = SAMPLING.EVENT.IDENTIFIER, cell_id, districts)
}

species_records <- function(ebd) {
  ebd %>%
    filter(ALL.SPECIES.REPORTED, !is.na(cell_id), CATEGORY %in% species_categories,
           !is.na(COMMON.NAME)) %>%
    distinct(list_id = SAMPLING.EVENT.IDENTIFIER, cell_id, species = COMMON.NAME)
}

lists_v1 <- complete_lists(ebd_v1)
lists_v2 <- complete_lists(ebd_v2)
rec_v1   <- species_records(ebd_v1)
rec_v2   <- species_records(ebd_v2)


# Rarefaction ---------------------------------------------------------------------------

#expected species in k = 1..N checklists, from the number of checklists each species is on
accumulation <- function(n_i, N) {
  if (N == 0) return(numeric(0))
  map_dbl(seq_len(N), function(k) {
    p_absent <- ifelse(N - n_i >= k, exp(lchoose(N - n_i, k) - lchoose(N, k)), 0)
    sum(1 - p_absent)
  })
}

#expected species at k checklists (NA if k is more than the checklists available)
richness_at <- function(curve, k) if (k >= 1 && k <= length(curve)) curve[k] else NA_real_


# Per cell ------------------------------------------------------------------------------

#checklists with each species, per cell and version
species_by_cell <- full_join(
  count(rec_v1, cell_id, species, name = "lists_v1"),
  count(rec_v2, cell_id, species, name = "lists_v2"),
  by = c("cell_id", "species")) %>%
  mutate(across(c(lists_v1, lists_v2), ~ replace_na(.x, 0L))) %>%
  arrange(cell_id, desc(lists_v1 + lists_v2), species)

collapse <- function(x) paste(sort(unique(na.omit(unlist(str_split(x, ", "))))), collapse = ", ")

effort <- full_join(
  lists_v1 %>% group_by(cell_id) %>% summarise(n1 = n_distinct(list_id), d1 = collapse(districts), .groups = "drop"),
  lists_v2 %>% group_by(cell_id) %>% summarise(n2 = n_distinct(list_id), d2 = collapse(districts), .groups = "drop"),
  by = "cell_id") %>%
  mutate(across(c(n1, n2), ~ replace_na(.x, 0L)),
         district = map2_chr(d1, d2, ~ collapse(c(.x, .y)))) %>%
  select(cell_id, district, n1, n2)

curves <- effort %>%
  left_join(species_by_cell %>% group_by(cell_id) %>%
              summarise(n_i_v1 = list(lists_v1[lists_v1 > 0]),
                        n_i_v2 = list(lists_v2[lists_v2 > 0]), .groups = "drop"),
            by = "cell_id") %>%
  mutate(curve_v1 = map2(n_i_v1, n1, ~ accumulation(.x %||% integer(0), .y)),
         curve_v2 = map2(n_i_v2, n2, ~ accumulation(.x %||% integer(0), .y)))

cell_status <- function(n1, n2) {
  case_when(n1 == 0  ~ "v2 only",
            n2 == 0  ~ "v1 only",
            n2 >= n1 ~ "complete v2 coverage",
            TRUE     ~ "partial v2 coverage")
}

shared <- species_by_cell %>%
  group_by(cell_id) %>%
  summarise(species_both    = sum(lists_v1 > 0 & lists_v2 > 0),
            species_only_v1 = sum(lists_v1 > 0 & lists_v2 == 0),
            species_only_v2 = sum(lists_v1 == 0 & lists_v2 > 0),
            .groups = "drop")

cells <- curves %>%
  mutate(species_v1    = map_int(n_i_v1, ~ length(.x %||% integer(0))),
         species_v2    = map_int(n_i_v2, ~ length(.x %||% integer(0))),
         equal_effort  = pmin(n1, n2),
         rarefied_v1   = round(map2_dbl(curve_v1, equal_effort, richness_at), 1),
         rarefied_v2   = round(map2_dbl(curve_v2, equal_effort, richness_at), 1),
         rarefied_diff = round(rarefied_v2 - rarefied_v1, 1),
         status        = cell_status(n1, n2)) %>%
  left_join(shared, by = "cell_id") %>%
  mutate(across(starts_with("species_"), ~ replace_na(.x, 0L))) %>%
  transmute(cell_id, district, status,
            lists_v1 = n1, lists_v2 = n2,
            species_v1, species_v2, species_diff = species_v2 - species_v1,
            species_both, species_only_v1, species_only_v2,
            equal_effort, rarefied_v1, rarefied_v2, rarefied_diff) %>%
  arrange(cell_id)

#one row per cell and number of checklists
curves_long <- curves %>%
  transmute(cell_id, status = cell_status(n1, n2), curve_v1, curve_v2,
            k = map2(n1, n2, ~ seq_len(max(.x, .y)))) %>%
  mutate(rows = pmap(list(k, curve_v1, curve_v2), function(k, c1, c2) {
    tibble(lists       = k,
           expected_v1 = round(c1[k], 2),   # NA beyond the checklists of that version
           expected_v2 = round(c2[k], 2))
  })) %>%
  select(cell_id, status, rows) %>%
  unnest(rows)

#checks: the full curve ends at the observed number of species
stopifnot(all(abs(map2_dbl(curves$curve_v1, curves$n1, ~ if (.y) .x[.y] else 0) - cells$species_v1[match(curves$cell_id, cells$cell_id)]) < 1e-6))

print(count(cells, status))


# Summary chart ---------------------------------------------------------------------------

#average expected species over complete-coverage cells: at each number of checklists, over the
#cells that have at least that many checklists in both versions (n_cells); shown while at least
#min_cells cells are left
min_cells      <- 20
complete_cells <- cells %>% filter(status == "complete v2 coverage") %>% select(cell_id, equal_effort)

summary_curve <- curves_long %>%
  inner_join(complete_cells, by = "cell_id") %>%
  filter(lists <= equal_effort) %>%
  group_by(lists) %>%
  summarise(n_cells = n(), v1 = mean(expected_v1), v2 = mean(expected_v2), .groups = "drop") %>%
  filter(n_cells >= min_cells)

summary_plot <- summary_curve %>%
  pivot_longer(c(v1, v2), names_to = "version", values_to = "species") %>%
  mutate(version = recode(version, v1 = "v1 (2015\u20132020)", v2 = "v2 (2026)")) %>%
  ggplot(aes(lists, species, colour = version)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = c("#2370cd", "#e8710a"), name = NULL) +
  scale_x_continuous(breaks = summary_curve$lists) +
  labs(title = "Average species accumulation per cell",
       subtitle = paste0("Cells with complete v2 coverage (", max(summary_curve$n_cells), " cells at 1 checklist, ",
                         min(summary_curve$n_cells), " at ", max(summary_curve$lists), ")"),
       x = "Checklists", y = "Expected species") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "top",
        plot.title = element_text(face = "bold"))


# Excel -----------------------------------------------------------------------------------

status_fill <- c("complete v2 coverage" = "#C6EFCE", "partial v2 coverage" = "#FFEB9C",
                 "v1 only" = "#FFC7CE", "v2 only" = "#DDEBF7")

notes <- tibble(
  column = c("status", "lists_v1 / lists_v2", "species_v1 / species_v2", "species_both",
             "species_only_v1 / _v2", "equal_effort", "rarefied_v1 / rarefied_v2", "rarefied_diff",
             "expected_v1 / expected_v2 (Curves)", "lists_v1 / lists_v2 (Species)"),
  meaning = c("complete v2 coverage: at least as many v2 checklists as v1; partial: fewer; v1 only / v2 only: checklists in one version only",
              "Complete checklists in the cell (all subcells combined)",
              "Species recorded in the cell",
              "Species recorded in both versions",
              "Species recorded in one version only",
              "The smaller of the two checklist counts",
              "Expected species at equal_effort checklists (exact rarefaction)",
              "rarefied_v2 - rarefied_v1: change in richness at equal effort",
              "Expected species after that many checklists; empty beyond the checklists of that version",
              "Checklists in the cell with the species"))

header_style <- createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = "bottom")

add_table_sheet <- function(wb, name, data, widths) {
  addWorksheet(wb, name)
  writeData(wb, name, data, headerStyle = header_style, withFilter = TRUE)
  freezePane(wb, name, firstRow = TRUE)
  setColWidths(wb, name, cols = seq_along(widths), widths = widths)
}

colour_status <- function(wb, name, data) {
  col <- which(names(data) == "status")
  for (s in names(status_fill)) {
    rows <- which(data$status == s) + 1
    if (length(rows) > 0) addStyle(wb, name, createStyle(fgFill = status_fill[[s]]), rows = rows, cols = col)
  }
}

wb <- createWorkbook()

addWorksheet(wb, "Summary")
writeData(wb, "Summary", "Species accumulation per cell, v1 vs v2", startRow = 1)
addStyle(wb, "Summary", createStyle(textDecoration = "bold", fontSize = 13), rows = 1, cols = 1)
writeData(wb, "Summary", count(cells, status, name = "cells"), startRow = 3, headerStyle = header_style)
plot_file <- tempfile(fileext = ".png")
ggsave(plot_file, summary_plot, width = 7, height = 4.5, dpi = 150, bg = "white")
insertImage(wb, "Summary", plot_file, startRow = 3, startCol = 5, width = 7, height = 4.5)
writeData(wb, "Summary", rename(summary_curve, checklists = lists, mean_species_v1 = v1, mean_species_v2 = v2) %>%
            mutate(across(-checklists, ~ round(.x, 2))),
          startRow = 10, headerStyle = header_style)
writeData(wb, "Summary", notes, startRow = 12 + nrow(summary_curve) + 3, headerStyle = header_style)
writeData(wb, "Summary", paste0("v1: ", paste(range(ebd_v1$OBSERVATION.DATE), collapse = " to "),
                                "   v2: ", paste(range(ebd_v2$OBSERVATION.DATE), collapse = " to ")),
          startRow = 12 + nrow(summary_curve) + 3 + nrow(notes) + 2)
setColWidths(wb, "Summary", cols = 1:4, widths = c(30, 16, 16, 16))

add_table_sheet(wb, "Cells", cells, c(15, 22, 22, rep(11, 12)))
colour_status(wb, "Cells", cells)

add_table_sheet(wb, "Curves", curves_long, c(15, 22, 9, 12, 12))
colour_status(wb, "Curves", curves_long)

add_table_sheet(wb, "Species", species_by_cell, c(15, 32, 10, 10))

dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
saveWorkbook(wb, out_file, overwrite = TRUE)
message("Wrote ", out_file, ": ", nrow(cells), " cells, ", nrow(curves_long), " curve rows, ",
        nrow(species_by_cell), " cell-species rows")
