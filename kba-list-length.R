setwd("C:/Users/alena/Desktop/kba-prelim")

library(tidyverse)
library(sf)
library(openxlsx)

# List length per KBA cell, wet season v1 (2015-2020) vs v2 (2026).
#
# List length = number of distinct valid species on a complete checklist (ALL.SPECIES.REPORTED).
# Species, subspecies groups (issf), domestic and form records count as their species; spuh
# ("sp.") and slash ("/") records are left out, as are hybrids. Zero-species checklists count as 0.
#
# Mean list length is calculated per cell (all subcells combined) for each version and compared
# for cells with checklists in both.
#
# Output:
#   output/list_length_<season>.pdf   - v1 vs v2 per cell, map of the change, distribution
#   output/list_length_<season>.xlsx  - Summary, Cells, Checklists (not committed to git)


# Settings --------------------------------------------------------------------

season     <- "wet"
ebd_v1     <- readRDS(paste0("data/kba_ebd_", season, "_v1.rds"))
ebd_v2     <- readRDS(paste0("data/kba_ebd_", season, "_v2.rds"))
cells_file <- "kba-v1/Shapefile/Shapefile/KBA.Cells.shp"
out_pdf    <- file.path("output", paste0("list_length_", season, ".pdf"))
out_xlsx   <- file.path("output", paste0("list_length_", season, ".xlsx"))

valid_categories <- c("species", "issf", "domestic", "form")

version_labels <- c(v1 = "v1 (2015\u20132020)", v2 = "v2 (2026)")
version_colours <- c("#2370cd", "#e8710a")


# List length per checklist -----------------------------------------------------------

list_lengths <- function(ebd, version) {
  lists <- ebd %>%
    filter(ALL.SPECIES.REPORTED, !is.na(cell_id)) %>%
    group_by(list_id = SAMPLING.EVENT.IDENTIFIER) %>%
    summarise(cell_id  = first(cell_id),
              subcell  = first(subcell_v2),
              district = first(district),
              date     = first(OBSERVATION.DATE),
              duration = first(DURATION.MINUTES),
              .groups = "drop")

  n_species <- ebd %>%
    filter(ALL.SPECIES.REPORTED, CATEGORY %in% valid_categories, !is.na(COMMON.NAME)) %>%
    group_by(list_id = SAMPLING.EVENT.IDENTIFIER) %>%
    summarise(list_length = n_distinct(COMMON.NAME), .groups = "drop")

  lists %>%
    left_join(n_species, by = "list_id") %>%
    mutate(list_length = replace_na(list_length, 0L),      # zero-species checklists
           version = version, .before = 1)
}

checklists <- bind_rows(list_lengths(ebd_v1, "v1"), list_lengths(ebd_v2, "v2"))

message("Checklists: v1 ", sum(checklists$version == "v1"), ", v2 ", sum(checklists$version == "v2"))


# Mean list length per cell ---------------------------------------------------------------

cell_status <- function(n1, n2) {
  case_when(n1 == 0  ~ "v2 only",
            n2 == 0  ~ "v1 only",
            n2 >= n1 ~ "complete v2 coverage",
            TRUE     ~ "partial v2 coverage")
}

cell_means <- checklists %>%
  group_by(cell_id, version) %>%
  summarise(lists        = n(),
            mean_length  = mean(list_length),
            median_length = median(list_length),
            mean_duration = mean(duration, na.rm = TRUE),
            .groups = "drop") %>%
  pivot_wider(names_from = version, values_from = c(lists, mean_length, median_length, mean_duration)) %>%
  mutate(across(c(lists_v1, lists_v2), ~ replace_na(.x, 0L)),
         change = mean_length_v2 - mean_length_v1,
         status = cell_status(lists_v1, lists_v2)) %>%
  left_join(checklists %>% group_by(cell_id) %>%
              summarise(district = paste(sort(unique(district)), collapse = ", "), .groups = "drop"),
            by = "cell_id") %>%
  select(cell_id, district, status, lists_v1, lists_v2,
         mean_length_v1, mean_length_v2, change, median_length_v1, median_length_v2,
         mean_duration_v1, mean_duration_v2) %>%
  mutate(across(where(is.double), ~ round(.x, 2))) %>%
  arrange(cell_id)

both <- filter(cell_means, lists_v1 > 0, lists_v2 > 0)

#paired comparison of cell means (cells with checklists in both versions)
test_all      <- wilcox.test(both$mean_length_v2, both$mean_length_v1, paired = TRUE, exact = FALSE)
both_complete <- filter(both, status == "complete v2 coverage")
test_complete <- wilcox.test(both_complete$mean_length_v2, both_complete$mean_length_v1, paired = TRUE, exact = FALSE)

summary_table <- bind_rows(
  checklists %>% group_by(group = version_labels[version]) %>%
    summarise(checklists = n(), mean_length = mean(list_length), median_length = median(list_length),
              .groups = "drop"),
  tibble(group = c("Cells in both: mean of cell means v1", "Cells in both: mean of cell means v2",
                   "Cells in both: cells with longer lists in v2",
                   "Complete coverage cells: mean of cell means v1", "Complete coverage cells: mean of cell means v2",
                   "Complete coverage cells: cells with longer lists in v2"),
         checklists = c(sum(both$lists_v1), sum(both$lists_v2), nrow(both),
                        sum(both_complete$lists_v1), sum(both_complete$lists_v2), nrow(both_complete)),
         mean_length = c(mean(both$mean_length_v1), mean(both$mean_length_v2), sum(both$change > 0),
                         mean(both_complete$mean_length_v1), mean(both_complete$mean_length_v2),
                         sum(both_complete$change > 0)))) %>%
  mutate(across(c(mean_length, median_length), ~ round(.x, 2)))

test_table <- tibble(
  cells   = c("All cells in both versions", "Complete coverage cells"),
  n_cells = c(nrow(both), nrow(both_complete)),
  mean_change = round(c(mean(both$change), mean(both_complete$change)), 2),
  median_change = round(c(median(both$change), median(both_complete$change)), 2),
  wilcoxon_p = signif(c(test_all$p.value, test_complete$p.value), 3))

print(test_table)


# Plots -------------------------------------------------------------------------------------

status_colours <- c("complete v2 coverage" = "#1b64be", "partial v2 coverage" = "#e8a33d")

theme_kba <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"),
        legend.position = "top")

#1. mean list length per cell, v1 vs v2
lim <- c(0, max(c(both$mean_length_v1, both$mean_length_v2)) * 1.05)
plot_scatter <- ggplot(both, aes(mean_length_v1, mean_length_v2, colour = status)) +
  geom_abline(slope = 1, intercept = 0, colour = "#888888", linetype = "dashed") +
  geom_point(size = 1.8, alpha = 0.75) +
  scale_colour_manual(values = status_colours, name = NULL) +
  coord_equal(xlim = lim, ylim = lim) +
  annotate("text", x = lim[2] * 0.97, y = lim[2] * 0.06, hjust = 1, size = 3.3, colour = "#555555",
           label = paste0("Above the dashed line: longer lists in v2\n",
                          sum(both$change > 0), " of ", nrow(both), " cells")) +
  labs(title = "Mean list length per cell",
       subtitle = paste0(nrow(both), " cells with checklists in both versions"),
       x = paste("Mean species per checklist,", version_labels[["v1"]]),
       y = paste("Mean species per checklist,", version_labels[["v2"]])) +
  theme_kba

#2. map of the change in mean list length
change_bins   <- c(-Inf, -10, -5, -2, 2, 5, 10, Inf)
change_labels <- c("\u221210 or more", "\u22125 to \u221210", "\u22122 to \u22125", "Little change (\u00b12)",
                   "+2 to +5", "+5 to +10", "+10 or more")
change_fill   <- setNames(c("#b8292a", "#ec4647", "#f4a3a3", "#d9d9d9", "#9dc8f7", "#338ced", "#1757ac"),
                          change_labels)

cells_sf <- read_sf(cells_file) %>% select(cell_id = Cell_ID)
map_data <- cells_sf %>%
  inner_join(both, by = "cell_id") %>%
  mutate(change_class = cut(change, change_bins, labels = change_labels))

plot_map <- ggplot() +
  geom_sf(data = filter(cells_sf, cell_id %in% cell_means$cell_id), fill = "white",
          colour = "#bbbbbb", linewidth = 0.1) +
  geom_sf(data = map_data, aes(fill = change_class, linetype = status, linewidth = status), colour = "#444444") +
  scale_fill_manual(values = change_fill, drop = FALSE, name = "Change in mean\nlist length (species)") +
  scale_linetype_manual(values = c("complete v2 coverage" = "solid", "partial v2 coverage" = "dashed"),
                        name = NULL) +
  scale_linewidth_manual(values = c("complete v2 coverage" = 0.15, "partial v2 coverage" = 0.4), name = NULL) +
  guides(linetype = guide_legend(override.aes = list(fill = "white")),
         linewidth = guide_legend(override.aes = list(fill = "white"))) +
  coord_sf(expand = FALSE) +
  labs(title = "Change in mean list length per cell, v2 \u2212 v1",
       subtitle = "White: checklists in one version only. Dashed: v2 still being sampled.") +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold"), panel.grid = element_line(colour = "#eeeeee", linewidth = 0.2),
        legend.position = "right")

#3. distribution of list lengths per checklist
means <- checklists %>% group_by(version) %>% summarise(m = mean(list_length), .groups = "drop")
plot_dist <- ggplot(checklists, aes(list_length, colour = version)) +
  geom_freqpoly(aes(y = after_stat(density)), binwidth = 2, boundary = 0, linewidth = 1) +
  geom_vline(data = means, aes(xintercept = m, colour = version), linewidth = 0.6, linetype = "dashed") +
  scale_colour_manual(values = version_colours, labels = version_labels, name = NULL) +
  labs(title = "List length of all checklists",
       subtitle = paste0("Dashed lines: mean list length, v1 ", round(means$m[means$version == "v1"], 1),
                         ", v2 ", round(means$m[means$version == "v2"], 1), " species"),
       x = "Species per checklist", y = "Share of checklists") +
  theme_kba

dir.create(dirname(out_pdf), recursive = TRUE, showWarnings = FALSE)
pdf(out_pdf, width = 8.27, height = 11.69)    # A4 portrait, one plot per page
print(plot_scatter)
print(plot_map)
print(plot_dist)
invisible(dev.off())


# Excel ---------------------------------------------------------------------------------------

status_fill <- c("complete v2 coverage" = "#C6EFCE", "partial v2 coverage" = "#FFEB9C",
                 "v1 only" = "#FFC7CE", "v2 only" = "#DDEBF7")
header_style <- createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = "bottom")

notes <- tibble(
  column  = c("list length", "lists_v1 / lists_v2", "mean_length_v1 / _v2", "change",
              "median_length_v1 / _v2", "mean_duration_v1 / _v2", "status", "wilcoxon_p"),
  meaning = c("Distinct valid species on a complete checklist (species, subspecies groups, domestic and form records; no sp., slash or hybrid records); zero-species checklists count as 0",
              "Complete checklists in the cell",
              "Mean list length of the cell's checklists",
              "mean_length_v2 - mean_length_v1 (species)",
              "Median list length",
              "Mean checklist duration in minutes, for context",
              "complete v2 coverage: at least as many v2 checklists as v1; partial: fewer; v1 only / v2 only: checklists in one version only",
              "Paired Wilcoxon signed-rank test of cell means, v2 vs v1"))

wb <- createWorkbook()

addWorksheet(wb, "Summary")
writeData(wb, "Summary", "List length per cell, v1 vs v2", startRow = 1)
addStyle(wb, "Summary", createStyle(textDecoration = "bold", fontSize = 13), rows = 1, cols = 1)
writeData(wb, "Summary", summary_table, startRow = 3, headerStyle = header_style)
row <- 3 + nrow(summary_table) + 2
writeData(wb, "Summary", test_table, startRow = row, headerStyle = header_style)
row <- row + nrow(test_table) + 2
writeData(wb, "Summary", notes, startRow = row, headerStyle = header_style)
writeData(wb, "Summary", paste("Plots:", out_pdf), startRow = row + nrow(notes) + 2)
setColWidths(wb, "Summary", cols = 1:5, widths = c(52, 14, 14, 14, 12))

addWorksheet(wb, "Cells")
writeData(wb, "Cells", cell_means, headerStyle = header_style, withFilter = TRUE)
freezePane(wb, "Cells", firstRow = TRUE)
setColWidths(wb, "Cells", cols = seq_along(cell_means), widths = c(15, 22, 22, rep(12, 9)))
for (s in names(status_fill)) {
  rows <- which(cell_means$status == s) + 1
  if (length(rows) > 0) addStyle(wb, "Cells", createStyle(fgFill = status_fill[[s]]), rows = rows, cols = 3)
}

addWorksheet(wb, "Checklists")
writeData(wb, "Checklists", arrange(checklists, version, cell_id, subcell, date),
          headerStyle = header_style, withFilter = TRUE)
freezePane(wb, "Checklists", firstRow = TRUE)
setColWidths(wb, "Checklists", cols = 1:8, widths = c(8, 13, 15, 13, 18, 11, 10, 11))

saveWorkbook(wb, out_xlsx, overwrite = TRUE)
message("Wrote ", out_pdf, " and ", out_xlsx)
