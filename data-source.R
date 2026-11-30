setwd("C:/Users/alena/Desktop/kba-prelim")

library(tidyverse)
library(googlesheets4)
library(sf)

source("C:/Users/alena/Documents/Work/server_test/private.R")

source("private-kba.R")   # gs4_email and sheet IDs, kept out of git

gs4_auth(email = gs4_email, cache = TRUE)

#sheets from where data is sourced from

kba_sheet_wet_v1 <- kba_feeder_sheets$wet_v1   
kba_sheet_wet_v2 <- kba_feeder_sheets$wet_v2

#kba_sheet_dry_v1 <- kba_feeder_sheets$dry_v1
#kba_sheet_dry_v2 <- kba_feeder_sheets$dry_v2


#Local copies of the Google sheets
#Every sheet read (feeder sheets and the district sheet tabs) is saved as an .rds file in
#sheet_cache_dir. If the file exists it is loaded instead of reading Google Sheets; if it is
#missing the sheet is read and saved. To get fresh data, delete the files (or one file) or set
#refresh_sheets <- TRUE.

sheet_cache_dir <- "data/sheets"
refresh_sheets  <- FALSE

dir.create(sheet_cache_dir, recursive = TRUE, showWarnings = FALSE)

read_sheet_cached <- function(ss, sheet = NULL, range, label, ...) {
  sheet_id <- as.character(as_sheets_id(ss))
  file <- file.path(sheet_cache_dir,
                    paste0(str_replace_all(paste(label, sheet %||% "", range, sheet_id),
                                           "[^A-Za-z0-9_-]+", "_"),
                           ".rds"))   # range is part of the name so a changed range is read fresh

  if (file.exists(file) && !refresh_sheets) {
    message("Loading local ", basename(file))
    return(readRDS(file))
  }

  message("Reading Google sheet ", label, " ", sheet %||% "")
  x <- range_read(ss, sheet = sheet, range = range, ...)
  saveRDS(x, file)
  x
}

#districts marked 1 in column B of the feeder sheet, with the link to their sheet (column C)
get_district_sheets <- function(feeder_id) {
  read_sheet_cached(feeder_id, range = "A:C", label = "feeder", col_types = "c") %>%
    filter(.[[2]] == "1") %>%
    transmute(district = .[[1]], link = .[[3]])
}


#one row per list ID with its district and the subcell of its row ("Birds Lists" tab:
#column A = Subcell, C:F = List 1-4). The subcell name is the one used in that version's sheet.
get_kba_list_ids <- function(feeder_id) {

  district_sheets <- get_district_sheets(feeder_id)

  map2_dfr(district_sheets$district, district_sheets$link, function(district, link) {
    rows <- read_sheet_cached(link, sheet = "Birds Lists", range = "A2:F", label = district,
                              col_names = FALSE, col_types = "c", .name_repair = "minimal")
    names(rows)[1:ncol(rows)] <- c("subcell", "cluster", paste0("list_", 1:4))[1:ncol(rows)]
    rows %>%
      select(subcell, starts_with("list_")) %>%
      pivot_longer(starts_with("list_"), values_to = "value", values_drop_na = TRUE) %>%
      mutate(list_id = str_extract_all(value, "S[0-9]{8,}")) %>%
      unnest(list_id) %>%
      transmute(district = district, subcell = str_trim(subcell), list_id)
  })
}

#adds the v2 subcell name and the cell ID (from the KBA.Cells shapefile) to each list ID
#v1 subcell names are translated to v2 names with subcell_map_wet (matched on coordinates)
add_subcell_cells <- function(lists, version, subcell_map, subcell_cell_lookup) {
  if (version == "v1") {
    lists <- lists %>%
      left_join(subcell_map %>%
                  filter(!is.na(subcell_v1), !is.na(subcell_v2)) %>%
                  distinct(district, subcell_v1, subcell_v2),
                by = c("district", "subcell" = "subcell_v1")) %>%
      rename(subcell_v1 = subcell)
  } else {
    lists <- lists %>% mutate(subcell_v2 = subcell, .keep = "unused")
  }

  lists %>%
    left_join(subcell_cell_lookup, by = c("district", "subcell_v2" = "subcell")) %>%
    relocate(list_id, .after = last_col())
}


#Map Subcell names from v1 to v2 using the "Coordinates" tab of each district sheet
#Column A = Subcell name, B:K = the 5 corner Longitude/Latitude pairs of the subcell
#Each v1 subcell is compared with every v2 subcell of the same district; match_pct is the
#share of the 10 values in B:K that are equal (10 of 10 = 100%, 9 of 10 = 90%, ...)

coord_digits <- 4   # values are rounded before comparing, so 8.291667 and 8.2916667 count as equal
                    # (subcells are ~0.0104 deg apart, so 4 decimals cannot merge two corners)

read_coordinates <- function(feeder_id) {
  district_sheets <- get_district_sheets(feeder_id)

  map2_dfr(district_sheets$district, district_sheets$link, function(district, link) {
    # B:K read as numbers so the full stored value is used, not the displayed one
    # (some v1 sheets display only 3 decimals: 76.552 instead of 76.55208)
    coords <- suppressWarnings(          # header row cannot be read as numbers
      read_sheet_cached(link, sheet = "Coordinates", range = "A2:K", label = district,
                        col_names = FALSE, col_types = "cdddddddddd", .name_repair = "minimal"))
    names(coords) <- c("subcell", paste0("c", 1:10))
    coords %>%
      filter(!is.na(subcell), str_trim(subcell) != "") %>%
      mutate(district = district, .before = 1,
             across(c1:c10, ~ round(.x, coord_digits)))
  })
}

map_subcells <- function(coords_v1, coords_v2) {
  pairs <- inner_join(coords_v1, coords_v2, by = "district",
                      suffix = c("_v1", "_v2"), relationship = "many-to-many")

  same <- map(1:10, function(i) {
    a <- pairs[[paste0("c", i, "_v1")]]
    b <- pairs[[paste0("c", i, "_v2")]]
    !is.na(a) & !is.na(b) & a == b
  })

  best <- pairs %>%
    transmute(district, subcell_v1, subcell_v2,
              n_matching = Reduce(`+`, same),
              match_pct  = n_matching * 10) %>%
    filter(n_matching > 0) %>%
    group_by(district, subcell_v1) %>%
    filter(n_matching == max(n_matching)) %>%
    mutate(n_candidates = n()) %>%                         # > 1 means a tie, check by hand
    ungroup()

  # v1 subcells with no v2 subcell sharing any value
  unmatched_v1 <- coords_v1 %>%
    distinct(district, subcell_v1 = subcell) %>%
    anti_join(best, by = c("district", "subcell_v1"))

  # v2 subcells that no v1 subcell was mapped to
  unmatched_v2 <- coords_v2 %>%
    distinct(district, subcell_v2 = subcell) %>%
    anti_join(best, by = c("district", "subcell_v2"))

  bind_rows(best, unmatched_v1, unmatched_v2) %>%
    mutate(n_matching   = replace_na(n_matching, 0L),
           match_pct    = replace_na(match_pct, 0),
           n_candidates = replace_na(n_candidates, 0L),
           match_pct    = paste0(match_pct, "%")) %>%
    arrange(district, subcell_v1, subcell_v2)
}

coords_wet_v1 <- read_coordinates(kba_sheet_wet_v1)
coords_wet_v2 <- read_coordinates(kba_sheet_wet_v2)

#Group the v2 subcells into the bigger KBA cells from the shapefile
#A subcell belongs to a cell when its centroid (mean of its 4 corners in B:I) falls inside the
#cell's boundary; slight overlaps of the subcell edges at borders do not matter
#Each cell is expected to hold 4 subcells; n_subcells counts the centroids inside each cell
#n_districts > 1 means the cell sits on a district border and is listed in more than one sheet

cells <- read_sf("C:/Users/alena/Desktop/kba-prelim/kba-v1/Shapefile/Shapefile/KBA.Cells.shp")
sf_use_s2(FALSE)   # plain lon/lat geometry, so points on the grid are tested against the straight cell edges

subcell_centroids <- function(coords, crs) {
  coords %>%
    mutate(centre_lon = (c1 + c3 + c5 + c7) / 4,
           centre_lat = (c2 + c4 + c6 + c8) / 4) %>%
    select(district, subcell, centre_lon, centre_lat) %>%
    st_as_sf(coords = c("centre_lon", "centre_lat"), crs = crs, remove = FALSE)
}

#one row per subcell with the cell its centroid falls inside (NA = inside no cell)
assign_cells <- function(coords, cells) {
  centroids <- subcell_centroids(coords, st_crs(cells))

  suppressMessages(st_join(centroids, select(cells, cell_id = Cell_ID), join = st_within)) %>%
    st_drop_geometry() %>%
    group_by(cell_id) %>%
    # border cells appear in two district sheets with the same subcells (not always under the
    # same name), so subcells are counted by distinct location
    mutate(n_subcells  = if_else(is.na(cell_id), NA_integer_,
                                 n_distinct(round(centre_lon, 4), round(centre_lat, 4))),  # expected 4
           n_districts = n_distinct(district)) %>%
    ungroup() %>%
    select(district, cell_id, n_subcells, n_districts, subcell, centre_lon, centre_lat) %>%
    arrange(district, cell_id, subcell)
}

#one row per cell in the shapefile with the number of subcell centroids inside its boundary
count_in_cells <- function(coords, cells) {
  centroids <- subcell_centroids(coords, st_crs(cells)) %>%
    mutate(location = paste(round(centre_lon, 4), round(centre_lat, 4)))

  inside <- suppressMessages(st_intersects(cells, centroids))  # boundary included
  tibble(cell_id    = cells$Cell_ID,
         # the same subcell listed by two districts is counted once
         n_subcells = map_int(inside, ~ n_distinct(centroids$location[.x])),
         districts  = map_chr(inside, ~ paste(sort(unique(centroids$district[.x])), collapse = ", ")))
}

subcell_cells_wet_v2 <- assign_cells(coords_wet_v2, cells)

#district + v2 subcell name -> cell ID, taken before the duplicates below are removed so that
#a subcell listed by two districts can be found under either district
subcell_cell_lookup_wet_v2 <- distinct(subcell_cells_wet_v2, district, subcell, cell_id)

#Remove subcells listed by two neighbouring districts, keeping one copy (the first district
#alphabetically). Matched on location, not name, because the same subcell can have a
#different name in each district sheet (e.g. "407, PTA Cell" in Idukki = "7715, 9359" in Pathanamthitta)
subcell_cells_wet_v2 <- subcell_cells_wet_v2 |>
  group_by(cell_id, round(centre_lon, 4), round(centre_lat, 4)) |>
  slice(1) |>
  ungroup() |>
  select(-starts_with("round(")) |>
  arrange(district, cell_id, subcell)
cell_counts_wet_v2   <- count_in_cells(coords_wet_v2, cells)

#how many cells hold 0, 1, 2 ... subcell centroids, and subcells inside no cell
count(cell_counts_wet_v2, n_subcells)
filter(subcell_cells_wet_v2, is.na(cell_id))

write_csv(cell_counts_wet_v2, "data/cell_counts_wet_v2.csv")

#Map of subcells per cell: 4 (expected) is neutral grey, fewer is red, more is blue

count_levels <- c("0", "1", "2", "3", "4", "5", "6+")
count_fill   <- c("0"  = "#ffffff",
                  "1"  = "#b8292a", "2" = "#ec4647", "3" = "#f4a3a3",   # fewer than 4
                  "4"  = "#d4d4d4",                                     # as expected
                  "5"  = "#84b9f3", "6+" = "#2370cd")                   # more than 4

map_cell_counts <- function(cells, cell_counts, coords, title) {
  map_data <- cells %>%
    select(cell_id = Cell_ID) %>%
    left_join(cell_counts, by = "cell_id") %>%
    mutate(count_class = factor(if_else(n_subcells >= 6, "6+", as.character(n_subcells)),
                                levels = count_levels))

  n_cells <- table(map_data$count_class)
  legend_labels <- paste0(count_levels, "  (", n_cells[count_levels], " cells)")

  centroids <- subcell_centroids(coords, st_crs(cells))

  ggplot() +
    geom_sf(data = map_data, aes(fill = count_class), colour = "#9a9a9a", linewidth = 0.1) +
    geom_sf(data = centroids, colour = "#222222", size = 0.15, stroke = 0) +
    scale_fill_manual(values = count_fill, labels = legend_labels, drop = FALSE,
                      name = "Subcell centroids\ninside the cell") +
    coord_sf(expand = FALSE) +
    labs(title = title,
         subtitle = "Each cell is expected to hold 4 subcells. Dots are subcell centroids.",
         x = NULL, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(panel.grid = element_line(colour = "#eeeeee", linewidth = 0.2),
          legend.position = c(0.97, 0.97), legend.justification = c(1, 1),
          legend.background = element_rect(fill = "white", colour = NA),
          plot.title = element_text(face = "bold"))
}

cell_map_wet_v2 <- map_cell_counts(cells, cell_counts_wet_v2, coords_wet_v2,
                                   "KBA cells - wet season v2")

ggsave("output/cell_counts_wet_v2.pdf", cell_map_wet_v2, width = 8.27, height = 11.69)  # A4 portrait
write_csv(subcell_cells_wet_v2, "data/subcell_cells_wet_v2.csv")

subcell_map_wet <- map_subcells(coords_wet_v1, coords_wet_v2)

count(subcell_map_wet, match_pct)

write_csv(subcell_map_wet, "data/subcell_map_wet.csv")

#Pull list IDs from KBA sheets

kba_lists_wet_v1 <- get_kba_list_ids(kba_sheet_wet_v1)
kba_lists_wet_v2 <- get_kba_list_ids(kba_sheet_wet_v2)

#Add the v2 subcell name and the cell ID to every list ID
#(v1 lists also keep their original v1 subcell name in subcell_v1)
kba_lists_wet_v1 <- add_subcell_cells(kba_lists_wet_v1, "v1", subcell_map_wet, subcell_cell_lookup_wet_v2)
kba_lists_wet_v2 <- add_subcell_cells(kba_lists_wet_v2, "v2", subcell_map_wet, subcell_cell_lookup_wet_v2)

#list IDs whose subcell could not be matched to a v2 subcell or a cell
filter(kba_lists_wet_v1, is.na(subcell_v2) | is.na(cell_id)) %>% count(district, subcell_v1)
filter(kba_lists_wet_v2, is.na(cell_id)) %>% count(district, subcell_v2)

#kba_lists_dry_v1 <- get_kba_list_ids(kba_sheet_dry_v1)
#kba_lists_dry_v2 <- get_kba_list_ids(kba_sheet_dry_v2)


#Local fixes for list IDs that are not found in ebd ------------------------------------------

#IDs in the sheets that are wrong: replaced by the correct checklist
list_id_replacements <- c("S59329037" = "S59213819",   # v1 Kollam / Thiruvananthapuram 19,19,8
                          "S73169600" = "S73090646")   # v1 Ernakulam 60,20,2

#IDs removed from our data
list_ids_dropped <- c("S39171698")                     # v1 Kozhikode 103,18,9

#zero-species checklists: not in ebd, but added as one row with no species so that they still
#count as a checklist (denominator) in reporting frequency
zero_species_lists <- c("S73541251", "S73541264",      # v1 Palakkad 87,28,9
                        "S58484214")                   # v1 Palakkad 88,28,9

#checklists that are in a different dataset, read from a local file instead of ebd
extra_ebd_file  <- "data/extra_ebd.txt"   # change to the name of the file when it is added
extra_ebd_lists <- c("S411607891",                                         # v2 Thiruvananthapuram 7682, 8714
                     "S384635867",                                         # v2 Thiruvananthapuram 7711, 8672
                     "S413207631",                                         # v2 Malappuram 7599, 1076
                     "S413184712", "S413184713", "S413184714", "S413184715")  # v2 Malappuram 7590, 1109

apply_list_fixes <- function(lists) {
  lists %>%
    mutate(list_id = coalesce(unname(list_id_replacements[list_id]), list_id)) %>%
    filter(!list_id %in% list_ids_dropped)
}

kba_lists_wet_v1 <- apply_list_fixes(kba_lists_wet_v1)
kba_lists_wet_v2 <- apply_list_fixes(kba_lists_wet_v2)

#Curate unique list IDs

kba_list_ids_wet_v1 <- unique(kba_lists_wet_v1$list_id)
kba_list_ids_wet_v2 <- unique(kba_lists_wet_v2$list_id)

# kba_lists_dry_v1 <- unique(kba_sheet_dry_v1$list_id)
# kba_lists_dry_v2 <- unique(kba_sheet_dry_v2$list_id)

#Write all unique list IDs into a csv file

write_csv(kba_lists_wet_v1, "data/kba_lists_wet_v1.csv")
write_csv(kba_lists_wet_v2, "data/kba_lists_wet_v2.csv")

# write_csv(kba_lists_dry_v1, "data/kba_lists_dry_v1.csv")
# write_csv(kba_lists_dry_v2, "data/kba_lists_dry_v2.csv")


#Pull all eBird data for these list IDs from the ebd view (con is loaded from private.R)
#IDs are uploaded to a temporary table and joined, so there is no limit on how many are passed

get_ebd_for_lists <- function(list_ids, df_name = deparse(substitute(list_ids))) {
  DBI::dbWriteTable(con, "kba_ids", tibble(list_id = list_ids),
                    temporary = TRUE, overwrite = TRUE)
  ebd_data <- DBI::dbGetQuery(con, '
    SELECT e.*
    FROM ebd e
    JOIN kba_ids k ON e."SAMPLING.EVENT.IDENTIFIER" = k.list_id')
  DBI::dbRemoveTable(con, "kba_ids", temporary = TRUE)

  missing <- setdiff(list_ids, ebd_data$SAMPLING.EVENT.IDENTIFIER)
  if (length(missing) > 0) {
    warning(df_name, ": ", length(missing), " list IDs not found in ebd: ",
            paste(missing, collapse = ", "), call. = FALSE)
  }

  as_tibble(ebd_data)
}

#Adds district, subcell and cell ID from the KBA sheets to every ebd row (left join on list ID)
#A list ID in a border subcell is listed by two districts (same subcell and cell), so the sheet
#info is first collapsed to one row per list ID, otherwise its ebd rows would be doubled:
#district = first district alphabetically (as in subcell_cells_wet_v2), districts = all of them
add_list_info <- function(ebd_data, lists) {
  info <- lists %>%
    group_by(list_id) %>%
    summarise(district  = sort(unique(district))[1],
              districts = paste(sort(unique(district)), collapse = ", "),
              across(any_of(c("subcell_v1", "subcell_v2", "cell_id")), first),
              n_cells   = n_distinct(cell_id),
              .groups = "drop")

  if (any(info$n_cells > 1)) {
    warning(sum(info$n_cells > 1), " list IDs sit in more than one cell; the first is kept",
            call. = FALSE)
  }

  ebd_data %>%
    left_join(select(info, -n_cells), by = c("SAMPLING.EVENT.IDENTIFIER" = "list_id")) %>%
    relocate(district, districts, any_of(c("subcell_v1", "subcell_v2")), cell_id)
}

#one row per zero-species checklist, with every species column empty
#zero_species = TRUE marks these rows; ALL.SPECIES.REPORTED = TRUE so they count as complete lists
zero_species_rows <- function(list_ids) {
  tibble(SAMPLING.EVENT.IDENTIFIER = list_ids,
         ALL.SPECIES.REPORTED      = TRUE,
         zero_species              = TRUE)
}

#converts the columns of `x` to the types they have in `template` (the ebd pull), so the rows
#can be bound together; columns that are not in the ebd pull are dropped
match_column_types <- function(x, template) {
  for (col in intersect(names(x), names(template))) {
    t <- template[[col]]
    v <- x[[col]]
    x[[col]] <- if (inherits(t, "POSIXct"))       lubridate::parse_date_time(as.character(v), c("Ymd HMS", "Ymd HM", "Ymd"),
                                                                             tz = attr(t, "tzone") %||% "", quiet = TRUE)
                else if (inherits(t, "Date"))     as.Date(as.character(v))
                else if (inherits(t, "difftime")) hms::as_hms(as.character(v))
                else if (is.logical(t))           as.logical(if (is.character(v)) suppressWarnings(coalesce(as.logical(v), as.logical(as.numeric(v)))) else v)
                else if (is.integer(t))           as.integer(v)
                else if (is.numeric(t))           as.numeric(v)
                else                              as.character(v)
  }
  select(x, any_of(names(template)))
}

#rows of extra_ebd_lists from the local file (eBird export: .txt tab-separated, .csv or .rds)
#column names are converted to the ebd style ("SAMPLING EVENT IDENTIFIER" -> SAMPLING.EVENT.IDENTIFIER)
read_extra_ebd <- function(file, list_ids, template) {
  if (length(list_ids) == 0) return(template[0, ])
  if (!file.exists(file)) {
    warning("Local file ", file, " not found; ", length(list_ids),
            " checklists are missing from the data: ", paste(list_ids, collapse = ", "), call. = FALSE)
    return(template[0, ])
  }

  extra <- switch(tolower(tools::file_ext(file)),
                  rds = readRDS(file),
                  csv = read_csv(file, col_types = cols(.default = "c")),
                  read_tsv(file, col_types = cols(.default = "c"), quote = ""))
  names(extra) <- toupper(str_replace_all(str_trim(names(extra)), "[ _]+", "."))

  extra <- filter(extra, SAMPLING.EVENT.IDENTIFIER %in% list_ids)

  missing <- setdiff(list_ids, extra$SAMPLING.EVENT.IDENTIFIER)
  if (length(missing) > 0) {
    warning(length(missing), " checklists not found in ", file, ": ",
            paste(missing, collapse = ", "), call. = FALSE)
  }

  match_column_types(as_tibble(extra), template)
}

#ebd rows for the lists + zero-species rows + rows from the local file, then the sheet info
build_ebd <- function(lists, df_name = deparse(substitute(lists))) {
  list_ids <- unique(lists$list_id)
  from_ebd <- get_ebd_for_lists(setdiff(list_ids, c(zero_species_lists, extra_ebd_lists)), df_name)

  bind_rows(from_ebd,
            zero_species_rows(intersect(list_ids, zero_species_lists)),
            read_extra_ebd(extra_ebd_file, intersect(list_ids, extra_ebd_lists), from_ebd)) %>%
    mutate(zero_species = coalesce(zero_species, FALSE)) %>%
    add_list_info(lists)
}

#later this function will be changed to pull lists from the project data rather than EBD

kba_ebd_wet_v1 <- build_ebd(kba_lists_wet_v1)
kba_ebd_wet_v2 <- build_ebd(kba_lists_wet_v2)

# kba_ebd_dry_v1 <- get_ebd_for_lists(kba_list_ids_dry_v1)
# kba_ebd_dry_v2 <- get_ebd_for_lists(kba_list_ids_dry_v2)

saveRDS(kba_ebd_wet_v1, "data/kba_ebd_wet_v1.rds")
saveRDS(kba_ebd_wet_v2, "data/kba_ebd_wet_v2.rds")

# saveRDS(kba_ebd_dry_v1, "data/kba_ebd_dry_v1.rds")
# saveRDS(kba_ebd_dry_v2, "data/kba_ebd_dry_v2.rds")
