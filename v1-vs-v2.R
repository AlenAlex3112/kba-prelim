setwd("C:/Users/alena/Desktop/kba-prelim")

library(tidyverse)
library(googlesheets4)
library(sf)

cells <- read_sf("C:/Users/alena/Desktop/kba-prelim/kba-v1/Shapefile/Shapefile/KBA.Cells.shp")

source("private-kba.R")   # gs4_email and sheet IDs, kept out of git

gs4_auth(email = gs4_email, cache = TRUE)

kba_sheet_wet_v1 <- kba_feeder_sheets$wet_v1   
kba_sheet_wet_v2 <- kba_feeder_sheets$wet_v2


get_kba_list_ids <- function(feeder_id) {

  feeder <- read_sheet(feeder_id, range = "A:C", col_types = "c")

  district_sheets <- feeder %>%
    filter(.[[2]] == "1") %>%                    # column B = 1
    transmute(district = .[[1]], link = .[[3]])  # column C = link

  map2_dfr(district_sheets$district, district_sheets$link, function(district, link) {
    message("Reading ", district)
    cells <- range_read(link, sheet = "Birds Lists", range = "C2:F",
                        col_names = FALSE, col_types = "c", .name_repair = "minimal")
    values <- unlist(cells)
    values <- values[!is.na(values)]   # empty cells would otherwise come through as NA
    tibble(district = district,
           list_id  = str_extract_all(values, "S[0-9]{8,}") %>% unlist())
  })
}


#Map Subcell names from v1 to v2 using the "Coordinates" tab of each district sheet
#Column A = Subcell name, B:K = the 5 corner Longitude/Latitude pairs of the subcell
#Each v1 subcell is compared with every v2 subcell of the same district; match_pct is the
#share of the 10 values in B:K that are equal (10 of 10 = 100%, 9 of 10 = 90%, ...)

coord_digits <- 4   # values are rounded before comparing, so 8.291667 and 8.2916667 count as equal
                    # (subcells are ~0.0104 deg apart, so 4 decimals cannot merge two corners)

read_coordinates <- function(feeder_id) {
  feeder <- read_sheet(feeder_id, range = "A:C", col_types = "c")

  district_sheets <- feeder %>%
    filter(.[[2]] == "1") %>%
    transmute(district = .[[1]], link = .[[3]])

  map2_dfr(district_sheets$district, district_sheets$link, function(district, link) {
    message("Reading coordinates ", district)
    # B:K read as numbers so the full stored value is used, not the displayed one
    # (some v1 sheets display only 3 decimals: 76.552 instead of 76.55208)
    coords <- suppressWarnings(          # header row cannot be read as numbers
      range_read(link, sheet = "Coordinates", range = "A2:K",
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

subcell_map_wet <- map_subcells(coords_wet_v1, coords_wet_v2)

count(subcell_map_wet, match_pct)

write_csv(subcell_map_wet, "data/subcell_map_wet.csv")

#Pull list IDs from KBA sheets

kba_lists_wet_v1 <- get_kba_list_ids(kba_sheet_wet_v1)
kba_lists_wet_v2 <- get_kba_list_ids(kba_sheet_wet_v2)

#kba_lists_dry_v1 <- get_kba_list_ids(kba_sheet_dry_v1)
#kba_lists_dry_v2 <- get_kba_list_ids(kba_sheet_dry_v2)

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

#later this function will be changed to pull lists from the project data rather than EBD

kba_ebd_wet_v1 <- get_ebd_for_lists(kba_list_ids_wet_v1)
kba_ebd_wet_v2 <- get_ebd_for_lists(kba_list_ids_wet_v2)

# kba_ebd_dry_v1 <- get_ebd_for_lists(kba_list_ids_dry_v1)
# kba_ebd_dry_v2 <- get_ebd_for_lists(kba_list_ids_dry_v2)

saveRDS(kba_ebd_wet_v1, "data/kba_ebd_wet_v1.rds")
saveRDS(kba_ebd_wet_v2, "data/kba_ebd_wet_v2.rds")

# saveRDS(kba_ebd_dry_v1, "data/kba_ebd_dry_v1.rds")
# saveRDS(kba_ebd_dry_v2, "data/kba_ebd_dry_v2.rds")
