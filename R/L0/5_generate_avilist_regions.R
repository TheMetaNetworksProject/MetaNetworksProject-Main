# TITLE:            generate_avilist_regions.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar
# COLLABORATORS:
# DATA INPUT:       (1) AviList-v2025-11Jun-extended.xlsx, from avilist.org.
#                   (2) Avibase regional checklists saved as local .html, one
#                       per region, reported in AviList 2025 nomenclature.
#                   (3) ./docs/master_metanetworks_avilist_crosswalk.csv --
#                       the published MetaNetworks -> AviList crosswalk, one
#                       row per MetaNetworks name.
# DATA OUTPUT:      ./docs/master_metanetworks_avilist_crosswalk_with_regions.csv
#                     -- the crosswalk's published columns plus one logical
#                     occurrence column per region, its status_ companion, and
#                     IUCN_Red_List_Category. One row per AviList taxon
#                     occurring in at least one region, including taxa with no
#                     MetaNetworks record.
#                   ./docs/master_metanetworks_avilist_crosswalk_canada_ak_conus.csv
#                     -- the same, restricted to one region.
# DATE:             initiated: 10 December 2026
# OVERVIEW:         Flags each AviList v2025 taxon by whether it occurs in each
#                   region of interest, then attaches the crosswalk.
#
#                   Occurrence is assigned on the AviList checklist rather than
#                   on the crosswalk. A regional species MetaNetworks has never
#                   recorded has no crosswalk row, so anchoring on the crosswalk
#                   would drop it; anchoring on AviList keeps it, which is what
#                   makes regional coverage countable.
#
#                   RANKS: the regional checklists are species-level. Species
#                   rows are flagged directly, subspecies rows inherit their
#                   parent species' flags, and ranks above species stay NA and
#                   are therefore excluded from the output.
#
#                   CHECKLIST COLUMNS: the checklist_* columns describe the
#                   AviList concept, not the MetaNetworks record, so they are
#                   filled from AviList for every row. Only the MetaNetworks and
#                   GBIF columns (raw_name, query_name, final_*) stay NA where
#                   MetaNetworks has no record of a species. Derivations here
#                   mirror checklist_load_avilist() in
#                   4_harmonize_names_to_checklist.R so that a filled value and
#                   a matched one are identical.
#
#                   IDENTIFIERS: the crosswalk's own avibase_id is consumed by
#                   the join and replaced by AviList's, so it is populated on
#                   every row rather than only on matched ones.
# REQUIRES:         4_harmonize_names_to_checklist.R must have produced a fully
#                   reviewed crosswalk. ./R/auxiliary_scripts/aux_scrape_avibase.R
#                   for read_avibase(). dplyr, purrr, stringr, readxl, tibble.
# NOTES:            AviList column names changed in v2026 ("SCIENTIFIC NAME",
#                   "RANK", "AVIBASE ID"), so that release needs its own column
#                   mapping here as well as its own adapter in script 4.
#                   The crosswalk holds one row per MetaNetworks name, so
#                   several names can resolve to one Avibase ID and a species
#                   can appear on more than one row of the output.

library(dplyr)
library(purrr)
library(stringr)

source("./R/auxiliary_scripts/aux_scrape_avibase.R")


# ---- Inputs -----------------------------------------------------------------

avilist <- readxl::read_excel(
  path = "./docs/checklists/AviList-v2025-11Jun-extended.xlsx",
  sheet = "AviList v2025 extended"
)

crosswalk <- read.csv("./docs/master_metanetworks_avilist_crosswalk.csv")

# Region registry. Adding a region means adding one row here.
#   region_code - region label as Avibase presents it
#   flag_col    - name of the logical occurrence column created for the region
#   path        - local saved copy of the Avibase checklist page
regions <- tibble::tribble(
  ~region_code              , ~flag_col         , ~path                                                                   ,
  "Nearctic"                , "nearctic"        , "./docs/checklists/Avibase bird checklist - Nearctic.html"              ,
  "North America (US + CA)" , "canada_ak_conus" , "./docs/checklists/Avibase bird checklist - North America (US+CA).html" ,
  "Central America"         , "central_america" , "./docs/checklists/Avibase bird checklist - Central America.html"       ,
  "Heredia"                 , "heredia"         , "./docs/checklists/Avibase bird checklist - Heredia.html"               ,
  "South America"           , "south_america"   , "./docs/checklists/Avibase bird checklist - South America.html"
)

region_cols <- regions$flag_col
status_cols <- paste0("status_", regions$flag_col)

checklist_source_label <- "avilist_2025"


# ---- Read and join the regional checklists ----------------------------------

#' Read one Avibase regional checklist, returning one row per species with a
#' TRUE occurrence flag named flag_col and its status renamed to status_<flag_col>.
read_region_checklist <- function(path, region_code, flag_col) {
  read_avibase(region_code = region_code, url = path) |>
    select(common_name, scientific_name, family, status) |>
    mutate("{flag_col}" := TRUE) |>
    rename("status_{flag_col}" := status)
}

#' Left-join one regional checklist onto AviList.
#' relationship = "many-to-one" errors if a checklist repeats a scientific name,
#' which would otherwise duplicate AviList rows.
left_join_avilist <- function(avilist, df) {
  left_join(
    avilist,
    df,
    join_by(
      English_name_AviList == common_name,
      Scientific_name == scientific_name,
      Family == family
    ),
    relationship = "many-to-one"
  )
}

region_checklists <- pmap(
  list(regions$path, regions$region_code, regions$flag_col),
  read_region_checklist
)

# Avibase reports these lists in AviList nomenclature, so every regional name
# should match an AviList row. An unmatched one would arrive as NA and be
# recorded as absent from the region, indistinguishable from a true absence.
walk2(region_checklists, regions$region_code, \(df, region_code) {
  unmatched <- anti_join(
    df,
    avilist,
    join_by(
      common_name == English_name_AviList,
      scientific_name == Scientific_name,
      family == Family
    )
  )
  if (nrow(unmatched) > 0) {
    print(as.data.frame(unmatched[, c(
      "common_name",
      "scientific_name",
      "family"
    )]))
    stop(
      nrow(unmatched),
      " name(s) in '",
      region_code,
      "' did not match AviList"
    )
  }
})

avilist_joined <- reduce(region_checklists, left_join_avilist, .init = avilist)


# ---- Resolve flags by rank --------------------------------------------------

# Species-rank truth table: a matched row occurs in the region, an unmatched row
# does not. This is the only place FALSE is assigned, keeping "absent from the
# region" distinct from "rank too coarse to assess", which stays NA.
species_flags <- avilist_joined |>
  filter(tolower(Taxon_rank) == "species") |>
  mutate(across(all_of(region_cols), \(x) !is.na(x))) |>
  select(
    parent_name = Scientific_name,
    all_of(region_cols),
    all_of(status_cols)
  )

# Each row's key into that table: species use their own binomial, subspecies the
# first two tokens of their trinomial, higher ranks nothing. parent_name is also
# what checklist_species holds, so it is reused for that fill below.
avilist_with_regions <- avilist_joined |>
  mutate(
    parent_name = case_when(
      tolower(Taxon_rank) == "species" ~ str_squish(Scientific_name),
      tolower(Taxon_rank) == "subspecies" ~ word(
        str_squish(Scientific_name),
        1,
        2
      )
    )
  ) |>
  select(-all_of(region_cols), -all_of(status_cols)) |>
  left_join(species_flags, by = "parent_name")


# ---- Attach the crosswalk ---------------------------------------------------

# Every taxon occurring in at least one region, with its crosswalk record where
# one exists. Ranks above species carry NA flags and are excluded here.
# relationship = "one-to-many": the crosswalk is keyed on MetaNetworks name, so
# several of its rows can share one Avibase ID.
regional_crosswalk <- avilist_with_regions |>
  filter(if_any(all_of(region_cols), \(x) !is.na(x) & x)) |>
  left_join(
    crosswalk,
    join_by(AvibaseID == avibase_id),
    relationship = "one-to-many"
  ) |>
  rename(avibase_id = AvibaseID) |>
  # The checklist_ columns describe the AviList concept, so they are filled for
  # rows MetaNetworks has no record of. coalesce() leaves anything the checklist
  # hop already resolved untouched, manual matches included. Derivations match
  # checklist_load_avilist(): names squished, rank lowercased, genus the first
  # token of the name, species the first two.
  mutate(
    checklist_source = coalesce(checklist_source, checklist_source_label),
    checklist_id = coalesce(checklist_id, avibase_id),
    checklist_name = coalesce(checklist_name, str_squish(Scientific_name)),
    checklist_rank = coalesce(checklist_rank, tolower(trimws(Taxon_rank))),
    checklist_order = coalesce(checklist_order, str_squish(Order)),
    checklist_family = coalesce(checklist_family, str_squish(Family)),
    checklist_genus = coalesce(
      checklist_genus,
      word(str_squish(Scientific_name), 1)
    ),
    checklist_species = coalesce(checklist_species, parent_name)
  ) |>
  select(
    any_of(names(crosswalk)),
    IUCN_Red_List_Category,
    all_of(region_cols),
    all_of(status_cols)
  )

write.csv(
  regional_crosswalk,
  "./docs/master_metanetworks_avilist_crosswalk_with_regions.csv",
  row.names = FALSE,
  na = ""
)


# ---- Single-region extract --------------------------------------------------

# The columns are already correct, so this is a filter plus dropping the other
# regions' flag and status columns.
cac_crosswalk <- regional_crosswalk |>
  filter(canada_ak_conus) |>
  select(
    -any_of(c(
      setdiff(region_cols, "canada_ak_conus"),
      setdiff(status_cols, "status_canada_ak_conus")
    ))
  )

write.csv(
  cac_crosswalk,
  "./docs/master_metanetworks_avilist_crosswalk_canada_ak_conus.csv",
  row.names = FALSE,
  na = ""
)

drop_pattern <- regex("rare|extinct|extirpat", ignore_case = TRUE)

cac_filtered <- cac_crosswalk |>
  filter(
    checklist_rank == "species",
    !str_detect(status_canada_ak_conus, drop_pattern),
    is.na(raw_name)
  )

write.csv(
  cac_filtered,
  "./R/L0/missing_cac_species_avilist_2025.csv",
  row.names = F
)
