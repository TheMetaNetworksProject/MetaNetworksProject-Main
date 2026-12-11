# TITLE:            5_generate_avilist_regions.R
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
#                     IUCN_Red_List_Category. One row per AviList taxon at any
#                     rank, in any region or none, including taxa with no
#                     MetaNetworks record.
#                   ./docs/master_metanetworks_avilist_crosswalk_canada_ak_conus.csv
#                     -- the same, restricted to one region.
#                   ./R/L0/missing_cac_species_avilist_2025.csv -- regional
#                     species MetaNetworks has never recorded.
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
#                   The output is not filtered by region. The flags carry that
#                   information, so a consumer wanting only regional taxa
#                   filters on them, while one joining the full MetaNetworks
#                   name list still finds every taxon.
#
#                   RANKS: the regional checklists are species-level. Species
#                   rows are flagged directly and subspecies rows inherit their
#                   parent species' flags. Genus rows inherit the union of
#                   their species' flags only when
#                   ascribe_regions_to_genus_ranks is TRUE; see that switch
#                   below. Family and order rows are never flagged and stay NA,
#                   which reads as "no rank fine enough to assess", distinct
#                   from the FALSE that means "assessed, and absent".
#
#                   KEYS: the crosswalk is joined on checklist_id, not
#                   avibase_id. AviList publishes Avibase ids at species and
#                   subspecies rank only, so joining on avibase_id silently
#                   drops every genus-and-above row. checklist_id is the real
#                   Avibase id where there is one and a minted
#                   "avilist:<rank>:<name>" above species, so it is populated at
#                   every rank. It is derived here by the same functions script
#                   4 used to build the crosswalk, so the two agree exactly.
#
#                   CHECKLIST COLUMNS: the checklist_* columns describe the
#                   AviList concept, not the MetaNetworks record, so they are
#                   filled from AviList for every row. Only the MetaNetworks and
#                   GBIF columns (raw_name, query_name, final_*) stay NA where
#                   MetaNetworks has no record of a taxon. AviList publishes
#                   English names at species rank only, so
#                   checklist_common_name is NA above it.
# REQUIRES:         4_harmonize_names_to_checklist.R must have produced a fully
#                   reviewed crosswalk.
#                   ./R/auxiliary_scripts/aux_checklist_identifiers.R for
#                   checklist_clean_avibase_id() and checklist_mint_id().
#                   ./R/auxiliary_scripts/aux_scrape_avibase.R for
#                   read_avibase(). dplyr, purrr, stringr, readxl, tibble.
# NOTES:            AviList column names changed in v2026 ("SCIENTIFIC NAME",
#                   "RANK", "AVIBASE ID"), so that release needs its own column
#                   mapping here as well as its own adapter in script 4.
#                   The crosswalk holds one row per MetaNetworks name, so
#                   several names can resolve to one taxon and a taxon can
#                   appear on more than one row of the output.
#                   Names the crosswalk could not resolve to an AviList concept
#                   (unmatched, confirmed_no_match) have no checklist_id and so
#                   do not appear here at all.

library(dplyr)
library(purrr)
library(stringr)

source("./R/auxiliary_scripts/aux_scrape_avibase.R")
source("./R/L0/4_5_aux_make_checklist_id.R")


# ---- Inputs -----------------------------------------------------------------

# checklist_id is minted by the same functions script 4 used, so an id built
# here and one carried on a crosswalk row are the same string.
avilist <- readxl::read_excel(
  path = "./docs/checklists/AviList-v2025-11Jun-extended.xlsx",
  sheet = "AviList v2025 extended"
) |>
  mutate(
    avibase_id = checklist_clean_avibase_id(AvibaseID),
    checklist_id = checklist_mint_id(
      avibase_id,
      tolower(trimws(Taxon_rank)),
      str_squish(Scientific_name)
    )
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

# Whether a genus row inherits the union of its species' regional flags.
#
# TRUE makes a genus-level record ("Buteo sp.") count as occurring anywhere the
# genus occurs. That is an assumption about what the record could have been, not
# something the data states, so it is a switch rather than a default.
#
# The ascription stops at genus deliberately. A family or order can span every
# continent, so inheriting upward past genus would place every order-level
# record in every regional subset, which says nothing.
ascribe_regions_to_genus_ranks <- FALSE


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

# Species-rank truth table, keyed on the binomial: a matched row occurs in the
# region, an unmatched row does not. This is the only place FALSE is assigned,
# keeping "absent from the region" distinct from "rank too coarse to assess",
# which stays NA.
species_flags <- avilist_joined |>
  filter(tolower(Taxon_rank) == "species") |>
  mutate(across(all_of(region_cols), \(x) !is.na(x))) |>
  select(
    flag_key = Scientific_name,
    all_of(region_cols),
    all_of(status_cols)
  ) |>
  mutate(flag_key = str_squish(flag_key))

# Genus-rank truth table, keyed on the genus name: TRUE where any species of
# the genus occurs in the region. Emptied when the switch is off, so genus rows
# find no match and keep the NA that every rank above species carries. No
# status_ columns -- a genus spans many statuses, so bind_rows leaves them NA.
genus_flags <- species_flags |>
  mutate(flag_key = word(flag_key, 1)) |>
  group_by(flag_key) |>
  summarise(across(all_of(region_cols), any), .groups = "drop")

if (!ascribe_regions_to_genus_ranks) {
  genus_flags <- genus_flags[0, ]
}

# Genus keys are one word and species keys two, so the two tables cannot
# collide on a key.
flags <- bind_rows(species_flags, genus_flags)

# Each row's key into that table: species their own binomial, subspecies the
# first two tokens of their trinomial, genus their own name, higher ranks
# nothing. parent_name is kept separate because it also fills checklist_species
# below, which must stay NA above species.
avilist_with_regions <- avilist_joined |>
  mutate(
    parent_name = case_when(
      tolower(Taxon_rank) == "species" ~ str_squish(Scientific_name),
      tolower(Taxon_rank) == "subspecies" ~ word(
        str_squish(Scientific_name),
        1,
        2
      )
    ),
    flag_key = case_when(
      tolower(Taxon_rank) %in% c("species", "subspecies") ~ parent_name,
      tolower(Taxon_rank) == "genus" ~ str_squish(Scientific_name)
    )
  ) |>
  select(-all_of(region_cols), -all_of(status_cols)) |>
  left_join(flags, by = "flag_key")


# ---- Attach the crosswalk ---------------------------------------------------

# Every AviList taxon, in a region or not, with its crosswalk record where one
# exists.
# checklist_id is the join key because it is the only identifier populated at
# every rank; see KEYS in the header.
# The crosswalk's own avibase_id is dropped so it cannot collide with
# AviList's. They agree wherever the crosswalk matched, and AviList's is
# populated on rows MetaNetworks has no record of.
# relationship = "one-to-many": the crosswalk is keyed on MetaNetworks name, so
# several of its rows can share one taxon.
regional_crosswalk <- avilist_with_regions |>
  left_join(
    crosswalk |> select(-avibase_id),
    by = "checklist_id",
    relationship = "one-to-many"
  ) |>
  # The checklist_ columns describe the AviList concept, so they are filled for
  # rows MetaNetworks has no record of. coalesce() leaves anything the checklist
  # hop already resolved untouched, manual matches included. Derivations match
  # checklist_load_avilist(): names squished, rank lowercased, genus the first
  # token of the name, species the first two.
  mutate(
    checklist_source = coalesce(checklist_source, checklist_source_label),
    checklist_name = coalesce(checklist_name, str_squish(Scientific_name)),
    checklist_common_name = coalesce(
      checklist_common_name,
      str_squish(English_name_AviList)
    ),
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
# regions' flag and status columns. Rows with an NA flag are dropped here, as
# an unassessable rank is not evidence of occurrence.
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
