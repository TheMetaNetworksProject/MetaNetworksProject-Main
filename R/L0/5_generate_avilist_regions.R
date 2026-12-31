# TITLE:            5_generate_avilist_regions.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar
# COLLABORATORS:
# DATA INPUT:       (1) AviList-v2026-20Oct2026-extended-version.xlsx, from
#                       avilist.org.
#                   (2) Avibase regional checklists saved as local .html, one
#                       per region, reported in AviList 2026 nomenclature.
#                   (3) ./docs/master_metanetworks_avilist2026_crosswalk.csv --
#                       the published MetaNetworks -> AviList v2026 crosswalk,
#                       one row per MetaNetworks name.
#                   (4) ./R/L0/5_manually_excluded_from_avibase.csv -- a hand-
#                       maintained list of AviList scientific names that are not
#                       to be treated as focal taxa, whatever the regional
#                       checklists say about them. See MANUAL EXCLUSIONS below.
# DATA OUTPUT:      ./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv
#                     -- the crosswalk's published columns plus one logical
#                     occurrence column per region, its status_ companion,
#                     IUCN_Red_List_Category, and the manually_excluded flag.
#                     One row per AviList taxon at any rank, in any region or
#                     none, including taxa with no MetaNetworks record.
#                   ./docs/master_metanetworks_avilist2026_crosswalk_canada_ak_conus.csv
#                     -- the same, restricted to one region. Occurrence columns
#                     include canada_ak_conus, assembled from the Canada,
#                     Alaska and CONUS checklists; see COMBINED REGIONS below.
#                   ./R/L0/missing_cac_species_avilist_2026.csv -- species
#                     established on at least one of the Canada, Alaska or
#                     CONUS checklists that MetaNetworks has never recorded.
#                     Species listed only as rare, accidental, extinct or
#                     extirpated in all three are left out.
# DATE:             initiated: 10 December 2026; updated for AviList v2026
#                   14 December 2026; manual exclusions added 29 December 2026
# OVERVIEW:         Flags each AviList v2026 taxon by whether it occurs in each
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
#                   COLUMN NAMES: AviList v2026 renamed every column in the
#                   workbook ("SCIENTIFIC NAME", "RANK", "AVIBASE ID", and so
#                   on). Rather than spell the new names throughout, the
#                   workbook is renamed once on read to the internal names the
#                   rest of this script uses -- see avilist_col_map in Inputs.
#                   A future release is then a change to that one block.
#
#                   COMBINED REGIONS: a region's flag normally comes from its
#                   own Avibase checklist. canada_ak_conus does not, because
#                   Avibase publishes no checklist covering exactly Canada,
#                   Alaska and the lower 48 -- its two nearest equivalents are
#                   both wider ("North America (US + CA)" is whole-country, and
#                   the American Birding Association checklist includes Hawaii
#                   despite its own description saying otherwise). So that one
#                   column is assembled from the three checklists Avibase does
#                   publish, in the "Combine regions" block below.
#                   After that block it is an ordinary region. It has a flag
#                   column and a status_ column like every other region, and
#                   nothing downstream knows or cares where it came from.
#
#                   OCCURS vs ESTABLISHED: every region carries two logical
#                   columns. <region> is TRUE where the checklist lists the
#                   species at all. established_<region> is TRUE where it does
#                   so with a status that is not marginal (see
#                   marginal_status_pattern) -- present, and not only as a rare,
#                   accidental, extinct or extirpated record.
#                   Both are plain booleans, so a combined region is the OR of
#                   its components for each: a species counts as established in
#                   canada_ak_conus when it is established in at least one of
#                   the three. Nothing has to decide which of three conflicting
#                   status strings wins, because no combined status string is
#                   built. The three status_ columns are kept as they are, so
#                   any established_ flag can be checked against them.
#
#                   MANUAL EXCLUSIONS: some species are established in the
#                   region but are still not taxa the project intends to collect
#                   data for. Those are listed by scientific name in
#                   5_manually_excluded_from_avibase.csv and get
#                   manually_excluded = TRUE here.
#                   The exclusion is a separate column rather than an edit to
#                   the established_ flags, because the two record different
#                   things: established_ is what the Avibase checklists say
#                   about the species, and manually_excluded is a decision the
#                   project made about it. Overwriting the first with the second
#                   would leave a flag that contradicts the status_ columns it
#                   was computed from, and there would be no way to tell a
#                   species that was excluded on purpose from one the checklists
#                   never listed.
#                   So the focal species list below filters on both, while
#                   anything auditing the checklists reads established_ alone.
#                   Exclusions are matched on the binomial, so a subspecies
#                   inherits its parent species' exclusion in the same way it
#                   inherits that species' regional flags. Genus rows and above
#                   stay NA, since the list only ever names species.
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
#                   The workbook is read with col_types = "text" for the same
#                   reason: readxl guessing a type differently here than in
#                   script 4 would produce ids that do not match.
#
#                   EXTRACT REGION: the single-region extract is built for
#                   whichever region extract_region names. Set it once, in
#                   Inputs; everything downstream reads it, so switching the
#                   extract to another region is a one-line change. Any region
#                   is a valid choice, canada_ak_conus included.
#
#                   CHECKLIST COLUMNS: the checklist_* columns describe the
#                   AviList concept, not the MetaNetworks record, so they are
#                   filled from AviList for every row. Only the MetaNetworks and
#                   GBIF columns (raw_name, query_name, final_*) stay NA where
#                   MetaNetworks has no record of a taxon.
#
#                   SPECIES CODES: checklist_cornell_code is AviList's
#                   eBird/Clements code, filled at species rank only -- NA above
#                   species and NA at subspecies, matching
#                   checklist_load_avilist_2026(). A subspecies row does not
#                   inherit its parent's code. It is a label for joining out to
#                   eBird/BBS, never a key: joining on it drops every row that
#                   is not a species.
# REQUIRES:         4_harmonize_names_to_checklist.R, 4a_avilist_2026_adapter.R
#                   and 4b_reconcile_checklist_versions.R must have produced a
#                   fully reviewed v2026 crosswalk.
#                   ./R/L0/4_5_aux_make_checklist_id.R for
#                   checklist_clean_avibase_id(), checklist_clean_blank() and
#                   checklist_mint_id().
#                   ./R/auxiliary_scripts/aux_scrape_avibase.R for
#                   read_avibase(). dplyr, purrr, stringr, readxl, tibble.
# NOTES:            v2026 publishes an English name at order and family rank,
#                   which v2025 did not. checklist_common_name is therefore
#                   filled above species now, where it used to be NA.
#                   The crosswalk holds one row per MetaNetworks name, so
#                   several names can resolve to one taxon and a taxon can
#                   appear on more than one row of the output.
#                   Names the crosswalk could not resolve to an AviList concept
#                   (unmatched, confirmed_no_match) have no checklist_id and so
#                   do not appear here at all.
#                   The v2026 crosswalk's split columns (was_split,
#                   split_alternative_names, ...) are carried through, and stay
#                   NA on taxa MetaNetworks has no record of, since there is no
#                   record there to be ambiguous about.
#                   A name in the manual exclusion list that matches no AviList
#                   species does nothing and is not reported. If the list is
#                   edited often, consider checking it against species_flags$
#                   flag_key before the exclusion block below.

library(dplyr)
library(purrr)
library(stringr)

source("./R/auxiliary_scripts/aux_scrape_avibase.R")
source("./R/L0/4_5_aux_make_checklist_id.R")


# ---- Inputs -----------------------------------------------------------------

# AviList v2026 column name -> the internal name this script uses.
# Written as c(internal_name = "WORKBOOK NAME"), the same direction as
# dplyr::rename(new = old). The internal names are the v2025 spellings, so the
# body of this script did not have to change when the workbook did.
avilist_col_map <- c(
  Taxon_rank = "RANK",
  Order = "ORDER",
  Family = "FAMILY",
  Scientific_name = "SCIENTIFIC NAME",
  English_name_AviList = "ENGLISH NAME: AVILIST",
  Species_code_Cornell = "SPECIES CODE CORNELL LAB",
  IUCN_Red_List_Category = "IUCN RED LIST CATEGORY",
  AvibaseID = "AVIBASE ID"
)

avilist_path <- "./docs/checklists/AviList-v2026-20Oct2026-extended-version.xlsx"
avilist_sheet <- "AviList v2026"

# col_types = "text" matches script 4's adapter, so a checklist_id minted here
# is character-for-character the one on a crosswalk row.
avilist_raw <- readxl::read_excel(
  path = avilist_path,
  sheet = avilist_sheet,
  col_types = "text"
)

# Fail loudly and name the missing columns, rather than letting a renamed
# workbook surface later as a column full of NAs.
missing_cols <- setdiff(avilist_col_map, names(avilist_raw))
if (length(missing_cols) > 0) {
  stop(
    "5_generate_avilist_regions.R: ",
    avilist_path,
    " sheet \"",
    avilist_sheet,
    "\" has no column(s): ",
    paste(missing_cols, collapse = ", "),
    ". Those are the AviList v2026 spellings; update avilist_col_map if this ",
    "is a different release.",
    call. = FALSE
  )
}

# checklist_id is minted by the same functions script 4 used, so an id built
# here and one carried on a crosswalk row are the same string.
avilist <- avilist_raw |>
  rename(all_of(avilist_col_map)) |>
  mutate(
    avibase_id = checklist_clean_blank(AvibaseID),
    checklist_id = checklist_mint_id(
      avibase_id,
      tolower(trimws(Taxon_rank)),
      str_squish(Scientific_name)
    )
  )

crosswalk <- read.csv(
  "./docs/master_metanetworks_avilist2026_crosswalk.csv"
)

# A crosswalk written before checklist_cornell_code was added would otherwise
# fail inside the mutate() far below, as "object not found" with no hint of
# which file is stale.
if (!"checklist_cornell_code" %in% names(crosswalk)) {
  stop(
    "5_generate_avilist_regions.R: the crosswalk has no ",
    "checklist_cornell_code column. It predates that column being added -- ",
    "re-run 4_harmonize_names_to_checklist.R and ",
    "4b_reconcile_avilist_versions.R to republish it.",
    call. = FALSE
  )
}

# Species the project has decided not to treat as focal taxa, listed by AviList
# scientific name. Hand-maintained, read here so the decision travels with the
# crosswalk instead of being applied separately by each consumer.
# The names are squished so that stray double spaces in the file still match.
# If the name column in the CSV is called something other than checklist_name,
# change it on the manual_removals$ line below and nowhere else.
manual_removals <- read.csv(
  "./R/L0/5_manually_excluded_from_avibase.csv",
  na.strings = c("NA", "")
)

manually_excluded_names <- str_squish(manual_removals$ScientificName)

# Region registry. Adding a region means adding one row here.
#   region_code - region label as Avibase presents it
#   flag_col    - name of the logical occurrence column created for the region
#   path        - local saved copy of the Avibase checklist page
regions <- tibble::tribble(
  ~region_code                   , ~flag_col , ~path                                                                                      ,
  "Canada"                       , "canada"  , "./docs/checklists/Avibase bird checklist - Canada_Avilist2026.html"                       ,
  "Alaska"                       , "alaska"  , "./docs/checklists/Avibase bird checklist - Alaska_Avilist2026.html"                       ,
  "CONUS"                        , "conus"   , "./docs/checklists/Avibase bird checklist - US lower 48_Avilist2026.html"                  ,
  "American Birding Association" , "aba"     , "./docs/checklists/Avibase bird checklist - American Birding Association_Avilist2026.html" ,
)

region_cols <- regions$flag_col
status_cols <- paste0("status_", regions$flag_col)

# Statuses meaning the species is only marginally present where a checklist
# reports it. Read once per region, to turn each region's status column into
# an established_<region> logical; see OCCURS vs ESTABLISHED in the header.
marginal_status_pattern <- regex("rare|extinct|extirpat", ignore_case = TRUE)

# Which region the single-region extract at the bottom is built for. Any of
# region_cols is valid, including the combined canada_ak_conus. Checked after
# the combine block below, once region_cols is complete.
extract_region <- "canada_ak_conus"

checklist_source_label <- "avilist_2026"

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


# ---- Combine regions --------------------------------------------------------

# For each region, whether the species is established there: listed by the
# checklist, and not listed only as rare, accidental, extinct or extirpated.
#
# A missing status counts as established rather than marginal. The checklist
# reporting a species with no status attached says it occurs; it does not say
# the occurrence is marginal, and assuming so would quietly drop species.
for (region in region_cols) {
  status <- species_flags[[paste0("status_", region)]]
  species_flags[[paste0("established_", region)]] <-
    species_flags[[region]] &
    !(!is.na(status) & str_detect(status, marginal_status_pattern))
}

# canada_ak_conus: Canada + Alaska + the lower 48. Built here because Avibase
# publishes no checklist for exactly that area; see COMBINED REGIONS in the
# header. Both columns are a plain OR of the three components -- occurring in
# any of them is occurring in the combination, and being established in any of
# them is being established in the combination.
species_flags$canada_ak_conus <- species_flags$canada |
  species_flags$alaska |
  species_flags$conus

species_flags$established_canada_ak_conus <- species_flags$established_canada |
  species_flags$established_alaska |
  species_flags$established_conus

# From these lines on canada_ak_conus is an ordinary region. It has no status_
# column of its own, which is the only way it differs, and nothing reads one.
region_cols <- c(region_cols, "canada_ak_conus")
established_cols <- paste0("established_", region_cols)

if (!extract_region %in% region_cols) {
  stop(
    "5_generate_avilist_regions.R: extract_region \"",
    extract_region,
    "\" is not one of: ",
    paste(region_cols, collapse = ", "),
    call. = FALSE
  )
}


# ---- Manual exclusions ------------------------------------------------------

# Mark the species listed in 5_manually_excluded_from_avibase.csv. This records
# a project decision and leaves the checklist evidence alone: the established_
# flags above still say what Avibase reports, and the focal species list at the
# bottom filters on both columns together. See MANUAL EXCLUSIONS in the header.
#
# The flag sits on species_flags rather than on the AviList table so that it
# travels with the regional flags: subspecies rows read their parent species'
# row from this table further down, and so inherit the exclusion for free.
species_flags$manually_excluded <- species_flags$flag_key %in%
  manually_excluded_names

# Genus-rank truth table, keyed on the genus name: TRUE where any species of
# the genus occurs in the region. Emptied when the switch is off, so genus rows
# find no match and keep the NA that every rank above species carries. No
# status_ columns -- a genus spans many statuses, so bind_rows leaves them NA,
# and no manually_excluded either: exclusions are only ever listed at species
# rank, so there is nothing to carry up to a genus.
genus_flags <- species_flags |>
  mutate(flag_key = word(flag_key, 1)) |>
  group_by(flag_key) |>
  summarise(
    across(all_of(c(region_cols, established_cols)), any),
    .groups = "drop"
  )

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
  # any_of rather than all_of: these vectors now include the combined
  # canada_ak_conus and every established_ column, none of which avilist_joined
  # carries -- they are built on species_flags, not read from a checklist. The
  # columns that ARE here are dropped; the rest are ignored.
  select(-any_of(c(region_cols, established_cols, status_cols))) |>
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
  # checklist_load_avilist_2026(): names squished, rank lowercased, genus the
  # first token of the name, species the first two.
  mutate(
    checklist_source = coalesce(checklist_source, checklist_source_label),
    checklist_name = coalesce(checklist_name, str_squish(Scientific_name)),
    # v2026 publishes an English name at order and family rank too, so this now
    # fills above species where in v2025 it stayed NA.
    checklist_common_name = coalesce(
      checklist_common_name,
      str_squish(English_name_AviList)
    ),
    checklist_cornell_code = as.character(checklist_cornell_code),
    checklist_rank = coalesce(checklist_rank, tolower(trimws(Taxon_rank))),
    checklist_order = coalesce(checklist_order, str_squish(Order)),
    checklist_family = coalesce(checklist_family, str_squish(Family)),
    checklist_genus = coalesce(
      checklist_genus,
      if_else(
        checklist_rank %in% c("genus", "species", "subspecies"),
        word(str_squish(Scientific_name), 1),
        NA_character_
      )
    ),
    checklist_species = coalesce(checklist_species, parent_name)
  ) |>
  # manually_excluded is NA above species rank. The exclusion list names
  # species, so there is nothing to assess on a genus, family or order row.
  select(
    any_of(names(crosswalk)),
    IUCN_Red_List_Category,
    all_of(region_cols),
    all_of(established_cols),
    all_of(status_cols),
    manually_excluded
  )

write.csv(
  regional_crosswalk,
  "./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv",
  row.names = FALSE,
  na = ""
)


# ---- Single-region extract --------------------------------------------------

# The columns are already correct, so this is a filter plus dropping the other
# regions' occurrence columns. Rows with an NA flag are dropped here, as an
# unassessable rank is not evidence of occurrence.
# .data[[extract_region]] rather than a bare column name, so the region is set
# once in Inputs instead of being spelled out several times down here.
#
# manually_excluded is kept but not filtered on, so this file stays a record of
# the region rather than of the collection plan. The focal species list below is
# where the exclusions are applied.
#
# The status_ columns are kept whichever region is extracted. They are what
# the established_ flags were computed from, so keeping them is what makes
# established_canada_ak_conus auditable: a reader can see that a species was
# dropped because all three checklists call it accidental, rather than taking
# the flag on trust.
cac_crosswalk <- regional_crosswalk |>
  filter(.data[[extract_region]]) |>
  select(
    -any_of(c(
      setdiff(region_cols, extract_region),
      setdiff(established_cols, paste0("established_", extract_region))
    ))
  ) |>
  filter(established_canada_ak_conus == TRUE)

write.csv(
  cac_crosswalk,
  "./docs/master_metanetworks_avilist2026_crosswalk_canada_ak_conus.csv",
  row.names = FALSE,
  na = ""
)

# Focal species list for Canada, Alaska, and CONUS: every AviList species
# established in the region that has not been manually excluded. This is the
# list the data paper's coverage is measured against.
# Taxon_rank, not checklist_rank -- this table carries the AviList workbook's
# own columns, renamed in Inputs; checklist_rank is only added further up when
# the crosswalk is attached.
cac_focal_species_list <- avilist_with_regions |>
  filter(
    tolower(Taxon_rank) == "species",
    .data[[paste0("established_", extract_region)]],
    !manually_excluded
  )

# write.csv(
#   cac_filtered,
#   "./R/L0/missing_cac_species_avilist_2026.csv",
#   row.names = FALSE
# )
