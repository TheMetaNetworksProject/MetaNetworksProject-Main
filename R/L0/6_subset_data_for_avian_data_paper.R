# TITLE:            6_subset_data_for_avian_data_paper.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       master_metanetworks_avilist2026_crosswalk_with_regions.csv - crosswalk
#                     (CSV) linking every resolvable MetaNetworks name to its AviList
#                     v2026 taxon, with an established_canada_ak_conus occurrence flag
#                     and a manually_excluded flag, produced by
#                     5_generate_avilist_regions.R
#                   complete_harmonized_metanetwork.csv - cleaned, harmonized interaction
#                     records (CSV) produced by 3_clean_data.R
# DATA OUTPUT:      na_interactions - in-memory data frame of bird-bird interactions in which
#                     at least one taxon occurs in Canada/Alaska/CONUS, carrying both the
#                     verbatim and AviList v2026 names, and a reduced column set
# DATE:             initiated: 11 December 2026; manual exclusions folded into the
#                   regional flag 29 December 2026
# OVERVIEW:         Builds the North American subset of the avian interaction database.
#                   Steps:
#                   (1) read the crosswalk and the harmonized interaction records;
#                   (2) keep bird-bird records from datasheet versions v1-v3;
#                   (3) keep only the interaction sub-types defined in the project's interaction
#                   definitions table;
#                   (4) add AviList v2026 scientific and common names, rank, identifiers
#                   and regional flag to each taxon alongside its verbatim names;
#                   (5) drop records in which either taxon has no AviList taxon;
#                   (6) keep interactions with at least one taxon occurring in the region;
#                   (7) flag interactions where both taxa occur in the region;
#                   (8) reduce to the publication column set.
# REQUIRES:         3_clean_data.R (produces complete_harmonized_metanetwork.csv)
#                   5_generate_avilist_regions.R (produces the crosswalk read here)
# NOTES:            Common names as entered are retained in taxa1_common/taxa2_common; the
#                   AviList English names are added as taxa1_avilist_common/
#                   taxa2_avilist_common. AviList v2026 publishes English names at order
#                   and family rank as well as at species, so unlike under v2025 these are
#                   populated above species too.
#                   taxa1_cornell_code/taxa2_cornell_code are AviList's eBird/Clements
#                   species codes, carried for phylogenetic work downstream. They are
#                   populated at SPECIES RANK ONLY -- NA above species and NA at
#                   subspecies, deliberately: a subspecies does not inherit its parent
#                   species' code. Filtering or joining on them therefore drops every
#                   record that is not a species; use taxa1_checklist_id/
#                   taxa2_checklist_id for that.
#                   Verbatim names are retained in taxa1_scientific/taxa2_scientific; the
#                   harmonized names are added as taxa1_avilist_name/taxa2_avilist_name.
#                   taxa1_checklist_id/taxa2_checklist_id are populated at every rank;
#                   the Avibase IDs are NA above species, which is why the checklist IDs are
#                   carried as well.
#                   REGIONAL FLAG: tx1_in_region/tx2_in_region are not the crosswalk's
#                   established_canada_ak_conus column on its own. A species on the
#                   project's manual exclusion list counts as NOT in the region here,
#                   because excluding it is a statement that it is not a regional taxon
#                   for this dataset's purposes. The two columns are combined once, in
#                   cross_sub below, so the definition is written in one place.
#                   This means an interaction whose only regional partner was an excluded
#                   species is dropped from the dataset entirely, and both_taxa_in_region
#                   is FALSE wherever an excluded species is one of the pair.
#                   Regional flags are NA above species rank unless
#                   ascribe_regions_to_genus_ranks was set in 5_generate_avilist_regions.R,
#                   in which case genus rows are flagged too. An NA flag never keeps a record
#                   on its own: NA | TRUE keeps the record on the strength of its partner,
#                   while NA | FALSE and NA | NA are dropped by filter().

library(tidyverse)

source("./R/L0/_chunk_it.R") # For saving output files in chunks

# ---- Inputs ------------------------------------------------------------------

# Crosswalk: raw_name is the verbatim MetaNetworks name, checklist_name is its
# AviList v2026 name, established_canada_ak_conus flags whether the taxon occurs
# in the Canada/Alaska/CONUS region, and manually_excluded flags the species the
# project has decided not to treat as regional taxa. Rows with an empty raw_name
# are AviList taxa that never appear in the metanetwork; there are tens of
# thousands of them and they share that empty key, so they are dropped before
# the joins below.
cross <- read.csv(
  "./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv"
) |>
  filter(raw_name != "")

gbif_cross <- read.csv("docs/master_metanetworks_gbif_crosswalk.csv")

full_df <- load_chunk(
  "../MetaNetworksProject-Working/L0/complete_harmonized_metanetwork_with_cooccur.csv"
)
# full_df <- read.csv(
#   "../MetaNetworksProject-Working/L0/complete_harmonized_metanetwork_with_cooccur.csv"
# )

# Bird-bird records from the harmonized datasheet versions.
df <- full_df |>
  filter(
    version %in% c("v1", "v2", "v3"),
    taxa1_group == "bird",
    taxa2_group == "bird"
  )

# Interaction sub-types defined in the project's interaction definitions table.
# Records carrying any other value are dropped.
interaction_types <- c(
  "predation",
  "mobbing",
  "competition",
  "facilitation",
  "communal nesting",
  "communal roosting",
  "facilitation-mixed flocking",
  "facilitation-feeding/foraging",
  "facilitation-comigration",
  "commensalism",
  "commensalism-call mimicry",
  "commensalism-chick adoption",
  "commensalism-scavenge",
  "brood parasitism",
  "kleptoparasitism",
  "nest takeover",
  "amensalism",
  "co-occur",
  "hybridization",
  "copulation",
  "courtship",
  "play",
  "accidental killing"
)

# ---- Attach AviList taxonomy -------------------------------------------------

# Crosswalk fields carried onto each taxon.
#
# in_region is the regional flag this script uses throughout: established in the
# region AND not on the manual exclusion list. See REGIONAL FLAG in the header.
# coalesce() is needed because manually_excluded is NA above species rank, and a
# bare TRUE & !NA would turn a populated regional flag into NA. Treating an
# unassessed rank as "not excluded" leaves the established_ flag to speak for
# itself, so the NA semantics the header describes still hold.
cross_sub <- cross |>
  select(
    raw_name,
    checklist_name,
    checklist_common_name,
    checklist_cornell_code,
    checklist_rank,
    checklist_id,
    avibase_id,
    established_canada_ak_conus,
    manually_excluded
  ) |>
  mutate(
    in_region = established_canada_ak_conus &
      !coalesce(manually_excluded, FALSE)
  ) |>
  select(-established_canada_ak_conus, -manually_excluded)

# Join the crosswalk once per taxon position, matching on the verbatim name.
df_av <- df |>
  filter(interaction %in% interaction_types) |>
  left_join(
    cross_sub |>
      rename(
        taxa1_scientific = raw_name,
        tx1_name = checklist_name,
        tx1_common = checklist_common_name,
        tx1_cornell_code = checklist_cornell_code,
        tx1_rank = checklist_rank,
        tx1_checklist_id = checklist_id,
        tx1_avibase_id = avibase_id,
        tx1_in_region = in_region
      ),
    by = "taxa1_scientific"
  ) |>
  left_join(
    cross_sub |>
      rename(
        taxa2_scientific = raw_name,
        tx2_name = checklist_name,
        tx2_common = checklist_common_name,
        tx2_cornell_code = checklist_cornell_code,
        tx2_rank = checklist_rank,
        tx2_checklist_id = checklist_id,
        tx2_avibase_id = avibase_id,
        tx2_in_region = in_region
      ),
    by = "taxa2_scientific"
  )

# ---- Subset and assemble -----------------------------------------------------

na_interactions <- df_av |>
  # Drop records in which either taxon has no AviList taxon. These are names the
  # crosswalk marked confirmed_no_match or left unmatched, so they have no
  # checklist_id and never reached the regional crosswalk. A record missing half
  # its harmonized taxonomy cannot be published against AviList.
  filter(!is.na(tx1_name), !is.na(tx2_name)) |>
  # Retain an interaction if either partner occurs in Canada/Alaska/CONUS and is
  # not manually excluded.
  filter(tx1_in_region | tx2_in_region) |>
  mutate(both_taxa_in_region = tx1_in_region & tx2_in_region)

# Save output in chunks
chunk_it(
  na_interactions,
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv"
)
# write.csv(
#   na_interactions,
#   "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv",
#   row.names = F
# )

na_interactions_narrow <-
  na_interactions |>
  select(
    taxa1_common, # common name as entered
    taxa1_avilist_common = tx1_common, # AviList English name, NA above species
    taxa1_scientific, # verbatim name as entered
    taxa1_avilist_name = tx1_name, # harmonized AviList v2026 name
    taxa1_cornell_code = tx1_cornell_code, # eBird code; species rank only
    taxa1_rank = tx1_rank,
    taxa1_checklist_id = tx1_checklist_id,
    taxa1_avibase_id = tx1_avibase_id,
    taxa2_common,
    taxa2_avilist_common = tx2_common,
    taxa2_scientific,
    taxa2_avilist_name = tx2_name,
    taxa2_cornell_code = tx2_cornell_code, # eBird code; species rank only
    taxa2_rank = tx2_rank,
    taxa2_checklist_id = tx2_checklist_id,
    taxa2_avibase_id = tx2_avibase_id,
    interaction,
    effect_tx1_on_tx2 = effect_on_tx2,
    effect_tx2_on_tx1 = effect_on_tx1,
    season = tx1_life_history_season,
    entry_date,
    entry_changes,
    source_URL,
    text_excerpt = interaction_excerpt,
    both_taxa_in_region
  )

# Save output in chunks
chunk_it(
  na_interactions_narrow,
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026.csv"
)
# write.csv(
#   na_interactions_narrow,
#   "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026.csv",
#   row.names = F
# )
