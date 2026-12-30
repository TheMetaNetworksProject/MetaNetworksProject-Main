# TITLE:            7_subset_data_for_avian_data_paper.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       master_metanetworks_avilist2026_crosswalk_with_regions.csv - crosswalk
#                     (CSV) linking every resolvable MetaNetworks name to its AviList
#                     v2026 taxon, produced by 5_generate_avilist_regions.R
#                   ./R/L0/6_focal_taxa.csv - the focal species and their subspecies,
#                     produced by 6_generate_focal_species_list.R
#                   ./R/L0/6_focal_files.csv - which data sheets were compiled for a
#                     focal species, produced by 6_generate_focal_species_list.R
#                   complete_harmonized_metanetwork_with_cooccur.csv - cleaned, harmonized
#                     interaction records (CSV) produced by 3_clean_data.R
# DATA OUTPUT:      avian_metanetwork_canada_ak_conus_avilist2026_wide.csv - every column
#                     of the subset, kept as the working file; 8_focal_species_coverage
#                     _comparison.R reads its source_file column
#                   avian_metanetwork_canada_ak_conus_avilist2026.csv - the publication
#                     dataset: AviList scientific and common names and checklist IDs for
#                     both taxa, plus the interaction itself and its provenance
# DATE:             initiated: 11 December 2026; manual exclusions folded into the
#                   regional flag 29 December 2026; rebuilt around the focal species list,
#                   renumbered from script 6, and taxon columns renamed by taxonomy,
#                   30 December 2026
# OVERVIEW:         Builds the data paper subset of the avian interaction database. A
#                   record is kept only if ALL THREE of these hold:
#
#                     (1) it was recorded on a data sheet that was compiled for a focal
#                         species -- 6_focal_files.csv says which sheets those are;
#                     (2) at least one of its two taxa is a focal species, or a subspecies
#                         of one -- 6_focal_taxa.csv says which taxa those are;
#                     (3) its interaction type is one of the sub-types defined in the
#                         project's interaction definitions table.
#
#                   Steps:
#                   (1) read the crosswalk, the focal species list and the harmonized
#                   interaction records;
#                   (2) keep bird-bird records whose interaction type is defined and whose
#                   data sheet was compiled for a focal species (criteria 1 and 3);
#                   (3) add AviList v2026 names and identifiers to each taxon, mark
#                   whether that taxon is a focal taxon, and put every taxon column into
#                   one naming scheme;
#                   (4) drop records in which either taxon has no AviList taxon;
#                   (5) keep records with at least one focal taxon (criterion 2);
#                   (6) flag records in which both taxa are focal;
#                   (7) reduce to the publication column set.
# REQUIRES:         3_clean_data.R (produces complete_harmonized_metanetwork_with_cooccur.csv)
#                   5_generate_avilist_regions.R (produces the crosswalk read here)
#                   6_generate_focal_species_list.R (produces both focal species files)
#
# COLUMN NAMING:    EVERY RECORD CARRIES THE SAME TAXON UNDER THREE TAXONOMIES, and before
#                   this script they sat under three different prefixes. They are renamed
#                   here so that each column says which taxonomy it came from, and so that
#                   every name column ends in _scientific_name or _common_name:
#
#                     taxa1_metanetworks_scientific_name  as the recorder typed it
#                     taxa1_metanetworks_common_name      as the recorder typed it
#                     taxa1_gbif_scientific_name          GBIF backbone, added by 3_clean_data.R
#                     taxa1_gbif_rank                     GBIF's rank for that name
#                     taxa1_gbif_usage_key                GBIF's identifier
#                     taxa1_avilist_scientific_name       AviList v2026, added by this script
#                     taxa1_avilist_common_name           AviList v2026 English name
#                     taxa1_avilist_rank                  AviList's rank for that taxon
#                     taxa1_avilist_checklist_id          AviList identifier, every rank
#                     taxa1_avilist_avibase_id            Avibase concept ID, species and
#                                                         subspecies only
#                     taxa1_avilist_cornell_code          eBird/Clements code, species only
#                     taxa1_focal                         is this taxon a focal taxon?
#
#                   and the same set for taxa2. The three scientific names can all differ
#                   for one record: the recorder may have typed a name GBIF treats as a
#                   synonym, and AviList may have moved it again since.
#
#                   NOT RENAMED, because they are not taxon name columns and are owned by
#                   upstream scripts: focal_species_name (the species the DATA SHEET was
#                   compiled for, which is not necessarily either taxon in the record),
#                   tx1_life_history_season/tx2_life_history_season, taxa1_lifestage/
#                   taxa2_lifestage, taxa1_resolution/taxa2_resolution.
#
# NOTES:            WHY CRITERIA 1 AND 2 ARE BOTH NEEDED: they are not the same test.
#                   Criterion 1 is about the SHEET -- collection has expanded past North
#                   American birds, so many submitted sheets were compiled for a species
#                   that is not a focal species, and those sheets are out of scope for this
#                   paper however good their records are. Criterion 2 is about the RECORD --
#                   recorders also logged interactions they came across that did not
#                   involve the focal species of the sheet they were filling in, and those
#                   records are opportunistic rather than systematic.
#
#                   FOCAL FLAG: taxa1_focal/taxa2_focal are membership tests against
#                   6_focal_taxa.csv, which already contains both the focal species and
#                   their subspecies. They are plain TRUE/FALSE -- %in% never returns NA --
#                   so unlike the regional flag this replaced, they need no coalesce() and
#                   have no NA semantics to reason about. A taxon above species rank is
#                   never focal, so a genus-, family- or order-level taxon can appear in the
#                   dataset only as the partner of a focal taxon.
#
#                   The records whose taxonomy is incomplete are dropped BEFORE the focal
#                   test, because an unmatched taxon leaves taxa1_focal NA and NA | TRUE
#                   would otherwise keep the record on the strength of its partner.
#
#                   The wide output keeps every column, including the verbatim names, the
#                   eBird/Clements codes and the Avibase IDs; only the published dataset is
#                   reduced. The published dataset identifies each taxon by its AviList
#                   checklist_id rather than its Avibase ID, because Avibase IDs are
#                   populated at species and subspecies rank only. Criterion 2 asks for
#                   just one focal taxon, so a partner identified at genus rank or above
#                   is common, and checklist_id is the only identifier AviList populates
#                   at every rank.
#
#                   AviList publishes English names at species rank and above but not at
#                   subspecies rank, so taxa1_avilist_common_name/taxa2_avilist_common_name
#                   are blank for a subspecies. That is AviList, not a join failure; the
#                   scientific name and the checklist ID are both populated.

library(tidyverse)

source("./R/L0/_chunk_it.R") # For saving output files in chunks

# ---- Inputs ------------------------------------------------------------------

# Crosswalk: raw_name is the verbatim MetaNetworks name and checklist_name is its
# AviList v2026 name. Rows with an empty raw_name are AviList taxa that never
# appear in the metanetwork; there are tens of thousands of them and they share
# that empty key, so they are dropped before the joins below.
cross <- read.csv(
  "./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv"
) |>
  filter(raw_name != "")

focal_taxa <- read.csv("./R/L0/6_focal_taxa.csv")

focal_files <- read.csv("./R/L0/6_focal_files.csv")

full_df <- load_chunk(
  "../MetaNetworksProject-Working/L0/complete_harmonized_metanetwork_with_cooccur.csv"
)

# Interaction sub-types defined in the project's interaction definitions table.
# Records carrying any other value are dropped (criterion 3).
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

# The file names of the data sheets that were compiled for a focal species.
focal_file_names <- focal_files |>
  filter(is_focal_file) |>
  pull(source_file) |>
  unique()

# ---- Keep the records that came off a focal species data sheet ---------------

# Criteria 1 and 3, applied before the taxonomy joins because they are cheap and
# they shrink the data. basename() is used because 6_focal_files.csv stores file
# names on their own, while the interaction records may carry a longer path.
df <- full_df |>
  filter(
    taxa1_group == "bird",
    taxa2_group == "bird",
    interaction %in% interaction_types,
    basename(source_file) %in% focal_file_names
  )

# ---- Attach AviList taxonomy -------------------------------------------------

# Crosswalk fields carried onto each taxon, plus is_focal: whether this taxon is
# a focal species or a subspecies of one.
cross_sub <- cross |>
  select(
    raw_name,
    checklist_name,
    checklist_common_name,
    checklist_cornell_code,
    checklist_rank,
    checklist_id,
    avibase_id
  ) |>
  mutate(is_focal = checklist_id %in% focal_taxa$checklist_id)

# Join the crosswalk once per taxon position, matching on the verbatim name. The
# crosswalk columns are given their final names here; the names inherited from
# 3_clean_data.R are renamed at the end of the same pipeline. After this block
# every taxon column follows the scheme described in COLUMN NAMING above.
df_av <- df |>
  left_join(
    cross_sub |>
      rename(
        taxa1_scientific = raw_name,
        taxa1_avilist_scientific_name = checklist_name,
        taxa1_avilist_common_name = checklist_common_name,
        taxa1_avilist_cornell_code = checklist_cornell_code,
        taxa1_avilist_rank = checklist_rank,
        taxa1_avilist_checklist_id = checklist_id,
        taxa1_avilist_avibase_id = avibase_id,
        taxa1_focal = is_focal
      ),
    by = "taxa1_scientific"
  ) |>
  left_join(
    cross_sub |>
      rename(
        taxa2_scientific = raw_name,
        taxa2_avilist_scientific_name = checklist_name,
        taxa2_avilist_common_name = checklist_common_name,
        taxa2_avilist_cornell_code = checklist_cornell_code,
        taxa2_avilist_rank = checklist_rank,
        taxa2_avilist_checklist_id = checklist_id,
        taxa2_avilist_avibase_id = avibase_id,
        taxa2_focal = is_focal
      ),
    by = "taxa2_scientific"
  ) |>
  rename(
    # The names the recorder typed, carried through 3_clean_data.R unchanged.
    taxa1_metanetworks_scientific_name = taxa1_scientific,
    taxa1_metanetworks_common_name = taxa1_common,
    taxa2_metanetworks_scientific_name = taxa2_scientific,
    taxa2_metanetworks_common_name = taxa2_common,
    # The GBIF backbone match, added by 3_clean_data.R.
    taxa1_gbif_scientific_name = tx1_gbif,
    taxa1_gbif_rank = tx1_gbif_rank,
    taxa1_gbif_usage_key = tx1_gbif_usageKey,
    taxa2_gbif_scientific_name = tx2_gbif,
    taxa2_gbif_rank = tx2_gbif_rank,
    taxa2_gbif_usage_key = tx2_gbif_usageKey,
  )

# ---- Subset and assemble -----------------------------------------------------

focal_interactions <- df_av |>
  # Drop records in which either taxon has no AviList taxon. These are names the
  # crosswalk marked confirmed_no_match or left unmatched, so they have no
  # checklist_id. A record missing half its harmonized taxonomy cannot be
  # published against AviList.
  filter(
    !is.na(taxa1_avilist_scientific_name),
    !is.na(taxa2_avilist_scientific_name)
  ) |>
  # Criterion 2: retain a record if either partner is a focal taxon.
  filter(taxa1_focal | taxa2_focal) |>
  mutate(both_taxa_focal = taxa1_focal & taxa2_focal)

# Save output in chunks
chunk_it(
  focal_interactions,
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv"
)

# ---- The publication dataset -------------------------------------------------

# Each taxon is published under AviList v2026 only: its scientific name, its
# English name and its checklist ID. The names the recorder typed, the GBIF
# match, the eBird/Clements codes and the Avibase IDs all stay in the wide file
# above.
focal_interactions_narrow <-
  focal_interactions |>
  select(
    taxa1_avilist_scientific_name,
    taxa1_avilist_common_name,
    taxa1_avilist_checklist_id,
    taxa2_avilist_scientific_name,
    taxa2_avilist_common_name,
    taxa2_avilist_checklist_id,
    interaction,
    effect_on_tx2,
    effect_on_tx1,
    season = tx1_life_history_season,
    entry_date,
    entry_changes,
    source_URL,
    text_excerpt = interaction_excerpt,
    both_taxa_focal
  ) |>
  distinct()

# Save output in chunks
chunk_it(
  focal_interactions_narrow,
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026.csv"
)

# ---- Queries -----------------------------------------------------------------
#
# Everything below reads the tables above and writes nothing.

# How many records each criterion removes, in the order they are applied. Run
# this when the final record count is not what you expected.
c(
  harmonized = nrow(full_df),
  bird_bird_defined_type_focal_sheet = nrow(df),
  taxonomy_complete = sum(
    !is.na(df_av$taxa1_avilist_scientific_name) &
      !is.na(df_av$taxa2_avilist_scientific_name)
  ),
  at_least_one_focal_taxon = nrow(focal_interactions)
)

# Data sheets in the harmonized records whose file name is missing from
# 6_focal_files.csv ALTOGETHER. This is not looking for non-focal sheets -- those
# are listed there with is_focal_file FALSE, and dropping them is exactly what
# criterion 1 is for. It should be empty: 1_files_with_schema.csv is meant to list
# every submitted sheet, so a name here was dropped because the schema audit never
# saw the file, which is a different problem.
setdiff(basename(full_df$source_file), focal_files$source_file)

# Records where the three taxonomies disagree on taxa1's scientific name. These
# are the rows where it matters which column you read: the recorder's name, the
# GBIF-accepted name and the AviList v2026 name are all different.
focal_interactions |>
  filter(
    taxa1_metanetworks_scientific_name != taxa1_gbif_scientific_name,
    taxa1_gbif_scientific_name != taxa1_avilist_scientific_name
  ) |>
  count(
    taxa1_metanetworks_scientific_name,
    taxa1_gbif_scientific_name,
    taxa1_avilist_scientific_name,
    sort = TRUE
  )

# How much of the dataset is focal-to-focal rather than focal-to-partner.
count(focal_interactions, both_taxa_focal)

# The ranks the partner taxa are identified at. A partner above species rank has
# no Avibase ID, which is why the published dataset identifies taxa by
# checklist_id instead.
focal_interactions |>
  filter(!both_taxa_focal) |>
  mutate(
    partner_rank = if_else(
      taxa1_focal,
      taxa2_avilist_rank,
      taxa1_avilist_rank
    )
  ) |>
  count(partner_rank, sort = TRUE)
