# TITLE:            6_generate_focal_species_list.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       (1) ./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv
#                       -- AviList v2026 taxa with regional flags and the manual
#                       exclusion flag, produced by 5_generate_avilist_regions.R. Read
#                       UNFILTERED: rows with a blank raw_name are AviList taxa the
#                       MetaNetworks database has never recorded, and the focal species
#                       list is defined over all of AviList, not just what was recorded.
#                   (2) ./R/L0/1_files_with_schema.csv -- every submitted data sheet CSV,
#                       produced by 1_schema_audit.R.
# DATA OUTPUT:      (1) ./R/L0/6_focal_species.csv -- THE FOCAL SPECIES LIST: one row per
#                       focal species, with how many data sheets were compiled for it.
#                       Species with no sheet sort to the top. This is the list to read
#                       when the question is "do we have at least one CSV per focal
#                       species?".
#                   (2) ./R/L0/6_focal_taxa.csv -- one row per AviList taxon that counts
#                       as a focal taxon in an INTERACTION: every focal species, plus
#                       every subspecies of a focal species, each carrying the focal
#                       species it rolls up to. This is the lookup script 7 tests
#                       interaction partners against.
#                   (3) ./R/L0/6_focal_files.csv -- one row per submitted data sheet file
#                       name and the AviList taxon its name resolves to, with a flag
#                       saying whether that taxon is a focal species. This is the list
#                       script 7 tests source files against. EVERY submitted sheet is
#                       listed, not just the focal ones: the non-focal sheets are how
#                       script 8 measures the reach of the database beyond this paper,
#                       and file names that resolve to nothing keep their row with
#                       checklist_id NA so script 8 can diagnose why they failed.
# DATE:             initiated: 30 December 2026
# OVERVIEW:         Builds the focal species list that the data paper subset is defined
#                   against, so that 7_subset_data_for_avian_data_paper.R can filter on it.
#                   This used to be part of script 8, which ran after the subsetting; it
#                   had to move earlier because the subset now depends on it.
#
#                   A focal species is an AviList species established in Canada/Alaska/
#                   CONUS and not on the project's manual exclusion list.
#
#                   SPECIES AND SUBSPECIES ARE SEPARATED ON PURPOSE, because the two
#                   filters in script 7 work at different levels:
#
#                     data sheet level   Sheets are always named for a species, and a file
#                                        name is parsed down to its first two words, so it
#                                        can only ever resolve to a species. Subspecies
#                                        play no part. 6_focal_species.csv is therefore
#                                        the whole story for sheets, and counting its rows
#                                        counts focal species -- not species-and-
#                                        subspecies combinations.
#
#                     interaction level  A record may name a subspecies, and losing it
#                                        would lose a real interaction with a focal
#                                        species. 6_focal_taxa.csv rolls subspecies up to
#                                        their species so those records are kept.
#
#                   The project has never kept a focal species list in avilist taxonomy -- only the
#                   data sheet CSVs, each named genus_species_recorderinitials.csv -- so
#                   which species have been worked on is reconstructed by parsing those
#                   names. Collection has expanded past North American birds, so plenty of
#                   submitted sheets are not focal sheets. That is not an error; it is the
#                   reason this file exists.
# REQUIRES:         1_schema_audit.R and 5_generate_avilist_regions.R must both have run.
#                   ./R/L0/_focal_species_names.R for the file name parser. dplyr, stringr.
# NOTES:            na.strings covers the "" that write.csv(na = "") leaves behind, so that
#                   the established and exclusion flags read back as logical NA rather than
#                   as empty strings.
#
#                   Subspecies are rolled up to their parent species using the crosswalk's
#                   own checklist_species column, not by splitting the trinomial. No name
#                   parsing is involved, so nothing here depends on epithets being unique.

library(dplyr)
library(stringr)

source("./R/L0/_focal_avian_species_names.R")

# ---- Inputs ------------------------------------------------------------------

cross <- read.csv(
  "./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv",
  na.strings = c("NA", "")
)

files_submitted <- read.csv("./R/L0/1_files_with_schema.csv")

# Which columns a focal species name may appear under in the crosswalk.
#   raw_name             the MetaNetworks name as entered
#   query_name           the cleaned string the GBIF hop sent
#   final_canonicalName  the GBIF-accepted name
#   checklist_name       the AviList v2026 name itself
#
# All four are searched because the focal species list was never built from one
# source. checklist_name matters most for the v2026 genus reassignments: a name
# resolved by Avibase ID -- the Emberiza -> Schoeniclus, Troglodytes -> Nannus,
# Basileuterus -> Euthlypis set -- has an AviList name that appears in none of the
# other three columns, by definition.
focal_name_cols <- c(
  "raw_name",
  "query_name",
  "final_canonicalName",
  "checklist_name"
)

# ---- Which species are focal species -----------------------------------------

# A focal species is an AviList species that is established in the region and has
# not been manually excluded. coalesce() turns the NA flags above species rank
# into FALSE, so an unassessed row is never treated as established and never
# treated as excluded.
#
# The crosswalk holds one row per MetaNetworks name, so a species matched by
# several names appears several times. Every column kept here describes the
# AviList taxon rather than the MetaNetworks record, so those rows are identical
# and distinct() simply collapses them.
focal_species <- cross |>
  filter(
    checklist_rank == "species",
    coalesce(established_canada_ak_conus, FALSE),
    !coalesce(manually_excluded, FALSE)
  ) |>
  distinct(checklist_id, checklist_name, checklist_common_name)

# ---- Resolve the submitted data sheet file names -----------------------------

# One lookup holding every name column stacked together, so a single join finds a
# focal name wherever in the crosswalk it happens to sit.
name_lookup <- stack_name_cols(cross, focal_name_cols, "checklist_id")

# is_focal_file is tested against focal_species, not against focal_taxa below: a
# file name is parsed down to its first two words, so it can only ever resolve to
# a species or a genus, never to a subspecies.
focal_files <- resolve_files(unique(files_submitted$file), name_lookup) |>
  mutate(is_focal_file = checklist_id %in% focal_species$checklist_id) |>
  arrange(desc(is_focal_file), focal_name_from_file, source_file)

# ---- The focal species list, with its data sheets ----------------------------

# How many sheets each focal species has. Only focal sheets are counted, so a
# species appears here only under its own name.
sheets_per_species <- focal_files |>
  filter(is_focal_file) |>
  group_by(checklist_id) |>
  summarise(
    n_files_csv = n_distinct(source_file),
    files_csv = paste(sort(unique(source_file)), collapse = "; "),
    .groups = "drop"
  )

# One row per focal species. has_focal_csv answers the collection question
# directly: FALSE means no data sheet has ever been compiled for this species.
# Those rows sort to the top.
focal_species_list <- focal_species |>
  left_join(sheets_per_species, by = "checklist_id") |>
  mutate(
    n_files_csv = coalesce(n_files_csv, 0L),
    has_focal_csv = n_files_csv > 0
  ) |>
  arrange(has_focal_csv, checklist_name)

# ---- The taxa that count as focal in an interaction --------------------------

# Subspecies of a focal species. checklist_species holds the species name that an
# AviList subspecies row belongs to, so the roll-up is a plain join rather than a
# guess made from the trinomial.
focal_subspecies <- cross |>
  filter(
    checklist_rank == "subspecies",
    checklist_species %in% focal_species$checklist_name
  ) |>
  distinct(
    checklist_id,
    checklist_name,
    checklist_common_name,
    checklist_species
  )

# The two together are the taxa that satisfy "is a focal species, or a subspecies
# of one". focal_species_id/focal_species_name say which focal species each row
# rolls up to; for a species row that is the row itself.
focal_taxa <- bind_rows(
  focal_species |>
    mutate(
      checklist_rank = "species",
      focal_species_name = checklist_name
    ),
  focal_subspecies |>
    mutate(checklist_rank = "subspecies") |>
    rename(focal_species_name = checklist_species)
) |>
  left_join(
    focal_species |>
      select(
        focal_species_name = checklist_name,
        focal_species_id = checklist_id
      ),
    by = "focal_species_name"
  ) |>
  select(
    checklist_id,
    checklist_name,
    checklist_common_name,
    checklist_rank,
    focal_species_id,
    focal_species_name
  ) |>
  arrange(focal_species_name, checklist_rank, checklist_name)

# ---- Write -------------------------------------------------------------------

write.csv(
  focal_species_list,
  "./R/L0/6_focal_species.csv",
  row.names = FALSE,
  na = ""
)

write.csv(
  focal_taxa,
  "./R/L0/6_focal_taxa.csv",
  row.names = FALSE,
  na = ""
)

write.csv(
  focal_files,
  "./R/L0/6_focal_files.csv",
  row.names = FALSE,
  na = ""
)

# ---- Queries -----------------------------------------------------------------
#
# Everything below reads the three tables above and writes nothing.

# AT LEAST ONE CSV PER FOCAL SPECIES? This is the headline check. n is the number
# of focal species with and without a data sheet.
count(focal_species_list, has_focal_csv)

# The focal species with no data sheet of their own: the collection gap.
focal_species_list |>
  filter(!has_focal_csv) |>
  select(checklist_name, checklist_common_name)

# How big the focal species list is, and how many subspecies it brings with it.
count(focal_taxa, checklist_rank)

# How many submitted sheets are focal sheets, how many were compiled for some
# other taxon, and how many file names resolved to no AviList taxon at all. The
# middle group is expected and fine -- collection has expanded past the region
# and past birds. A large unresolved count is not: it means the file name parsing
# is the problem, and 8_focal_files_unresolved.csv says which names and why.
focal_files |>
  mutate(
    outcome = case_when(
      is.na(checklist_id) ~ "unresolved",
      is_focal_file ~ "focal sheet",
      .default = "resolved, not a focal species"
    )
  ) |>
  count(outcome)

# Focal species with more than one data sheet.
focal_species_list |>
  filter(n_files_csv > 1) |>
  select(checklist_name, n_files_csv, files_csv) |>
  arrange(desc(n_files_csv))
