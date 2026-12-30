# TITLE:            8_focal_species_coverage_comparison.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       (1) ./R/L0/6_focal_species.csv -- the focal species list, one row
#                       per species, from 6_generate_focal_species_list.R. It IS the
#                       target list; this script no longer derives one of its own.
#                   (2) ./R/L0/6_focal_files.csv -- every submitted data sheet resolved
#                       to an AviList taxon, from the same script.
#                   (3) ./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv
#                       -- AviList v2026 taxa with regional flags, per-region status
#                       strings and IUCN category. Read UNFILTERED, for the taxon
#                       attributes reported below and for the name lookup.
#                   (4) ../MetaNetworksProject-Working/L1/amn_cac_breeding.csv -- the OLD
#                       metanetwork, as submitted in January. Its entry_file column names
#                       the L0 CSV each row came from.
#                   (5) ../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv
#                       -- the NEW metanetwork (chunked). source_file does the same.
#                   (6) ./R/L0/1_files_with_schema.csv -- submitted CSVs and row counts.
#                   (7) ./docs/master_metanetworks_avilist2026_crosswalk.csv -- the
#                       crosswalk BEFORE the regional join, the only file still holding
#                       names the checklist hop could not resolve.
#                   (8) ./docs/master_metanetworks_gbif_crosswalk.csv -- read UNFILTERED,
#                       for taxa_group. The only input that knows about non-birds.
# DATA OUTPUT:      (1) ./R/L0/8_focal_species_coverage_avilist_datapapers.csv -- THE MAIN
#                       TABLE, one row per AviList taxon in the focal species list, the old
#                       data paper, the new data paper, or the submitted sheets.
#                   (2) ./R/L0/8_focal_files_unresolved.csv -- file names resolving to no
#                       AviList taxon, with a diagnosed `reason` and needs_review flag.
# DATE:             initiated: 18 December 2026; focal species list generation moved out to
#                   6_generate_focal_species_list.R on 30 December 2026
# OVERVIEW:         Puts three lists of focal species side by side, so the data paper's
#                   inclusion rules can be tested as filters on one spreadsheet:
#
#                     in_target     a focal species, per 6_focal_species.csv
#                     in_old_paper  had a data sheet in the January submission
#                     in_new_paper  has a data sheet in the current dataset
#
#                   A fourth column, has_focal_csv, says whether a sheet was submitted at
#                   all, and csv_outcome splits that into the four states a species can be
#                   in -- in the dataset, sheet submitted but empty, sheet has records
#                   that did not reach the dataset, no sheet submitted. Those last three
#                   are different problems -- see the comment on csv_outcome.
#
#                   FILE NAMES ARE THE EVIDENCE: the project has never kept a systematic
#                   focal species list, only the data sheet CSVs, each named
#                   genus_species_recorderinitials.csv under no consistent taxonomy. The
#                   list is reconstructed after the fact by parsing those names, with the
#                   same rule over all three sources -- the old metanetwork has no
#                   focal_species_name column to read, so parsing it one way and the new
#                   set another would make a parser disagreement look like a dropped
#                   species. That shared parser now lives in _focal_species_names.R.
#                   checklist_id is the join key, as the only identifier populated at
#                   every rank and stable across AviList releases.
#
#                   Collection has since expanded past North American birds. Non-birds
#                   land in output (2) as "not_a_bird"; out-of-region birds resolve
#                   normally and sit in output (1) with in_target = FALSE. Neither is an
#                   error; the second set is where the paper's regional scope is decided.
#
#                   Replaces 7b_check_focal_species_csvs.R, whose three outputs are all
#                   filters on output (1) -- see the end of the Queries section. Does NOT
#                   replace 7_data_paper_forensics.R, which compares the same two datasets
#                   by rows per file rather than by species.
# REQUIRES:         1_schema_audit.R, 5_generate_avilist_regions.R,
#                   6_generate_focal_species_list.R and
#                   7_subset_data_for_avian_data_paper.R must all have run.
#                   ./R/L0/_chunk_it.R for load_chunk().
#                   ./R/L0/_focal_species_names.R for the file name parser. dplyr, stringr.
# NOTES:            The crosswalk is read UNFILTERED, unlike in script 7: rows with a
#                   blank raw_name are AviList taxa MetaNetworks has never recorded, and
#                   those rows are the point of this audit.
#
#                   Membership means "contributed rows to that dataset", so a file that
#                   existed in January but contributed nothing counts as not in the old
#                   paper. Join data_paper_folder_structure.csv as 7_data_paper_forensics.R
#                   does to tell those two apart.

library(dplyr)
library(stringr)

source("./R/L0/_chunk_it.R")
source("./R/L0/_focal_avian_species_names.R")

# ---- Inputs ------------------------------------------------------------------

focal_species <- read.csv(
  "./R/L0/6_focal_species.csv",
  na.strings = c("NA", "")
)

focal_files <- read.csv("./R/L0/6_focal_files.csv", na.strings = c("NA", ""))

# na.strings covers the "" that write.csv(na = "") leaves behind -- see NOTES.
cross <- read.csv(
  "./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv",
  na.strings = c("NA", "")
)

avilist_cross <- read.csv(
  "./docs/master_metanetworks_avilist2026_crosswalk.csv",
  na.strings = c("NA", "")
)

gbif_cross <- read.csv(
  "./docs/master_metanetworks_gbif_crosswalk.csv",
  na.strings = c("NA", "")
)

df_old <- read.csv("../MetaNetworksProject-Working/L1/amn_cac_breeding.csv")

df_new <- load_chunk(
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv"
)

files_submitted <- read.csv("./R/L0/1_files_with_schema.csv")

# Orders whose members are seabirds for the purposes of this audit. Tropicbirds,
# boobies/cormorants/frigatebirds, and the tubenoses. Edit this vector to test a
# wider definition -- adding "Charadriiformes" brings in gulls, terns and alcids,
# "Gaviiformes" the loons.
seabird_orders <- c("Phaethontiformes", "Suliformes", "Procellariiformes")

# Which columns a focal species name may appear under in the crosswalk. The same
# four columns script 6 searches; see that script for why all four are needed.
focal_name_cols <- c(
  "raw_name",
  "query_name",
  "final_canonicalName",
  "checklist_name"
)

# The GBIF crosswalk predates the checklist hop and has no checklist_name.
gbif_name_cols <- c("raw_name", "query_name", "final_canonicalName")

# ---- Name resolution ---------------------------------------------------------

name_lookup <- stack_name_cols(cross, focal_name_cols, "checklist_id")

# name -> taxa_group, from the GBIF crosswalk's own name columns. A name recorded
# under two groups collapses to "bird; mammal" rather than duplicating the row.
group_lookup <- stack_name_cols(gbif_cross, gbif_name_cols, "taxa_group") |>
  group_by(lookup_name) |>
  summarise(
    taxa_group = paste(sort(unique(value)), collapse = "; "),
    .groups = "drop"
  )

# name -> what the checklist hop did with it. Names here with no checklist_id are
# precisely the ones missing from the with_regions crosswalk.
method_lookup <- stack_name_cols(
  avilist_cross,
  focal_name_cols,
  "metanetworks_to_checklist_method"
) |>
  group_by(lookup_name) |>
  summarise(
    checklist_method = paste(sort(unique(value)), collapse = "; "),
    .groups = "drop"
  )

# ---- Resolve each source's file names ----------------------------------------

# The two data papers still have to be parsed here: they record file names, not
# taxa, and the January set may contain sheets that no longer exist.
files_old <- resolve_files(unique(df_old$entry_file), name_lookup) |>
  mutate(source = "old_paper")

files_new <- resolve_files(unique(df_new$source_file), name_lookup) |>
  mutate(source = "new_paper")

# The submitted sheets were already resolved by script 6, so they are read rather
# than parsed again. They carry their own row count, which is what separates a
# species that was evaluated and found to have no interactions (an empty sheet)
# from one whose records were dropped further down the pipeline. nrows is NA for
# a file 1_schema_audit.R could not read. 1_files_with_schema.csv also carries the
# project's own has_content flag; swap it in here if it is the better definition.
submitted_rows <- files_submitted |>
  transmute(source_file = basename(file), nrows) |>
  distinct()

files_csv <- focal_files |>
  select(source_file, focal_name_from_file, checklist_id) |>
  left_join(submitted_rows, by = "source_file") |>
  mutate(source = "submitted_csv")

files_resolved <- bind_rows(files_old, files_new, files_csv)

# ---- Taxon attributes --------------------------------------------------------

# One row per AviList taxon. The crosswalk holds one row per MetaNetworks name, so
# a taxon matched by several names appears several times; every column selected
# here describes the AviList concept rather than the MetaNetworks record, so it is
# identical across those rows and distinct() simply collapses them.
#
# Rank is NOT filtered. A sheet compiled at genus level ("Buteo sp.") should stay
# visible; the species-level focal list is read from script 6 below instead.
taxon_attributes <- cross |>
  select(
    checklist_id,
    checklist_name,
    checklist_common_name,
    checklist_rank,
    checklist_order,
    checklist_family,
    avibase_id,
    IUCN_Red_List_Category,
    status_canada,
    status_alaska,
    status_conus,
    canada_ak_conus,
    established_canada_ak_conus,
    manually_excluded
  ) |>
  distinct()

# ---- Assemble the coverage table --------------------------------------------

#' Collapse one source's resolved file names to one row per taxon, carrying how
#' many sheets that taxon has in that source and what they are called.
summarise_source <- function(resolved, label) {
  resolved |>
    filter(!is.na(checklist_id)) |>
    group_by(checklist_id) |>
    summarise(
      "n_files_{label}" := n_distinct(source_file),
      "files_{label}" := paste(sort(unique(source_file)), collapse = "; "),
      .groups = "drop"
    )
}

old_by_taxon <- summarise_source(files_old, "old")
new_by_taxon <- summarise_source(files_new, "new")

# The submitted sheets get the same treatment plus their row counts, so an empty
# sheet stays distinguishable from a full one. csv_has_content is FALSE where
# every sheet for the taxon is empty or unreadable.
csv_by_taxon <- files_csv |>
  filter(!is.na(checklist_id)) |>
  group_by(checklist_id) |>
  summarise(
    n_files_csv = n_distinct(source_file),
    files_csv = paste(sort(unique(source_file)), collapse = "; "),
    csv_has_content = any(nrows > 0, na.rm = TRUE),
    csv_n_rows = sum(nrows, na.rm = TRUE),
    .groups = "drop"
  )

# The focal species list, as script 6 defined it: AviList species established in
# Canada/Alaska/CONUS and not manually excluded. 6_focal_species.csv is already
# one row per species, so there is nothing to filter here.
target_ids <- focal_species$checklist_id

# The union of all four sources. A taxon enters the table if it is a focal
# species, or has a sheet in either dataset, or has a sheet submitted at all.
comparison_ids <- unique(c(
  target_ids,
  old_by_taxon$checklist_id,
  new_by_taxon$checklist_id,
  csv_by_taxon$checklist_id
))

focal_coverage <- taxon_attributes |>
  filter(checklist_id %in% comparison_ids) |>
  left_join(old_by_taxon, by = "checklist_id") |>
  left_join(new_by_taxon, by = "checklist_id") |>
  left_join(csv_by_taxon, by = "checklist_id") |>
  mutate(
    in_target = checklist_id %in% target_ids,
    in_old_paper = !is.na(n_files_old),
    in_new_paper = !is.na(n_files_new),
    has_focal_csv = !is.na(n_files_csv),
    csv_has_content = coalesce(csv_has_content, FALSE),
    is_seabird = checklist_order %in% seabird_orders,
    # What became of the data collection effort for this species. The three
    # non-dataset outcomes look identical if you only ask whether a sheet exists,
    # but they call for different responses: an empty sheet means the species was
    # worked on and no interactions were found, so it needs no more collection; a
    # sheet with records that are not in the dataset means they were dropped
    # somewhere downstream, which is a pipeline question; no sheet at all is a
    # collection question.
    csv_outcome = case_when(
      in_new_paper ~ "in current dataset",
      !has_focal_csv ~ "no sheet submitted",
      !csv_has_content ~ "sheet submitted, empty",
      .default = "sheet has records, none reached the dataset"
    ),
    # A one-word summary of how the two datasets differ for this species, so the
    # common questions are a count of this column rather than separate filters.
    # It describes the two datasets only; whether the species is a focal species
    # and whether a sheet has been submitted are in_target and has_focal_csv.
    change = case_when(
      in_old_paper & in_new_paper ~ "kept",
      in_old_paper & !in_new_paper ~ "dropped",
      !in_old_paper & in_new_paper ~ "added",
      .default = "in neither dataset"
    ),
    across(c(n_files_old, n_files_new, n_files_csv), \(x) coalesce(x, 0L))
  ) |>
  select(
    checklist_id,
    checklist_name,
    checklist_common_name,
    checklist_rank,
    checklist_order,
    checklist_family,
    avibase_id,
    in_target,
    in_old_paper,
    in_new_paper,
    has_focal_csv,
    change,
    csv_outcome,
    csv_has_content,
    is_seabird,
    IUCN_Red_List_Category,
    status_canada,
    status_alaska,
    status_conus,
    canada_ak_conus,
    established_canada_ak_conus,
    n_files_old,
    n_files_new,
    n_files_csv,
    csv_n_rows,
    files_old,
    files_new,
    files_csv
  ) |>
  arrange(desc(in_target), checklist_order, checklist_family, checklist_name)

# ---- Diagnose the file names that did not resolve ----------------------------
#
# Three distinct failures, three distinct fixes. They are told apart by whether
# the name is known to the GBIF hop at all, and by what the checklist hop did with
# it if so.
#
#   not_a_bird
#     The GBIF crosswalk gives it a non-bird taxa_group. Expected and correct: the
#     AviList crosswalk is built from bird rows only, so there is no taxon to
#     resolve to, and a non-bird cannot be a focal species.
#     FIX: none. This is the script working.
#
#   needs_manual_match
#     The name reached the checklist hop and came back unmatched or
#     confirmed_no_match, so it has no checklist_id.
#     FIX: add a row to 4_checklist_manual_matches.csv with checklist_source
#     "avilist_2026", fill manual_checklist_id or manual_checklist_name (or
#     "NO_MATCH"), then re-run step 4 onward of 4b_reconcile_avilist_versions.R,
#     then scripts 5, 6 and 7, then this script.
#
#   name_not_in_pipeline
#     The name appears nowhere in the GBIF crosswalk under either reading of the
#     file name. The pipeline has never seen this string as a taxon, so no amount
#     of manual matching will help. Most likely the file name does not follow the
#     genus_species convention -- a common name, a genus-only entry, or a
#     qualifier sitting where the species epithet should be. Compare
#     focal_name_from_file against the file name before changing any code.
files_unresolved <- files_resolved |>
  filter(is.na(checklist_id)) |>
  group_by(source_file, focal_name_from_file) |>
  summarise(
    sources = paste(sort(unique(source)), collapse = "; "),
    .groups = "drop"
  ) |>
  left_join(group_lookup, by = c("focal_name_from_file" = "lookup_name")) |>
  left_join(method_lookup, by = c("focal_name_from_file" = "lookup_name")) |>
  mutate(
    is_bird = is.na(taxa_group) | grepl("bird", taxa_group, fixed = TRUE),
    reason = case_when(
      !is_bird ~ "not_a_bird",
      !is.na(checklist_method) ~ "needs_manual_match",
      .default = "name_not_in_pipeline"
    ),
    needs_review = reason != "not_a_bird"
  ) |>
  select(-is_bird) |>
  arrange(desc(needs_review), reason, focal_name_from_file)

# ---- Write -------------------------------------------------------------------

write.csv(
  focal_coverage,
  "./R/L0/8_focal_species_coverage_avilist_datapapers.csv",
  row.names = FALSE,
  na = ""
)

write.csv(
  files_unresolved,
  "./R/L0/8_focal_files_unresolved.csv",
  row.names = FALSE,
  na = ""
)

# ---- Queries -----------------------------------------------------------------
#
# Everything below reads focal_coverage and writes nothing. Run the ones you
# need; they are independent of each other.

# How many file names in each source failed to resolve, and why. Read this first:
# a large name_not_in_pipeline count means the file-name parsing is the problem,
# not the coverage, and the numbers below will understate every source.
files_resolved |>
  group_by(source) |>
  summarise(
    n_files = n_distinct(source_file),
    n_resolved = n_distinct(source_file[!is.na(checklist_id)]),
    n_unresolved = n_distinct(source_file[is.na(checklist_id)]),
    .groups = "drop"
  )

count(files_unresolved, reason, needs_review)

# File names that resolved to a taxon whose rank is not species. Should be empty:
# focal species are at species rank, so anything here means a file name was parsed
# into something other than a binomial.
files_resolved |>
  filter(!is.na(checklist_id)) |>
  distinct(source_file, focal_name_from_file, checklist_id) |>
  left_join(
    distinct(taxon_attributes, checklist_id, checklist_rank),
    by = "checklist_id"
  ) |>
  filter(checklist_rank != "species")

# File names that resolve to more than one AviList taxon. The usual cause is a
# name AviList kept while changing what it circumscribes, so the string is
# raw_name for one concept and checklist_name for another. Needs a human, not a
# tiebreak.
files_resolved |>
  filter(!is.na(checklist_id)) |>
  distinct(source_file, checklist_id) |>
  count(source_file) |>
  filter(n > 1)

# THE HEADLINE TABLE. Every combination of the four membership flags, counted.
# Reading down this tells you the size of each group at a glance.
focal_coverage |>
  count(in_target, in_old_paper, in_new_paper, has_focal_csv) |>
  arrange(desc(n))

# What changed between the two datasets, split by whether the species is a
# focal species.
count(focal_coverage, change, in_target)

# DROPPED: in the January submission, not in the current dataset. The in_target
# split is the important one -- a dropped species that is still a focal species
# is a regression to investigate, a dropped species that is not was presumably
# removed on purpose.
focal_coverage |>
  filter(change == "dropped") |>
  select(
    checklist_name,
    checklist_common_name,
    checklist_order,
    in_target,
    is_seabird,
    has_focal_csv,
    status_canada,
    status_alaska,
    status_conus,
    files_old
  ) |>
  arrange(desc(in_target), checklist_order, checklist_name)

# ADDED: in the current dataset, not in the January submission.
focal_coverage |>
  filter(change == "added") |>
  select(
    checklist_name,
    checklist_common_name,
    checklist_order,
    in_target,
    is_seabird,
    files_new
  ) |>
  arrange(desc(in_target), checklist_order, checklist_name)

# WHAT BECAME OF THE COLLECTION EFFORT, across the whole focal species list. This
# is the count that says how much of the gap is real uncollected work and how much
# is already-done work that did not survive the pipeline.
focal_coverage |>
  filter(in_target) |>
  count(csv_outcome, is_seabird)

# EVALUATED AND EMPTY: a sheet was compiled for the species and it holds no rows,
# so the species was looked at and no interactions were found. These need no
# further collection, and counting them as gaps overstates the work remaining.
focal_coverage |>
  filter(in_target, csv_outcome == "sheet submitted, empty") |>
  select(
    checklist_order,
    checklist_family,
    checklist_name,
    checklist_common_name,
    is_seabird,
    IUCN_Red_List_Category,
    files_csv
  ) |>
  arrange(checklist_order, checklist_family, checklist_name)

# SHEET HAS RECORDS BUT NONE REACHED THE DATASET. A pipeline question, not a
# collection one: the records were dropped by 3_clean_data.R, excluded by the
# interaction-type filter in 7_subset_data_for_avian_data_paper.R, lost because
# no partner taxon resolved, or dropped because no taxon in them was focal.
# csv_n_rows is how much is at stake.
focal_coverage |>
  filter(
    in_target,
    csv_outcome == "sheet has records, none reached the dataset"
  ) |>
  select(
    checklist_name,
    checklist_common_name,
    checklist_order,
    is_seabird,
    csv_n_rows,
    files_csv
  ) |>
  arrange(desc(csv_n_rows))

# STILL TO COLLECT: focal species with no sheet submitted at all.
focal_coverage |>
  filter(in_target, csv_outcome == "no sheet submitted") |>
  select(
    checklist_order,
    checklist_family,
    checklist_name,
    checklist_common_name,
    is_seabird,
    IUCN_Red_List_Category,
    status_canada,
    status_alaska,
    status_conus
  ) |>
  arrange(checklist_order, checklist_family, checklist_name)

# Sheets compiled for a species that is not a focal species -- the reach of the
# database beyond Canada/Alaska/CONUS. Not an error; the database is not regional,
# and since script 7 these sheets no longer enter the data paper dataset.
focal_coverage |>
  filter(!in_target, has_focal_csv) |>
  count(checklist_order, is_seabird, sort = TRUE)

# CANDIDATE INCLUSION CRITERIA. How large the focal species list is under each
# rule and how much collection each would still require. n_to_collect counts only
# species with no sheet at all, so a species already evaluated and found empty is
# not counted as outstanding work. Add a rule by adding a row.
summarise_rule <- function(df, rule) {
  df |>
    summarise(
      rule = rule,
      n_target = n(),
      n_in_dataset = sum(in_new_paper),
      n_empty_sheet = sum(csv_outcome == "sheet submitted, empty"),
      n_records_lost = sum(
        csv_outcome == "sheet has records, none reached the dataset"
      ),
      n_to_collect = sum(csv_outcome == "no sheet submitted")
    )
}

bind_rows(
  focal_coverage |>
    filter(in_target) |>
    summarise_rule("all established in CAC"),
  focal_coverage |>
    filter(in_target, !is_seabird) |>
    summarise_rule("established, excluding seabirds"),
  focal_coverage |>
    filter(
      in_target,
      !is.na(status_canada),
      !is.na(status_conus),
      !is.na(status_alaska)
    ) |>
    summarise_rule("established, on all three checklists"),
  focal_coverage |>
    filter(in_target, IUCN_Red_List_Category %in% c("VU", "EN", "CR")) |>
    summarise_rule("established, IUCN threatened")
)

# Focal coverage by IUCN category and by seabird status, for the same decision.
focal_coverage |>
  filter(in_target) |>
  count(IUCN_Red_List_Category, in_new_paper)

focal_coverage |>
  filter(in_target) |>
  count(is_seabird, in_old_paper, in_new_paper)

# EQUIVALENTS OF 7b's THREE OUTPUTS, for anyone migrating off that script:
#   7_focal_species_completed.csv     -> files_csv (or files_resolved, all sources)
#   7_focal_species_unresolved.csv    -> files_unresolved
#   7_cac_species_without_focal_csv.csv ->
#       filter(focal_coverage, in_target, !has_focal_csv)
