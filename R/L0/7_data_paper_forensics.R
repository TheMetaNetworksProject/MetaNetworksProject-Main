# TITLE:            Row provenance audit: old vs. new metanetwork
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly
# COLLABORATORS:    Pat Bills, Phoebe Zarnetske, Lala Kounta
# DATA INPUT:       amn_cac_breeding.csv (old metanetwork, L1)
#                   avian_metanetwork_canada_ak_conus_avilist2026_wide.csv (new metanetwork, L1, chunked)
#                   1_files_with_schema.csv (output of 1_schema_audit.R: files eligible for the new metanetwork)
#                   data_paper_folder_structure.csv (listing of the L0 folders as they stood when the old
#                   metanetwork was generated)
# DATA OUTPUT:      recon (data frame, one row per source file, with a provenance label and row-count delta)
#                   summary_by_origin (data frame, one row per provenance category)
# DATE:             initiated: 16 December 2026
# OVERVIEW:         Explains why the new metanetwork has more rows than the old one. Every row in both
#                   versions carries the name of the L0 CSV it came from, so the difference in total rows
#                   can be split up file by file. Each source file is counted in both versions, and the
#                   change in its row count is assigned to one cause: rows added or removed inside a file
#                   that was in both versions, a file that is in the new version only, or a file that is in
#                   the old version only. Files in the new version only are then split by whether they
#                   existed on disk when the old version was built, and whether they sat in species_in_review
#                   at that point. The per-file changes sum to the overall difference in row counts, so the
#                   summary table accounts for every new row.
# REQUIRES:         ./R/L0/_chunk_it.R (load_chunk)
#                   1_schema_audit.R must have been run, so 1_files_with_schema.csv is current
# NOTES:            Files are matched between the four inputs on file name alone (basename), not full path.
#                   If the same file name occurs in more than one L0 folder, those files will be merged
#                   into a single row here and the counts for them will be wrong.

library(dplyr)

source("./R/L0/_chunk_it.R")

# ---- The two metanetwork versions ------------------------------------------
# The column holding the originating L0 file is named differently in each version.

df_orig <- read.csv("../MetaNetworksProject-Working/L1/amn_cac.csv")
df_new <- load_chunk(
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv"
)

orig_counts <- df_orig |>
  count(short_file = basename(entry_file), name = "n_old")

new_counts <- df_new |>
  count(short_file = basename(source_file), name = "n_new")

# ---- Which files exist now, and which existed then -------------------------
# eligible_now: every file 1_schema_audit.R currently considers eligible, plus the L0 folder it
# sits in today. available_then: every L0 species file that existed when the old version was built.
# A file missing from available_then was created after the old metanetwork was generated.

eligible_now <- read.csv("./R/L0/1_files_with_schema.csv") |>
  mutate(
    short_file = basename(file),
    folder_now = case_when(
      grepl("/L0/species_in_review/", file) ~ "species_in_review",
      grepl("/L0/species/", file) ~ "species",
      .default = "other"
    )
  ) |>
  select(short_file, folder_now)

available_then <- read.csv(
  "C:/Users/kelly/Downloads/data_paper_folder_structure.csv"
) |>
  filter(grepl("/L0/species/|/L0/species_in_review/", path)) |>
  mutate(
    short_file = basename(path),
    folder_then = if_else(
      grepl("/L0/species_in_review/", path),
      "species_in_review",
      "species"
    )
  ) |>
  select(short_file, folder_then) |>
  distinct()

# ---- Assign every file a provenance category -------------------------------
# full_join keeps files that appear in only one version; the row count for the version a file is
# absent from is then 0. delta is the number of rows that file contributes to the overall increase.

recon <- full_join(orig_counts, new_counts, by = "short_file") |>
  mutate(n_old = coalesce(n_old, 0L), n_new = coalesce(n_new, 0L)) |>
  left_join(eligible_now, by = "short_file") |>
  left_join(available_then, by = "short_file") |>
  mutate(
    delta = n_new - n_old,
    origin = case_when(
      n_new == 0 ~ "old only: file no longer in metanetwork",
      n_old > 0 & delta > 0 ~ "both: rows added within file",
      n_old > 0 & delta < 0 ~ "both: rows dropped within file",
      n_old > 0 ~ "both: row count unchanged",
      is.na(folder_then) ~ "new file: created after old version",
      folder_then ==
        "species_in_review" ~ "new file: existed then, was in review",
      .default = "new file: existed then, not in review"
    )
  )

# ---- Summary ---------------------------------------------------------------
# The delta column sums to the difference in total rows between the two versions, so every new row
# is attributed to exactly one category here.

summary_by_origin <- recon |>
  group_by(origin) |>
  summarise(
    n_files = n(),
    rows_old = sum(n_old),
    rows_new = sum(n_new),
    delta = sum(delta)
  ) |>
  arrange(desc(abs(delta)))

summary_by_origin

sum(recon$delta)
nrow(df_new) - nrow(df_orig)

# ---- Detail tables to inspect ----------------------------------------------

# Files present in both versions whose row count moved, largest change first.
recon |>
  filter(n_old > 0, n_new > 0, delta != 0) |>
  arrange(desc(abs(delta))) |>
  select(short_file, folder_then, folder_now, n_old, n_new, delta)

# Files contributing rows to the new version only, grouped by why they were absent before.
recon |>
  filter(n_old == 0) |>
  arrange(origin, desc(n_new)) |>
  select(short_file, origin, folder_then, folder_now, n_new)

# Files that contributed rows to the old version and none to the new one.
recon |>
  filter(n_new == 0) |>
  arrange(desc(n_old)) |>
  select(short_file, folder_then, folder_now, n_old)

# Files in the new metanetwork that are not in the current eligibility list. Should be empty;
# anything here means 1_files_with_schema.csv is out of date relative to the new metanetwork.
recon |>
  filter(n_new > 0, is.na(folder_now)) |>
  select(short_file, n_new)


#################################################################################
# Saved from 6 to add back in

na_interactions <- df_av |>
  # Drop records in which either taxon has no AviList taxon. These are names the
  # crosswalk marked confirmed_no_match or left unmatched, so they have no
  # checklist_id and never reached the regional crosswalk. A record missing half
  # its harmonized taxonomy cannot be published against AviList.
  filter(!is.na(tx1_name), !is.na(tx2_name)) |>
  # Retain an interaction if either partner occurs in Canada/Alaska/CONUS.
  filter(tx1_in_region | tx2_in_region) |>
  mutate(both_taxa_in_region = tx1_in_region & tx2_in_region)

write.csv(
  na_interactions,
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv",
  row.names = F
)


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

write.csv(
  na_interactions_narrow,
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026.csv",
  row.names = F
)
