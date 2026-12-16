# TITLE:            3_clean_data.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# DATA INPUT:       ../MetaNetworksProject-Working/L0/2_harmonized_df.rds -- one row per interaction
#                     record, tagged with the source_file it came from
#                   column_names.csv -- the schema: each column's data type
#                     and whether it is mandatory
#                   3aux_interaction_corrections.csv -- known interaction-type
#                     typos and what they should say
#                   The GBIF crosswalk and manual-matches CSVs, if they exist
#                     (see 3aux_clean_data_taxonomy_harmonize_names_to_gbif.R)
# DATA OUTPUT:      df_clean  -- every row, with `errors` and `warnings`
#                     columns describing what cleaning found
#                   df_final  -- df_clean minus every row belonging to a
#                     source file that had at least one error; written to
#                     ../MetaNetworksProject-Working/3_df_final.csv
#                   Flagged source files are moved into taxa_flagged and their
#                     errors appended to flagged_file_metadata.csv.
#                   The two GBIF crosswalk CSVs and the manual-matches CSV are
#                     rewritten by the taxonomy step, as is the taxa-sources
#                     CSV: the standardized taxon names paired with the
#                     datasheets they were typed into, which
#                     4_harmonize_names_to_checklist.R reads to tell its manual
#                     reviewers where to go and fix a name.
# DATE:             initiated: 10 Aug 2026; last updated: December 2026
# OVERVIEW:         Cleans the harmonized interaction data in four passes, in
#                   this order for a reason:
#                     1. text cleaning, so later steps see tidy strings
#                     2. column-specific cleaning, while values are still
#                        strings (type coercion would break string recoding)
#                     3. taxonomy, so the names queried against GBIF are the
#                        cleaned ones
#                     4. validation and type coercion last, so values filled
#                        in by earlier steps are not flagged as missing
#                   Then, separately, move_flagged_files() takes every source
#                   file with an error out of circulation.
#
#                   Every problem is recorded, not fixed silently. A bad value
#                   in a mandatory column is an `error`; the same value
#                   anywhere else is a `warning`. Only errors flag a file.
#
#                   TO ADD A NEW COLUMN-SPECIFIC CLEANER:
#                     1. write 3aux_clean_data_<column>.R defining a function
#                        that takes df (plus on_invalid and whatever else it
#                        needs) and returns df with notes appended to `errors`
#                        / `warnings` -- see add_note() in
#                        3aux_clean_data_basic_formatting.R
#                     2. source() it in section 1 below
#                     3. call it in pass 2 of clean_data(), using
#                        on_invalid_for(<column>, mandatory_cols) to decide
#                        error vs. warning
# REQUIRES:         2_harmonize_datasheet_versions.R must have run.
#                   3aux_clean_data_basic_formatting.R,
#                   3aux_clean_data_life_history.R,
#                   3aux_clean_data_interaction.R,
#                   3aux_clean_data_taxonomy.R, 1aux_flagged_files.R.
#                   rgbif and tidyverse. The taxonomy pass calls GBIF over the
#                   network.
# NOTE:             Original version of this code was manually created, but was refactored and
#                   comments were added using AI. All code was human-reviewed after refactoring.

# ---- 1. Dependencies --------------------------------------------------------

source("./R/L0/3aux_clean_data_basic_formatting.R")
source("./R/L0/3aux_clean_data_life_history.R")
source("./R/L0/3aux_clean_data_interaction.R")
source("./R/L0/3aux_clean_data_taxonomy.R") # needs the line above first
source("./R/L0/1aux_flagged_files.R") # flag_files(), flagged_dir, taxa_source_dirs
source("./R/L0/_chunk_it.R") # For saving output files in chunks

# ---- 2. Master cleaning function --------------------------------------------

#' Run every cleaning pass over the harmonized data frame
#'
#' Nothing is dropped and nothing is corrected silently: each pass appends to
#' the `errors` and `warnings` columns. See the OVERVIEW above for why the
#' passes run in this order.
#' @param df harmonized data frame; must have a source_file column
#' @param schema data frame from column_names.csv (column_name, data_format,
#'   mandatory_col)
#' @param corrections data frame with columns "incorrect" and "correct"
#' @param mandatory_cols names of the mandatory columns; a bad value in one of
#'   these is an error, anywhere else a warning
#' @param gbif_crosswalk_path where the published GBIF crosswalk is written
#' @param gbif_manual_matches_path the manual GBIF matches CSV
#' @param taxa_sources_path where to write the (raw_name, taxa_group,
#'   source_file) table, or NULL to write nothing. Written during pass 3, so
#'   the names in it have been through standardize_taxon_names() and match the
#'   crosswalk's raw_name -- unlike 2_harmonized_df.rds, which is saved before
#'   this script runs.
#' @param new_crosswalk TRUE = re-query every name against GBIF
#' @param extra_interactions interaction values to accept for this run on top
#'   of interactions.csv, for a subset that needs a value the project's
#'   vocabulary deliberately leaves out (co-occurrence). Anything listed here
#'   must also survive harmonization: 2_harmonize_datasheet_versions.R drops
#'   co-occurrence rows unless its keep_cooccurrence is TRUE. Getting the two
#'   out of step in the other direction is the expensive mistake -- a row that
#'   reaches here and is not permitted is an error, and an error takes its
#'   whole source file out of df_final.
#' @returns df with `errors`, `warnings` and the six tx1_/tx2_ GBIF columns
clean_data <- function(
  df,
  schema,
  corrections,
  mandatory_cols,
  gbif_crosswalk_path,
  gbif_manual_matches_path,
  taxa_sources_path = NULL,
  new_crosswalk = FALSE,
  extra_interactions = character(0)
) {
  stopifnot("source_file" %in% names(df))
  numeric_cols <- schema$column_name[
    schema$data_format %in% c("numeric", "integer")
  ]

  df <- init_note_cols(df)

  # pass 1: text cleaning
  df <- clean_collapse_spaces(df)
  df <- clean_numeric_commas(df, numeric_cols)
  df <- flag_backfilled_urls(df)

  # pass 2: column-specific cleaning
  df <- standardize_life_history_season(
    df,
    "tx1_life_history_season",
    on_invalid = on_invalid_for("tx1_life_history_season", mandatory_cols)
  )
  df <- standardize_life_history_season(
    df,
    "tx2_life_history_season",
    on_invalid = on_invalid_for("tx2_life_history_season", mandatory_cols)
  )
  df <- standardize_interactions(
    df,
    on_invalid = on_invalid_for("interaction", mandatory_cols),
    corrections = corrections,
    permitted = c(permitted_interactions$interaction, extra_interactions)
  )
  df <- check_effect_values(df)

  # pass 3: taxonomy. Names that will not resolve to a GBIF taxon are errors,
  # which flags their source file.
  df <- standardize_taxon_names(df)
  df <- check_taxa_gbif(
    df,
    crosswalk_path = gbif_crosswalk_path,
    manual_matches_path = gbif_manual_matches_path,
    taxa_sources_path = taxa_sources_path,
    new_crosswalk = new_crosswalk,
    on_invalid = "error"
  )

  # pass 4: validation and typing
  df <- validate_latlon(df, mandatory_cols)
  df <- coerce_col_types(df, schema, mandatory_cols)
  df <- check_mandatory_fields(df, mandatory_cols)

  # each taxon's entered name beside the GBIF taxon it resolved to
  taxon_cols_first(df)
}

# ---- 3. Move flagged files out of circulation -------------------------------

#' Quarantine every source file that produced at least one error
#'
#' A file with any non-NA `errors` value is moved out of its folder into
#' `flagged_dir`, and all of its rows are removed from the data frame. Files
#' with only warnings are left alone. Every file is located before anything
#' moves, so a missing file stops the function with nothing moved. The files
#' themselves are moved unmodified.
#'
#' The errors are appended to `flagged_file_metadata.csv` in `flagged_dir`,
#' one row per (source file, row number, individual error message); duplicates
#' are not re-added. That file is shared with 1_schema_audit.R.
#'
#' Row numbers come from `row_col` (source_row, stamped before any rows were
#' dropped or reshaped). Without it, the row's position within its source file
#' is used instead, which only holds if nothing upstream filtered or reordered
#' df. A combined error message is split back apart on "; " only where the next
#' piece starts with "<column>: ", so values containing "; " survive intact.
#' @param df cleaned data frame from clean_data()
#' @param source_dirs folders the source files might be in
#' @param flagged_dir folder to move flagged files into
#' @param file_col column holding the source file name
#' @param row_col column holding each row's original row number in its file
#' @param move TRUE = write the metadata and move the files; FALSE = dry run
#'   that only locates and lists them
#' @returns list(data = df without the flagged files' rows,
#'   flagged = data frame of source_file, row, error)
move_flagged_files <- function(
  df,
  source_dirs,
  flagged_dir,
  file_col = "source_file",
  row_col = "source_row",
  move = TRUE
) {
  stopifnot(file_col %in% names(df), "errors" %in% names(df))

  flagged_files <- unique(df[[file_col]][!is.na(df$errors)])
  in_flagged <- df[[file_col]] %in% flagged_files

  row_in_file <- if (row_col %in% names(df)) {
    df[[row_col]]
  } else {
    ave(seq_len(nrow(df)), df[[file_col]], FUN = seq_along)
  }

  error_rows <- which(!is.na(df$errors))
  messages <- strsplit(
    df$errors[error_rows],
    "; (?=[A-Za-z0-9_]+: )",
    perl = TRUE
  )
  flagged <- data.frame(
    source_file = rep(df[[file_col]][error_rows], lengths(messages)),
    row = rep(row_in_file[error_rows], lengths(messages)),
    error = as.character(unlist(messages)),
    stringsAsFactors = FALSE
  )
  flagged <- unique(flagged)
  flagged <- flagged[order(flagged$source_file, flagged$row), ]
  rownames(flagged) <- NULL

  # locates every file, appends to flagged_file_metadata.csv, then moves them
  flag_files(
    flagged,
    source_dirs = source_dirs,
    flagged_dir = flagged_dir,
    move = move
  )

  list(data = df[!in_flagged, ], flagged = flagged)
}

# ---- 4. Run -----------------------------------------------------------------

df <- load_chunk(
  "../MetaNetworksProject-Working/L0/2_harmonized_df_with_cooccur.rds"
)

# paths -- adjust to your folder layout
schema_path <- "./docs/interaction_metadata_schemas/column_names.csv"
corrections_path <- "./R/L0/3aux_interaction_corrections.csv"
output_path <- "../MetaNetworksProject-Working/L0/complete_harmonized_metanetwork_with_cooccur.csv"

# the published crosswalk (kingdom to subspecies). The GBIF script also writes
# master_metanetworks_gbif_crosswalk_full.csv beside it, carrying every rank,
# and reads that one back on the next run.
gbif_crosswalk_path <- "./docs/master_metanetworks_gbif_crosswalk.csv"
gbif_manual_matches_path <- "./R/L0/3aux_clean_data_taxonomy_gbif_manual_matches.csv"

# the standardized names and the datasheets they came from, read by
# 4_harmonize_names_to_checklist.R. Set to NULL to skip writing it.
taxa_sources_path <- "./R/L0/3aux_clean_data_taxonomy_taxa_sources.csv"

# both defined in 1aux_flagged_files.R, so this script and 1_schema_audit.R
# always write to the same flagged_file_metadata.csv
source_dirs <- taxa_source_dirs

schema <- read.csv(schema_path, stringsAsFactors = FALSE)
schema <- schema[!is.na(schema$column_name), ]
corrections <- read.csv(corrections_path, stringsAsFactors = FALSE)

# Interaction values accepted for this run only, on top of interactions.csv.
#
# co-occurrence is deliberately NOT in the project's interaction vocabulary --
# it records that two taxa were seen in the same place, not that either
# affected the other -- but some subsets want it, so it is turned on here per
# run rather than added to the schema sheet.
#
# This must agree with keep_cooccurrence in 2_harmonize_datasheet_versions.R.
# That script drops co-occurrence rows during harmonization unless its switch
# is TRUE, so listing a value here that never arrives does nothing. The
# dangerous direction is the opposite one: if harmonization keeps the rows and
# this list does not cover them, every one is an error, and an error removes
# its ENTIRE source file from df_final -- every other interaction in that
# datasheet with it.
#
# Set to character(0) for a run that should behave as it always has.
extra_interactions <- c("co-occur")

mandatory_cols <- schema$column_name[
  !is.na(schema$mandatory_col) & schema$mandatory_col == "x"
]

df_clean <- clean_data(
  df,
  schema = schema,
  corrections = corrections,
  mandatory_cols = mandatory_cols,
  gbif_crosswalk_path = gbif_crosswalk_path,
  gbif_manual_matches_path = gbif_manual_matches_path,
  taxa_sources_path = taxa_sources_path,
  new_crosswalk = FALSE, # TRUE = re-query every name against GBIF
  extra_interactions = extra_interactions
)

result <- move_flagged_files(
  df_clean,
  source_dirs = source_dirs,
  flagged_dir = flagged_dir,
  move = TRUE # FALSE = dry run; list the files but move nothing
)
df_final <- result$data
df_flagged <- result$flagged

# Save output in chunks
chunk_it(df_final, output_path)
# write.csv(df_final, output_path, row.names = FALSE)
