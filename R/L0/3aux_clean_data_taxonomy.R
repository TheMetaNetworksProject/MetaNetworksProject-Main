# TITLE:            3aux_clean_data_taxonomy.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# DATA INPUT:       The data frame being cleaned, passed in by clean_data() in
#                   3_clean_data.R after text cleaning has run. Reads no files
#                   itself; the two crosswalk CSV paths are passed straight
#                   through to 3aux_clean_data_taxonomy_harmonize_names_to_gbif.R.
# DATA OUTPUT:      The same data frame with six columns added -- tx1_gbif,
#                   tx1_gbif_rank, tx1_gbif_usageKey and the tx2 equivalents
#                   (the accepted GBIF name, its rank and its GBIF key for
#                   taxa1_scientific and taxa2_scientific) -- plus an error
#                   recorded against every name that did not resolve.
#                   The crosswalk and manual-matches CSVs are rewritten as a
#                   side effect of the GBIF script. When taxa_sources_path is
#                   given, the (raw_name, taxa_group, source_file) table is
#                   also written there -- the standardized names paired with
#                   the datasheets they were typed into, which
#                   4_harmonize_names_to_checklist.R reads to tell its manual
#                   reviewers where to go and fix a name.
# DATE:             initiated: 6 October 2026; last updated December 2026
# OVERVIEW:         The taxonomy step of clean_data(), in three parts:
#                     2. standardize_taxon_names() tidies the scientific and
#                        common name columns (spacing, "spp." -> "sp.",
#                        capitalisation), logging each change as a warning.
#                     3. harmonize_taxonomy_gbif() pulls every
#                        (name, taxa_group, source_file) row out of the
#                        taxa1_*/taxa2_* columns and hands them to the GBIF
#                        script, which matches anything new and returns the
#                        crosswalk.
#                     4. check_taxa_gbif() looks each row's two names up in
#                        that crosswalk. A name that resolved gets its accepted
#                        GBIF name, rank and key; one that did not gets an
#                        error saying what to do about it.
#
#                   This is the only script that knows the MetaNetworks column
#                   names and the clean_data() error/warning contract. It
#                   reads the crosswalk only through the accessors in the GBIF
#                   script, so it never touches a crosswalk column directly or
#                   hard-codes a match_status value.
#
#                   No rows are dropped here. An error flags the whole source
#                   file, and move_flagged_files() in 3_clean_data.R is what
#                   removes it.
# REQUIRES:         3aux_clean_data_taxonomy_harmonize_names_to_gbif.R and
#                   3aux_clean_data_basic_formatting.R (both sourced below).
#                   dplyr is used namespace-qualified; neither sourced script
#                   attaches packages, so 3_clean_data.R owns any library()
#                   calls.
# NOTES:            The GBIF step needs a network connection, and a GBIF
#                   outage will stop clean_data(). Names from files that get
#                   flagged for other reasons are still added to the
#                   crosswalk; a typo later fixed at source leaves a harmless
#                   stale row behind, and its row in the manual-matches CSV
#                   should be deleted by hand (the error message says so).
# NOTE:             Original version of this code was manually created, but was refactored and
#                   comments were added using AI. All code was human-reviewed after refactoring.

# ---- 1. Dependencies --------------------------------------------------------

source("./R/L0/3aux_clean_data_basic_formatting.R")
source("./R/L0/3aux_clean_data_taxonomy_harmonize_names_to_gbif.R")

# ---- 2. Tidy the taxon name columns -----------------------------------------

#' Standardize taxa1/taxa2 scientific and common name columns
#'
#' Applied to taxa1_scientific / taxa2_scientific and taxa1_common /
#' taxa2_common:
#'   - normalises the "unidentified" qualifier and its common misspelling, so
#'     "unid.duck", "unid duck" and "undi. duck" all become "unid. duck"
#'   - rewrites "spp." as "sp."
#'   - collapses repeated spaces
#'   - sentence-cases scientific names (leaving "unid." entries alone) and
#'     title-cases common names
#' Every value that changes is logged as a warning carrying the original.
#' @param df harmonized data frame
#' @returns df with the name columns rewritten and warnings appended
standardize_taxon_names <- function(df) {
  sci_cols <- intersect(c("taxa1_scientific", "taxa2_scientific"), names(df))
  common_cols <- intersect(c("taxa1_common", "taxa2_common"), names(df))

  # shared by both kinds of column: qualifier, abbreviation, spacing
  tidy_shared <- function(x) {
    x <- gsub("(?i)\\bun(?:id|di)[. ]+(?=[A-Za-z])", "unid. ", x, perl = TRUE)
    x <- gsub("\\bspp\\.", "sp.", x)
    gsub(" {2,}", " ", x)
  }

  # log every changed value as a warning, then write the column back
  record <- function(df, col, original, x) {
    changed <- which(!is.na(original) & !is.na(x) & original != x)
    df <- add_note(
      df,
      changed,
      paste0(col, ": standardized from '", original[changed], "'"),
      "warning"
    )
    df[[col]] <- x
    df
  }

  for (col in sci_cols) {
    original <- df[[col]]
    x <- tidy_shared(original)

    # a scientific name is sentence-cased, but "unid. Vireonidae" is not a
    # scientific name and is left as it is
    to_sentence <- !is.na(x) & !grepl("(?i)^unid\\.", x)
    if (any(to_sentence)) {
      v <- x[to_sentence]
      x[to_sentence] <- paste0(
        toupper(substring(v, 1, 1)),
        tolower(substring(v, 2))
      )
    }

    df <- record(df, col, original, x)
  }

  for (col in common_cols) {
    original <- df[[col]]
    x <- trimws(tidy_shared(original))

    # common names are title-cased word by word
    non_na <- !is.na(x)
    if (any(non_na)) {
      x[non_na] <- vapply(
        strsplit(x[non_na], " "),
        function(w) {
          paste(
            toupper(substring(w, 1, 1)),
            tolower(substring(w, 2)),
            sep = "",
            collapse = " "
          )
        },
        character(1)
      )
    }

    df <- record(df, col, original, x)
  }

  df
}

# ---- 3. Update the crosswalk for the names in this data frame ---------------

#' Match every taxon name in df against GBIF
#'
#' Stacks the taxa1_* and taxa2_* columns into one long table of
#' (raw_name, taxa_group, source_file) rows and hands it to
#' taxa_update_gbif_crosswalk(), which does the querying, applies hand-entered
#' corrections, and writes the crosswalk files. This wrapper exists only to
#' keep knowledge of the MetaNetworks column names on this side of the split.
#' @param df data frame with taxa1_scientific, taxa1_group, taxa2_scientific,
#'   taxa2_group and source_file
#' @param crosswalk_path where the published crosswalk is written
#' @param manual_matches_path the manual GBIF matches CSV
#' @param taxa_sources_path where to write the (raw_name, taxa_group,
#'   source_file) table, or NULL to write nothing. Saved here rather than
#'   rebuilt later because these names have been through
#'   standardize_taxon_names() and so are the ones the crosswalk is keyed on;
#'   2_harmonized_df.rds is written before that and no longer joins.
#' @param new_crosswalk TRUE = re-query every name against GBIF
#' @returns the updated crosswalk
harmonize_taxonomy_gbif <- function(
  df,
  crosswalk_path,
  manual_matches_path,
  taxa_sources_path = NULL,
  new_crosswalk = FALSE
) {
  taxa_cols <- c(
    "taxa1_scientific",
    "taxa1_group",
    "taxa2_scientific",
    "taxa2_group",
    "source_file"
  )
  stopifnot(all(taxa_cols %in% names(df)))

  # one row per name occurrence. (raw_name, taxa_group) is the crosswalk key;
  # source_file only tells a reviewer which datasheet to go and fix.
  # Deduplication and NA-dropping happen in taxa_update_gbif_crosswalk().
  taxa <- rbind(
    data.frame(
      raw_name = df$taxa1_scientific,
      taxa_group = df$taxa1_group,
      source_file = df$source_file,
      stringsAsFactors = FALSE
    ),
    data.frame(
      raw_name = df$taxa2_scientific,
      taxa_group = df$taxa2_group,
      source_file = df$source_file,
      stringsAsFactors = FALSE
    )
  )

  if (!is.null(taxa_sources_path)) {
    taxa_sources <- unique(taxa[!is.na(taxa$raw_name), ])
    utils::write.csv(
      taxa_sources,
      taxa_sources_path,
      row.names = FALSE,
      na = ""
    )
    message(
      "harmonize_taxonomy_gbif(): wrote ",
      nrow(taxa_sources),
      " (raw_name, taxa_group, source_file) row(s) to ",
      taxa_sources_path,
      "."
    )
  }

  taxa_update_gbif_crosswalk(
    taxa = taxa,
    crosswalk_path = crosswalk_path,
    manual_matches_path = manual_matches_path,
    new_crosswalk = new_crosswalk
  )
}

# ---- 4. Attach GBIF names, flag what did not resolve ------------------------

#' Add accepted GBIF names to each row and record errors for the rest
#'
#' Updates the crosswalk, then looks up each row's (name, taxa_group) pair for
#' taxa1 and taxa2 in turn:
#'   - resolved: fills tx<n>_gbif, tx<n>_gbif_rank and tx<n>_gbif_usageKey
#'   - unresolved: leaves them empty and records a note telling the reader to
#'     fix the typo or supply a GBIF key by hand
#'   - confirmed_no_match: leaves them empty and records a note telling the
#'     reader to delete the interaction, since an interaction with a taxon GBIF
#'     does not recognise cannot go in the dataset
#' Rows with no name are skipped -- check_mandatory_fields() deals with those.
#'
#' Notes start with "<column>: " and contain no "; ", which is what lets
#' move_flagged_files() split them apart again.
#' @param df data frame with the taxa1/taxa2 scientific and group columns
#' @param crosswalk_path where the published crosswalk is written
#' @param manual_matches_path the manual GBIF matches CSV
#' @param taxa_sources_path passed to harmonize_taxonomy_gbif(); NULL writes
#'   nothing
#' @param new_crosswalk passed to harmonize_taxonomy_gbif()
#' @param on_invalid "error" (flags the source file) or "warning"
#' @returns df with the six tx1_/tx2_ columns added and notes appended
check_taxa_gbif <- function(
  df,
  crosswalk_path,
  manual_matches_path,
  taxa_sources_path = NULL,
  new_crosswalk = FALSE,
  on_invalid = c("error", "warning")
) {
  on_invalid <- match.arg(on_invalid)

  crosswalk <- harmonize_taxonomy_gbif(
    df,
    crosswalk_path = crosswalk_path,
    manual_matches_path = manual_matches_path,
    taxa_sources_path = taxa_sources_path,
    new_crosswalk = new_crosswalk
  )

  manual_file <- basename(manual_matches_path)

  # output column prefix -> the input name and group columns it comes from
  name_cols <- c(tx1 = "taxa1_scientific", tx2 = "taxa2_scientific")
  group_cols <- c(tx1 = "taxa1_group", tx2 = "taxa2_group")

  for (prefix in names(name_cols)) {
    col <- name_cols[[prefix]]
    taxon_names <- df[[col]]
    taxon_groups <- df[[group_cols[[prefix]]]]

    # one row per row of df, in order
    hit <- taxa_crosswalk_lookup(crosswalk, taxon_names, taxon_groups)

    df[[paste0(prefix, "_gbif")]] <- hit$gbif_name
    df[[paste0(prefix, "_gbif_rank")]] <- hit$gbif_rank
    df[[paste0(prefix, "_gbif_usageKey")]] <- hit$gbif_usageKey

    has_name <- !is.na(taxon_names)
    is_no_match <- has_name & hit$match_status == "confirmed_no_match"
    is_unresolved <- has_name & !hit$resolved & !is_no_match

    # a typo, or a name that needs a GBIF key supplied by hand
    rows <- which(is_unresolved)
    df <- add_note(
      df,
      rows,
      sprintf(
        paste0(
          "%s: '%s' (taxa_group '%s') could not be matched to GBIF ",
          "(match_status = %s). ",
          "If this is a typo, correct it in the source file AND delete the ",
          "row for '%s' from %s. ",
          "If it is not a typo, enter the correct GBIF usageKey in the ",
          "manual_gbif_usageKey column for this raw_name and taxa_group in ",
          "%s (or NO_MATCH if GBIF has no match) and re-run."
        ),
        col,
        taxon_names[rows],
        taxon_groups[rows],
        hit$match_status[rows],
        taxon_names[rows],
        manual_file,
        manual_file
      ),
      on_invalid
    )

    # reviewed by a human and confirmed to have no GBIF match
    rows <- which(is_no_match)
    df <- add_note(
      df,
      rows,
      sprintf(
        paste0(
          "%s: '%s' (taxa_group '%s') has no GBIF match ",
          "(marked NO_MATCH in %s). ",
          "Interactions with a taxon that has no GBIF match are not allowed ",
          "in the dataset -- remove this interaction from the source file. ",
          "If the name is actually a typo, correct it in the source file ",
          "AND delete the row for '%s' from %s instead."
        ),
        col,
        taxon_names[rows],
        taxon_groups[rows],
        manual_file,
        taxon_names[rows],
        manual_file
      ),
      on_invalid
    )

    message(
      "check_taxa_gbif(): ",
      col,
      " -- ",
      sum(hit$resolved & has_name),
      " row(s) resolved, ",
      sum(is_unresolved),
      " unresolved, ",
      sum(is_no_match),
      " confirmed no match (all unresolved/no-match logged as ",
      on_invalid,
      ")."
    )
  }

  df
}

# ---- 5. Column order --------------------------------------------------------

#' Move the taxon columns to the front of the data frame
#'
#' Each taxon's name as it was entered, its group, and what GBIF resolved it to
#' end up side by side, so the match can be read without scrolling. The columns
#' identifying the record stay ahead of them, and everything else keeps the
#' order it already had. Columns that are not present are skipped.
#' @param df data frame after check_taxa_gbif()
#' @returns df with its columns reordered; no values change
taxon_cols_first <- function(df) {
  front <- c(
    # taxon 1: as entered, then as GBIF resolved it
    "taxa1_scientific",
    "taxa1_common",
    "taxa1_group",
    "tx1_gbif",
    "tx1_gbif_rank",
    "tx1_gbif_usageKey",
    # taxon 2
    "taxa2_scientific",
    "taxa2_common",
    "taxa2_group",
    "tx2_gbif",
    "tx2_gbif_rank",
    "tx2_gbif_usageKey"
  )
  front <- intersect(front, names(df))
  df[, c(front, setdiff(names(df), front)), drop = FALSE]
}
