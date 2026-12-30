# TITLE:            _focal_species_names.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       none -- this file defines functions only
# DATA OUTPUT:      none
# DATE:             initiated: 30 December 2026
# OVERVIEW:         Helper functions shared by 6_generate_focal_species_list.R and
#                   8_focal_species_coverage_comparison.R. They turn data sheet file
#                   names into the AviList taxa the sheets were compiled for.
#
#                   These live in their own file because both scripts must parse file
#                   names the SAME way. Script 6 parses the submitted sheets; script 8
#                   parses the file names recorded in the old and new data papers. If the
#                   two scripts parsed names differently, a parser disagreement would look
#                   like a dropped species.
# REQUIRES:         dplyr, stringr (loaded by the script that sources this file)
# NOTES:            Every function takes all of its inputs as arguments. Nothing here
#                   reads a file path or a data frame from the calling environment.

#' Stack several name columns of a crosswalk into one long two-column lookup, so
#' a single join finds a name wherever in the crosswalk it happens to sit.
#'
#' df         a crosswalk data frame
#' name_cols  the names of the columns that may hold a taxon name
#' value_col  the name of the column to return alongside each name
#'
#' Returns one row per distinct (name, value) pair; blanks in either are dropped.
stack_name_cols <- function(df, name_cols, value_col) {
  stacked <- do.call(
    rbind,
    lapply(name_cols, function(col) {
      data.frame(
        lookup_name = df[[col]],
        value = df[[value_col]],
        stringsAsFactors = FALSE
      )
    })
  )

  stacked |>
    filter(!is.na(lookup_name), !is.na(value)) |>
    distinct()
}

#' Turn data sheet file names into the taxon names they were compiled for.
#'
#' files  a vector of file names or file paths
#'
#' Sheets are named genus_species, usually with the recorder's initials appended:
#' "corvus_corax_KK.csv" becomes "Corvus corax". Everything after the second word
#' is dropped, because focal species are always at species rank -- a third word is
#' a qualifier, never part of the name. A file name with fewer than two words
#' yields NA and resolves to nothing, which is reported rather than guessed at.
filename_to_name <- function(files) {
  files |>
    basename() |>
    tools::file_path_sans_ext() |>
    gsub(pattern = "_", replacement = " ") |>
    str_squish() |>
    str_to_sentence() |>
    word(1, 2)
}

#' Resolve a vector of data sheet file paths to AviList taxa.
#'
#' files        a vector of file names or file paths
#' name_lookup  a two-column lookup (lookup_name, value) from stack_name_cols(),
#'              where value is the checklist_id
#'
#' Returns one row per file name; a name that matches no taxon keeps its row with
#' checklist_id NA, and a name that matches two taxa produces two rows.
resolve_files <- function(files, name_lookup) {
  data.frame(
    source_file = basename(files),
    focal_name_from_file = filename_to_name(files),
    stringsAsFactors = FALSE
  ) |>
    distinct() |>
    left_join(
      name_lookup,
      by = c("focal_name_from_file" = "lookup_name"),
      relationship = "many-to-many"
    ) |>
    rename(checklist_id = value)
}
