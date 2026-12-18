# TITLE:            Harmonize data sheet schema versions
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# DATA INPUT:       CSV files listed in 1_files_with_schema.csv (path: ./R/L0/1_files_with_schema.csv),
#                    each tagged with a schema_name (schema_1 through schema_11) identifying which of
#                    the historical column layouts that file was collected under, and with the version
#                    of the data sheet that schema represents. Both columns are written by
#                    1_schema_audit.R; the version originates in schema_versions in
#                    1aux_schema_common.R.
# DATA OUTPUT:      2_harmonized_df_with_cooccur.rds: a single, harmonized data frame combining
#                    every schema (schema_1 through schema_11) into the latest unified column
#                    structure, with an original_version column recording which meaningful version
#                    each row's source file came in as. Co-occurrence records are dropped unless
#                    keep_cooccurrence is TRUE; see the RUN section at the bottom.
#                   2_rows_per_version.csv: row counts per data sheet version, showing how many rows
#                    each version contributed and what the harmonization steps did to them.
# DATE:             initiated: August 2026; last updated: December 2026
# OVERVIEW:         Harmonizes each raw data sheet to the newest schema, one file at a time.
#                    A small registry maps each schema_name to (a) the meaningful "version" of the
#                    data collection protocol that it represents, and (b) any column-naming quirks specific
#                    to that schema that need fixing before it matches its version's canonical shape.
#                    A second registry holds one "upgrader" per version transition (v1->v2, v2->v3,
#                    v3->v4, v4->v5), capturing only the changes that reflect real changes to the
#                    data (as opposed to incidental naming differences between data sheets of the
#                    same version). harmonize_datasheet() runs a single file through its schema fix
#                    and then the chain of version upgraders up to the newest version, tagging the
#                    file with original_version along the way so that tag is never touched again.
#                    It also returns per-file row counts at each stage, which the RUN section at the
#                    bottom summarises by version.
# NOTE:              "Schemas" represent unique combinations of columns in the MetaNetworks
#                    CSVs. Sometimes these column combinations were the result of deliberate changes
#                    in the data sheet and other time, they were accidental misspellings or deletions.
#                    Which major "version" of the data sheet each schema belongs to is recorded in
#                    schema_versions in 1aux_schema_common.R.
#
#                    schema_versions in 1aux_schema_common.R is the single source of truth for which
#                    schema belongs to which version. This script keeps no copy of it: it uses the
#                    version column that 1_schema_audit.R stamped onto each file. The same mapping is
#                    also annotated by hand in the version row of 1_schema_cols.xlsx, but that copy is
#                    for reading only -- nothing in the pipeline reads it, and it can fall out of date.
#
#                    The schema/version crosswalk covers the historical data sheets, where accidental
#                    column variations produced several schemas per version. Going forward, a CSV whose
#                    columns match no registered schema is flagged by 1_schema_audit.R and reviewed by
#                    hand rather than registered automatically. If review decides the change was
#                    deliberate and should become a new version of the data sheet: number the schema
#                    with 1b_schema_register.R, add it to schema_versions in 1aux_schema_common.R,
#                    append the version to version_sequence below, add one function to
#                    version_upgraders for the new transition, and add an entry to schema_registry if
#                    the schema needs any column fixes.
#
# NOTE:              Original version of this code was manually created, but was refactored and
#                    comments were added using AI. All code was human-reviewed after refactoring.

# Harmonize data sheet versions

library(tidyverse)

source("./R/L0/_chunk_it.R")

file_info_path <- "./R/L0/1_files_with_schema.csv"
file_info <- read.csv(file_info_path)

# Skip files with no real content -- a header-only sheet, or one where every
# cell is NA/blank -- before they ever reach harmonize_datasheet().
n_before <- nrow(file_info)
file_info <- file_info |> filter(is.na(has_content) | has_content)
n_skipped <- n_before - nrow(file_info)
if (n_skipped > 0) {
  message(sprintf(
    "Skipping %d blank/empty file(s) before harmonizing.",
    n_skipped
  ))
}

# ============================================================================
# GENERIC HELPER FUNCTIONS
# ============================================================================

# Collapse several old columns into one new column per row, keeping only
# unique, non-blank values and joining them with "; "; drops the old columns
# (except when old_cols and new_col overlap)
concatenate_cols <- function(df, old_cols, new_col) {
  df |>
    mutate(across(all_of(old_cols), as.character)) |>
    rowwise() |>
    mutate(
      !!new_col := c_across(all_of(old_cols)) |>
        keep(~ !is.na(.x) & str_trim(.x) != "") |>
        unique() |>
        str_c(collapse = "; ")
    ) |>
    ungroup() |>
    select(-all_of(setdiff(old_cols, new_col)))
}

# Trim whitespace and convert blank/"NA" strings to true NA across all
# character columns in a data frame
clean_na <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.character(x)) {
      x <- trimws(x)
      x[x %in% c("", "NA")] <- NA
    }
    x
  })
  df
}

# Check whether a vector's values are non-missing and non-blank after trimming
has_content <- function(x) {
  x <- trimws(as.character(x))
  !is.na(x) & x != "" & x != "NA"
}

# Whether each value of an interaction column is a co-occurrence record.
#
# The test is a substring match on "occur", so it catches "co-occurrence",
# "co-occur" and "cooccurrence" alike -- but NOT a misspelling that loses the
# doubled c, such as "co-ocurrence". Those have always come through, and are
# handled as typos in 3aux_interaction_corrections.csv.
#
# Used in two places: finalize_harmonized_schema() drops these rows, and
# harmonize_datasheet() counts them. Defining the test once keeps the number
# reported and the rows removed from drifting apart.
is_cooccurrence <- function(x) {
  coalesce(str_detect(str_to_lower(x), "occur"), FALSE)
}

# Add each named column as NA if it isn't already present in df; leaves any
# column that already exists untouched. Used by version upgraders to add
# fields that only started being tracked as of that version, without
# clobbering the real values already present in a schema that already
# collected them (or that was already carried through a prior upgrade step).
add_missing_cols <- function(df, cols, fill = NA_character_) {
  for (col in cols) {
    if (!col %in% names(df)) {
      df[[col]] <- rep(fill, nrow(df))
    }
  }
  df
}

# Reshape a wide data frame with multiple paired source-URL/notes columns
# into a long format with one source_URL / text_excerpt pair per row,
# dropping rows where both the URL and notes are empty; preserves original
# row order via a temporary .orig_row index.
#
# This is the only step in the whole harmonization that changes the number of
# rows in a file: a row citing three sources becomes three rows, and a row
# citing none disappears.
#
# BACKFILL: if a later source's URL column (e.g. sourceB_URL) is blank but
# its paired notes column (e.g. notesB) has content, the URL is backfilled
# from the FIRST url column (url_cols[1], e.g. sourceA_URL) -- this covers
# entries where the same source was cited multiple times but the URL was
# only typed once, in sourceA. Backfilled rows are tagged
# source_url_backfilled = TRUE (rather than silently substituting the value)
# so the downstream audit script can flag and report on them instead of
# letting the substitution pass unnoticed.
reshape_sources <- function(df, url_cols, notes_cols, id_cols = NULL) {
  stopifnot(length(url_cols) == length(notes_cols))

  missing_cols <- setdiff(c(url_cols, notes_cols), names(df))
  if (length(missing_cols) > 0) {
    stop(sprintf(
      "reshape_sources(): df is missing expected column(s): %s",
      paste(missing_cols, collapse = ", ")
    ))
  }

  if (is.null(id_cols)) {
    id_cols <- setdiff(names(df), c(url_cols, notes_cols))
  }

  df$.orig_row <- seq_len(nrow(df))
  primary_url <- df[[url_cols[1]]]

  pieces <- lapply(seq_along(url_cols), function(i) {
    u <- df[[url_cols[i]]]
    n <- df[[notes_cols[i]]]
    keep <- has_content(u) | has_content(n)

    out <- df[keep, id_cols, drop = FALSE]
    u_keep <- u[keep]
    n_keep <- n[keep]

    backfilled <- rep(FALSE, length(u_keep))
    if (i > 1) {
      needs_backfill <- !has_content(u_keep) & has_content(n_keep)
      u_keep[needs_backfill] <- primary_url[keep][needs_backfill]
      backfilled[needs_backfill] <- TRUE
    }

    out$source_URL <- ifelse(has_content(u_keep), u_keep, NA_character_)
    out$text_excerpt <- ifelse(has_content(n_keep), n_keep, NA_character_)
    out$source_url_backfilled <- backfilled
    out$.orig_row <- df$.orig_row[keep]
    out
  })

  result <- do.call(rbind, pieces)
  result <- result[order(result$.orig_row), ]
  result$.orig_row <- NULL
  rownames(result) <- NULL

  result$source_URL <- as.character(result$source_URL)
  result$text_excerpt <- as.character(result$text_excerpt)

  result
}

# ============================================================================
# SCHEMA REGISTRY
# Holds one `normalize` function per schema_name: the incidental column-naming
# quirks specific to that one schema, fixed so the file matches the shared
# canonical shape for its version. Most schemas need no fixing at all and get
# an identity function.
#
# Which version each schema belongs to is NOT here. It lives in schema_versions
# in 1aux_schema_common.R and reaches this script through the version column of
# 1_files_with_schema.csv.
#
# TO ADD A FUTURE SCHEMA: add one entry here, and add the schema to
# schema_versions in 1aux_schema_common.R. If it's a minor naming variant of an
# existing version, set normalize to whatever renames/reshapes bring it in line
# with that version's other schemas. If it represents a genuinely new version,
# see version_sequence / version_upgraders below as well.
# ============================================================================

# Shared fix for schema_1, schema_2, schema_4, schema_5, schema_6: rename
# the sourceX_updatedURL columns to the canonical sourceX_URL names, fold
# the old OLDsourceA/OLDsourceB entries into sourceA_URL, and rename
# nonbreedingseason to breeding_migration.
normalize_shared_v1v2_naming <- function(df) {
  df |>
    rename(
      sourceA_URL = sourceAupdatedURL,
      sourceB_URL = sourceBupdatedURL,
      sourceC_URL = sourceCupdatedURL,
      sourceD_URL = sourceDupdatedURL,
      breeding_migration = nonbreedingseason
    ) |>
    concatenate_cols(c("OLDsourceA", "OLDsourceB"), "Oldsource") |>
    concatenate_cols(c("Oldsource", "sourceA_URL"), "sourceA_URL")
}

# Entries are grouped by version, in the same order as schema_versions in
# 1aux_schema_common.R, which is why the schema numbers are not in sequence.
schema_registry <- list(
  schema_1 = list(normalize = normalize_shared_v1v2_naming),

  schema_2 = list(
    normalize = function(df) {
      df |>
        normalize_shared_v1v2_naming() |>
        add_missing_cols("name_changes")
    }
  ),

  schema_5 = list(normalize = normalize_shared_v1v2_naming),

  schema_4 = list(normalize = normalize_shared_v1v2_naming),

  schema_6 = list(
    normalize = function(df) {
      df |>
        rename(DatabaseSearchURL = GoogleScholarURL) |>
        normalize_shared_v1v2_naming()
    }
  ),

  schema_8 = list(
    normalize = function(df) rename(df, breeding_migration = nonbreedingseason)
  ),

  schema_3 = list(normalize = function(df) df),

  schema_9 = list(
    normalize = function(df) rename(df, source_citation = Citation)
  ),

  schema_10 = list(
    normalize = function(df) mutate(df, source_citation = NA)
  ),

  schema_7 = list(normalize = function(df) df),

  schema_11 = list(normalize = function(df) df)
)

# ============================================================================
# VERSION UPGRADE CHAIN
# One function per transition, keyed by the version being upgraded FROM.
# Each captures only the changes that reflect a real change in what was
# collected -- never per-schema naming fixes (those belong in
# schema_registry above).
#
# TO ADD A FUTURE VERSION: append its name to version_sequence, and add a
# version_upgraders[["<previous latest version>"]] entry describing how to
# upgrade into it. Nothing else needs to change.
# ============================================================================

version_sequence <- c("v1", "v2", "v3", "v4", "v5")

version_upgraders <- list(
  # v1 -> v2: the one real difference is DatabaseSearchURL, a field that
  # starts at v2 and is absent from every v1 schema natively. v1 sheets get this
  # column added (empty) explicitly so the combined dataset has it consistently.
  v1 = function(df) add_missing_cols(df, "DatabaseSearchURL"),

  # v2 -> v3: the real change is collapsing the per-source sourceX_URL /
  # notesX wide columns into long source_URL / text_excerpt rows, and the
  # data started tracking life stage, interaction strength, time of year,
  # and source citation.
  #
  # reshape_sources() changes the row count -- see its comment above, and the
  # rows_added_by_reshape column in the RUN section's version summary.
  v2 = function(df) {
    df |>
      reshape_sources(
        url_cols = c(
          "sourceA_URL",
          "sourceB_URL",
          "sourceC_URL",
          "sourceD_URL"
        ),
        notes_cols = c("notesA", "notesB", "notesC", "notesD")
      ) |>
      add_missing_cols(c(
        "species1_lifestage",
        "species2_lifestage",
        "interaction_strength",
        "time_of_year",
        "source_citation"
      ))
  },

  # v3 -> v4: rename to the taxa1/taxa2 convention (replacing the
  # species1/species2 naming used since v1), drop other_species1 (no longer
  # part of the unified schema), and add the fields that started being
  # tracked at v4.
  v3 = function(df) {
    if (!"source_url_backfilled" %in% names(df)) {
      df$source_url_backfilled <- rep(FALSE, nrow(df))
    }
    df |>
      rename(
        effect_tx1_on_tx2 = effect_sp1_on_sp2,
        effect_tx2_on_tx1 = effect_sp2_on_sp1,
        taxa1_common = species1_common,
        taxa2_common = species2_common,
        taxa1_scientific = species1_scientific,
        taxa2_scientific = species2_scientific,
        taxa1_lifestage = species1_lifestage,
        taxa2_lifestage = species2_lifestage,
        interaction_excerpt = text_excerpt,
        tx1_life_history_season = breeding_migration
      ) |>
      add_missing_cols(c(
        "n_studies",
        "BOW_evidence",
        "tx2_life_history_season",
        "country",
        "location",
        "timing_location_excerpt",
        "year"
      )) |>
      select(-any_of("other_species1"))
  },

  # v4 -> v5:
  #
  # # Convert effect_tx1_on_tx2 to effect_on_tx2 and vice versa.
  #
  # New fields as of v5: elevation, latitude, longitude (structured
  # geolocation alongside the existing free-text `location`),
  # interaction_confidence, notes, taxa1_resolution, taxa2_resolution.
  #
  # taxa1_group/taxa2_group are NOT added here even though schema_11 has real
  # data in them -- see finalize_harmonized_schema() below, which needs to
  # treat them differently (defaulting pre-v5 files to "bird" without
  # clobbering v5's real values).

  v4 = function(df) {
    df |>
      rename(
        effect_on_tx2 = effect_tx1_on_tx2,
        effect_on_tx1 = effect_tx2_on_tx1
      ) |>
      add_missing_cols(c(
        "elevation",
        "interaction_confidence",
        "latitude",
        "longitude",
        "notes",
        "taxa1_resolution",
        "taxa2_resolution"
      ))
  }
)

# ============================================================================
# FINAL SCHEMA CLEANUP
# Applied once, unconditionally, after every file has been brought up to the
# newest version -- regardless of whether it arrived there natively or via
# the upgrade chain. Drops a couple of confirmed-not-useful fields, and
# stamps the fields that are constant for this dataset.

# ============================================================================

finalize_harmonized_schema <- function(df, keep_cooccurrence = FALSE) {
  df <- df |>
    # Remove columns no longer deemed useful
    dplyr::select(-any_of(c("n_studies", "name_changes"))) |>
    # Add in taxa groups to v1 to v4 data sheets (assumed bird)
    add_missing_cols(c("taxa1_group", "taxa2_group"), fill = "bird") |>

    add_missing_cols("BOW_evidence")

  # Remove co-occur interactions, unless this run wants them. Co-occurrence
  # records that two taxa were seen in the same place, not that either
  # affected the other, so it is not an interaction in the project's sense and
  # is dropped by default. See is_cooccurrence() above for exactly which values
  # count as co-occurrence.
  #
  # Keeping these rows is only half the job: 3_clean_data.R flags any value
  # missing from interactions.csv as an error, and an error removes the whole
  # source file, so a run with this TRUE needs "co-occurrence" in that script's
  # extra_interactions.
  if (!keep_cooccurrence) {
    df <- df |> filter(!is_cooccurrence(interaction))
  }

  df |>
    # Remove rows with no taxa names or interaction (assumed erroneous extra rows)
    filter(
      !if_all(c(taxa1_scientific, taxa2_scientific, interaction), is.na)
    ) |>
    select(-any_of("version")) |>
    rename(version = original_version)
}

# ============================================================================
# MAIN ENTRY POINT
# ============================================================================

# Harmonize a single raw data sheet to the newest schema version.
#
# file:              path to one raw CSV
# schema_name:       which schema (schema_1, schema_2, ...) this file was
#                     registered under (see 1b_schema_register.R)
# version:           the version of the data sheet this file was collected
#                     under, read from the version column of
#                     1_files_with_schema.csv (which 1_schema_audit.R fills in
#                     from schema_versions in 1aux_schema_common.R)
# schema_registry:   named list, see above
# version_upgraders: named list, see above
# version_sequence:  character vector of versions oldest to newest, see above
# keep_cooccurrence: FALSE (default) drops co-occurrence records; TRUE keeps
#                     them. See finalize_harmonized_schema().
#
# Returns a list with two elements:
#   data    the file's data harmonized to the newest version's columns, with
#            original_version recording the (meaningful) version this file's
#            schema natively belonged to -- set once, immediately after load,
#            and never touched by anything downstream.
#   counts  a one-row data frame of row counts at each stage of the
#            harmonization, used by the version summary in the RUN section.
#
# NOTE FOR CALLERS: this returns a list, not a data frame. Code that just
# wants the harmonized data needs the $data element.
harmonize_datasheet <- function(
  file,
  schema_name,
  version,
  focal_species_name,
  schema_registry,
  version_upgraders,
  version_sequence,
  keep_cooccurrence = FALSE
) {
  if (!schema_name %in% names(schema_registry)) {
    stop(sprintf(
      paste(
        "Schema '%s' (file: %s) is not registered in schema_registry.",
        "Add an entry for it -- with any column fixes it needs, or an identity",
        "function if it needs none -- before harmonizing this file."
      ),
      schema_name,
      file
    ))
  }

  schema_def <- schema_registry[[schema_name]]

  # A blank version means the schema is missing from schema_versions in
  # 1aux_schema_common.R; anything else here means the two have diverged.
  if (!version %in% version_sequence) {
    stop(sprintf(
      paste(
        "File '%s' (schema '%s') is stamped with version '%s', which is not in",
        "version_sequence (%s). Add the schema to schema_versions in",
        "1aux_schema_common.R and re-run 1_schema_audit.R, or, if this is a",
        "genuinely new version, add it to version_sequence and give it an",
        "upgrader."
      ),
      basename(file),
      schema_name,
      version,
      paste(version_sequence, collapse = ", ")
    ))
  }

  # 1. Load the raw file and tag it with the version it originally came in
  #    as. This column is never modified again by anything below.
  out <- read.csv(file, colClasses = "character") |>
    mutate(
      source_file = basename(file),
      original_version = version,
      focal_species_name = .env$focal_species_name,
      source_row = row_number() + 1L
    )

  n_raw_rows <- nrow(out)

  # 2. Fix up whatever column-naming quirks are specific to this one schema,
  #    so it matches the shared canonical shape for its native version.
  out <- schema_def$normalize(out)

  # 3. Walk the version chain from this file's native version up to the
  #    newest version, applying each transition's real (meaningful) change.
  from_index <- match(version, version_sequence)
  if (from_index < length(version_sequence)) {
    for (v in version_sequence[from_index:(length(version_sequence) - 1)]) {
      out <- version_upgraders[[v]](out)
    }
  }

  # reshape_sources(), inside the v2 -> v3 upgrade, is the only step in steps
  # 2 and 3 that changes the number of rows: it splits each row into one row
  # per cited source. So the change in row count here is entirely down to that
  # reshape. It is 0 for files already at v3 or newer, and it can be NEGATIVE,
  # because reshape_sources() also drops rows whose URL and notes columns are
  # all empty.
  n_rows_after_upgrade <- nrow(out)

  # Count co-occurrence records before step 4 removes them. With
  # keep_cooccurrence = TRUE they stay in the output, so this is "how many
  # co-occurrence rows this file has", not "how many were dropped" -- the RUN
  # section below reports which of the two applies to a given run.
  n_cooccurrence_rows <- sum(is_cooccurrence(out$interaction))

  # 4. Apply the one-time cleanup that defines the final unified schema.
  out <- out |>
    finalize_harmonized_schema(keep_cooccurrence = keep_cooccurrence) |>
    clean_na()

  # The counts travel back with the data rather than being recomputed from it:
  # the co-occurrence rows and the empty rows dropped in step 4 are gone from
  # the output, so they cannot be counted after the fact.
  list(
    data = out,
    counts = data.frame(
      source_file = basename(file),
      focal_species_name = focal_species_name,
      schema_name = schema_name,
      version = version,
      n_raw_rows = n_raw_rows,
      n_rows_after_upgrade = n_rows_after_upgrade,
      rows_added_by_reshape = n_rows_after_upgrade - n_raw_rows,
      n_cooccurrence_rows = n_cooccurrence_rows,
      n_final_rows = nrow(out),
      stringsAsFactors = FALSE
    )
  )
}

# Harmonize every file listed in file_info and combine the results. file_info
# must carry the file, schema_name and version columns written by
# 1_schema_audit.R.
# Uses dplyr::bind_rows() (rather than base rbind()) so this doesn't depend
# on every file ending up with identical columns in identical order -- any
# column missing for a given file is simply filled with NA in the combined
# result.
#
# Returns a list with two elements:
#   data    every file's harmonized data, row-bound into one data frame
#   counts  the per-file row counts, row-bound into one data frame (one row
#            per source file)
#
harmonize_all_datasheets <- function(
  file_info,
  schema_registry,
  version_upgraders,
  version_sequence,
  keep_cooccurrence = FALSE
) {
  results <- file_info |>
    purrr::pmap(function(file, schema_name, version, focal_species_name, ...) {
      harmonize_datasheet(
        file,
        schema_name,
        version,
        focal_species_name = focal_species_name,
        schema_registry,
        version_upgraders,
        version_sequence,
        keep_cooccurrence = keep_cooccurrence
      )
    })

  list(
    data = dplyr::bind_rows(purrr::map(results, "data")),
    counts = dplyr::bind_rows(purrr::map(results, "counts"))
  )
}

# ============================================================================
# RUN
# ============================================================================

# Keep co-occurrence records in the harmonized output? FALSE is the long-
# standing behaviour and the right default: co-occurrence says two taxa were
# seen in the same place, not that either affected the other.
#
# 2_harmonized_df.rds is shared by everything downstream, so flipping this
# changes what every consumer of that file sees -- it is not scoped to one
# analysis. A run with it TRUE also needs "co-occurrence" listed in
# extra_interactions in 3_clean_data.R, or every datasheet containing one is
# flagged and loses all of its rows.
keep_cooccurrence <- TRUE

harmonized <- harmonize_all_datasheets(
  file_info,
  schema_registry,
  version_upgraders,
  version_sequence,
  keep_cooccurrence = keep_cooccurrence
)

harmonized_df <- harmonized$data
row_counts <- harmonized$counts # one row per source file

# Save output (divided by rows into chunks)
# saveRDS(
#   harmonized_df,
#   "../MetaNetworksProject-Working/L0/2_harmonized_df_with_cooccur.rds"
# )
chunk_it(
  harmonized_df,
  "../MetaNetworksProject-Working/L0/2_harmonized_df_with_cooccur.rds"
)

# ============================================================================
# ROWS PER DATA SHEET VERSION
# How many rows each version of the data sheet contributed, and what the
# harmonization steps did to them. The versions are the ones each file was
# actually harmonized as, carried back from harmonize_datasheet(), so this
# summary cannot drift out of step with the harmonization itself.
# ============================================================================

#   n_files                files of this version that were harmonized
#   n_raw_rows             data rows in those CSVs as read (should match the
#                           nrows column of 1_files_with_schema.csv)
#   rows_added_by_reshape  net rows the v2 -> v3 source reshape added; 0 for
#                           v3 and newer, and negative where it removed more
#                           source-less rows than it split
#   n_cooccurrence_rows    co-occurrence records found before the final cleanup
#   n_final_rows           rows this version contributed to harmonized_df
#
# n_final_rows is lower than n_raw_rows + rows_added_by_reshape by the
# co-occurrence rows (when keep_cooccurrence is FALSE) plus the rows
# finalize_harmonized_schema() drops for having no taxa names or interaction.
version_summary <- row_counts |>
  group_by(version) |>
  summarise(
    n_files = n(),
    n_raw_rows = sum(n_raw_rows),
    rows_added_by_reshape = sum(rows_added_by_reshape),
    n_cooccurrence_rows = sum(n_cooccurrence_rows),
    n_final_rows = sum(n_final_rows)
  )

print(version_summary)

message(sprintf(
  "Source reshape (v2 -> v3) net change: %+d row(s).",
  sum(row_counts$rows_added_by_reshape)
))

message(sprintf(
  "Co-occurrence records: %d (keep_cooccurrence = %s, so they were %s).",
  sum(row_counts$n_cooccurrence_rows),
  keep_cooccurrence,
  if (keep_cooccurrence) "kept" else "dropped"
))

# write.csv(
#   version_summary,
#   "./R/L0/2_rows_per_version.csv",
#   row.names = FALSE
# )
