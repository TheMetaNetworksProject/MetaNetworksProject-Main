# TITLE:            1_schema_audit.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# DATA INPUT:       MetaNetworks data sheet CSVs
#                   1_schema_metadata.csv (frozen schema key; numbering is never reassigned)
# DATA OUTPUT:      1_schema_cols.csv (presence/absence matrix of columns by file)
#                   1_schema_metadata.csv (schema key; numbering frozen, metadata refreshed)
#                   1_files_with_schema.csv (per-file details, including the focal taxa name
#                   parsed from the file name and the data sheet version of the file's schema;
#                   flagged files are not listed)
#                   <taxa_flagged>/flagged_file_metadata.csv (appended or created if any files
#                   are flagged)
# DATE:             Created Fall 2026.
# OVERVIEW:         Audits the MetaNetworks CSVs against the frozen schema numbering in
#                   1_schema_metadata.csv. It never assigns new numbers. Any CSV whose column
#                   combination is not already in the key is moved to taxa_flagged and recorded
#                   in taxa_flagged/flagged_file_metadata.csv, and the audit carries on with the
#                   remaining files. Outputs are written for all files that fit a registered
#                   schema.
# REQUIRES:
# NOTES:            "Schemas" represent unique combinations of columns in the MetaNetworks CSVs.
#                   Sometimes these column combinations were the result of deliberate changes in
#                   the data sheet, and other times they were accidental misspellings or
#                   deletions. Which major "version" of the data sheet each schema belongs to is
#                   recorded in schema_versions in 1aux_schema_common.R, and applied in
#                   2_harmonize_datasheet_versions.R.
#                   Every column combination in the historical data has already been registered
#                   and crosswalked to a version. A file whose columns do not match any of them
#                   is an aberration and is flagged here for review, never registered
#                   automatically. If review decides the change was deliberate and should become
#                   a new version of the data sheet: run 1b_schema_register.R to number the
#                   schema, add it to schema_versions in 1aux_schema_common.R, and add the new
#                   version to version_sequence, version_upgraders and (if the schema needs
#                   column fixes) schema_registry in 2_harmonize_datasheet_versions.R.
#                   This code was created with assistance from an LLM. All outputs were
#                   human-reviewed and tested to verify.

source("./R/L0/1aux_schema_common.R")
source("./R/L0/1aux_flagged_files.R")

## TRUE  = write flagged_file_metadata.csv, move files to taxa_flagged, and
##         write the three output csvs
## FALSE = dry run: list the files that would be flagged, then stop. Nothing
##         is written or moved.
move_flagged <- TRUE

schema_map <- read_schema_map()

if (is.null(schema_map)) {
  stop(
    "No schema key found at '",
    schema_key_path,
    "'.\n",
    "Run 1b_schema_register.R once to create it before auditing.",
    call. = FALSE
  )
}

## ---- flag files whose schema is not registered ------------------------------
current_schemas <- unique(valid$schema)
unknown <- setdiff(current_schemas, names(schema_map))

if (length(unknown)) {
  is_unknown <- valid$schema %in% unknown
  bad_files <- valid$file[is_unknown]
  bad_schemas <- valid$schema[is_unknown]

  flagged_schema <- data.frame(
    source_file = basename(bad_files),
    row = NA_integer_,
    error = paste0(
      "File does not match any registered schema (columns: ",
      bad_schemas,
      "). If review decides this should be a recognized schema, run ",
      "1b_schema_register.R to number it, add it to schema_versions in ",
      "1aux_schema_common.R, and modify 2_harmonize_datasheet_versions.R to ",
      "upgrade the datasheet to the newest version, then move the file back ",
      "to taxa_to_check and re-run 1_schema_audit.R."
    ),
    stringsAsFactors = FALSE
  )

  flag_files(
    flagged_schema,
    source_dirs = taxa_source_dirs,
    flagged_dir = flagged_dir,
    move = move_flagged
  )

  if (!move_flagged) {
    # dry run: don't overwrite the output csvs with a partial file list
    stop("Dry run complete (move_flagged = FALSE).", call. = FALSE)
  }

  # moved files no longer exist in the scanned folders, so drop them here
  valid <- valid[!is_unknown, ]
  file_info <- file_info[!(file_info$schema %in% unknown), ]
} else {
  message("0 file(s) added to ", flagged_dir)
}

## ---- assign frozen names, refresh metadata, write ---------------------------
file_info$schema_name <- schema_map[file_info$schema] # NA schema stays NA
valid$schema_name <- schema_map[valid$schema]

# Stamp each file with the version of the data sheet its schema belongs to. A schema missing from
# schema_versions leaves this blank, and the harmonization script stops on it
# by name.
file_info$version <- schema_versions[file_info$schema_name]

schema_key <- build_schema_key(valid, schema_map) # numbering frozen; metadata refreshed
presence_df <- build_presence(schema_map)

write.csv(presence_df, presence_path, row.names = FALSE)
write.csv(schema_key, schema_key_path, row.names = FALSE)
write.csv(file_info, file_info_path, row.names = FALSE)

## ---- total rows across the audited files ------------------------------------
## Flagged files were dropped above, so this counts only the files that made it
## into 1_files_with_schema.csv. Files that could not be read have nrows = NA
## and are reported separately rather than counted as zero.
unreadable <- sum(is.na(file_info$nrows))
message(
  "Total data rows across ",
  sum(!is.na(file_info$nrows)),
  " audited file(s): ",
  format(sum(file_info$nrows, na.rm = TRUE), big.mark = ","),
  if (unreadable) {
    paste0(" (", unreadable, " unreadable file(s) not counted)")
  } else {
    ""
  }
)
