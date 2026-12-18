## =============================================================================
## 1aux_schema_common.R
## Shared setup for the schema-audit tooling. Sourced by:
##   - 1_schema_audit.R      (read-only: NEVER assigns schema numbers)
##   - 1b_schema_register.R   (the ONLY script that assigns/appends schema numbers)
## Nothing in here writes files; it just prepares data and defines helpers.
##
## NOTE: "Schemas" represent unique combinations of columns in the MetaNetworks
## CSVs. Sometimes these column combinations were the result of deliberate changes
## in the data sheet and other time, they were accidental misspellings or deletions.
## Which major "version" of the data sheet each schema belongs to is recorded in
## schema_versions below, and applied in 2_harmonize_datasheet_versions.R.
## NOTE: This code was created with assistance from an LLM. All outputs were
## human-reviewed and tested to verify outputs.
## =============================================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

## ---- config ----------------------------------------------------------------
root_dir <- "C:/Users/kelly/OneDrive - Michigan State University/Research/MetaNetworksProject/MetaNetworksProject-Working/L0/taxa_checked_raw"
in_review_dir <- "C:/Users/kelly/OneDrive - Michigan State University/Research/MetaNetworksProject/MetaNetworksProject-Working/L0/taxa_to_check/"

ignore_column_order <- TRUE

schema_sep <- " | " # separator used to serialise a column set into one string

## Output / state file paths.
## schema_key_path is read by BOTH scripts and is the frozen source of truth
## for schema numbering.
presence_path <- "./R/L0/1_schema_cols.csv"
schema_key_path <- "./R/L0/1_schema_metadata.csv"
file_info_path <- "./R/L0/1_files_with_schema.csv"

## ---- schema -> data sheet version ------------------------------------------
## Which major version of the data sheet each schema belongs to. Several schemas
## map to the same version because the historical CSVs picked up accidental
## column variations -- misspellings, deleted columns -- within a single version
## of the sheet; this is the crosswalk that was worked out by hand for those
## files. 1_schema_audit.R uses it to stamp a version onto every file in
## 1_files_with_schema.csv, and 2_harmonize_datasheet_versions.R harmonizes from
## that stamp rather than keeping a copy of this mapping.
##
## This grows only when a new version of the data sheet is deliberately
## released. An unrecognized combination of columns is flagged by the audit for
## review, never added here automatically.
schema_versions <- c(
  schema_1 = "v1",
  schema_2 = "v1",
  schema_5 = "v1",

  schema_4 = "v2",
  schema_6 = "v2",
  schema_8 = "v2",

  schema_3 = "v3",
  schema_9 = "v3",
  schema_10 = "v3",

  schema_7 = "v4",

  schema_11 = "v5"
)

## ---- discover CSVs ---------------------------------------------------------
spp_files <- list.files(
  root_dir,
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
rev_files <- list.files(
  in_review_dir,
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
csv_files <- c(spp_files, rev_files)

get_cols <- function(f) {
  x <- tryCatch(
    names(read.csv(f, nrows = 0, check.names = FALSE)),
    error = function(e) NA
  )
  if (length(x) == 1 && is.na(x)) {
    return(NA)
  }
  if (ignore_column_order) {
    x <- sort(x)
  }
  x
}

# Row count and content presence for one CSV, from a single read.
#
# Returns a list with two elements:
#   nrows       number of data rows, not counting the header. 0 for a
#               header-only file. NA if the file can't be read at all.
#   has_content TRUE if at least one row has at least one non-blank,
#               non-NA value in any column. FALSE covers both a header-only
#               file (zero data rows) and a file where every cell is NA, "",
#               or the literal string "NA" once trimmed. NA if the file
#               can't be read at all.
#
# An unreadable file is the same kind of corrupted/mis-saved file that
# get_cols() above already flags with a schema of NA (e.g. an Apple Numbers
# file saved with a .csv extension), so it is marked "unknown" here rather
# than silently treated as blank or as having zero rows. The harmonization
# script keeps NA rows rather than dropping them, so a file like that still
# fails loudly instead of disappearing.
#
# Reads the whole file (unlike get_cols()'s nrows = 0 schema-only read),
# since row count and content presence can only be checked against the
# actual data rows -- this means every file gets read twice across
# get_cols() and this function. Fine for an occasional audit run; worth
# merging into one read if this script's runtime over the full file set
# becomes a problem.
file_stats <- function(f) {
  d <- tryCatch(
    read.csv(f, colClasses = "character", check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(d)) {
    return(list(nrows = NA_integer_, has_content = NA))
  }
  if (nrow(d) == 0) {
    return(list(nrows = 0L, has_content = FALSE))
  }
  has_content <- any(vapply(
    d,
    function(col) {
      col <- trimws(col)
      any(!is.na(col) & col != "" & col != "NA")
    },
    logical(1)
  ))
  list(nrows = nrow(d), has_content = has_content)
}

## ---- git: latest commit date per file (both dirs, assumed one repo) --------
repo_root <- system2(
  "git",
  c("-C", shQuote(root_dir), "rev-parse", "--show-toplevel"),
  stdout = TRUE
)
repo_root <- normalizePath(repo_root[1], winslash = "/", mustWork = TRUE)

# repo-relative path for a directory (forward slashes, matching git's output)
to_rel <- function(d) {
  sub(
    paste0("^", repo_root, "/?"),
    "",
    normalizePath(d, winslash = "/", mustWork = FALSE)
  )
}
root_rel <- to_rel(root_dir)
review_rel <- to_rel(in_review_dir)

## ---- git: latest *content* commit date per file, following renames --------
# git log's default path filtering only matches the current path string, so
# after a folder rename it can't see history under the old name at all.
# --follow crosses renames, but only for one file at a time, and it still
# reports the rename commit itself as "latest" (a git mv genuinely does
# touch the file). So we also skip pure-rename commits (status R100 = same
# path content, 100% similar) and keep walking back until we hit a commit
# that actually changed content.

get_latest_content_commit <- function(f) {
  rel <- to_rel(f)
  out <- system2(
    "git",
    c(
      "-C",
      shQuote(repo_root),
      "log",
      "--follow",
      "-M",
      "--name-status",
      "--format=@@@%cI",
      "--",
      shQuote(rel)
    ),
    stdout = TRUE
  )

  current_date <- NA_character_
  for (line in out) {
    if (startsWith(line, "@@@")) {
      current_date <- sub("^@@@", "", line)
      next
    }
    if (!nzchar(line)) {
      next
    }
    status <- strsplit(line, "\t")[[1]][1]
    if (grepl("^R100$", status)) {
      next
    }
    return(current_date)
  }
  NA_character_
}

latest_commit_map <- setNames(
  vapply(csv_files, get_latest_content_commit, character(1)),
  vapply(csv_files, to_rel, character(1))
)

## ---- convert file names into list of focal taxa names -----------------------------
# Convert file names to scientific names.
#   file_names: character vector of file names or full paths
# Returns a character vector the same length as file_names.
filename_to_scientific_name <- function(file_names) {
  # Drop the folder path and the .csv extension, leaving just the name itself.
  stem <- tools::file_path_sans_ext(basename(file_names))

  # Split each name into its parts wherever there is an underscore or whitespace.
  # Runs of separators are treated as one, so stray extra spaces do not create empty parts.
  parts <- strsplit(trimws(stem), "[_[:space:]]+")

  vapply(
    parts,
    function(tokens) {
      # Remove any empty strings left by a leading separator.
      tokens <- tokens[nzchar(tokens)]

      # Remove trailing recorder initials, one at a time from the end, e.g. "..._VS_LM".
      # Stop at two parts so the genus and epithet are always kept.
      while (
        length(tokens) > 2 && grepl("^[A-Z]{2,4}$", tokens[length(tokens)])
      ) {
        tokens <- tokens[-length(tokens)]
      }

      # Standardise capitalisation: genus capitalised, epithet(s) lower case.
      tokens <- tolower(tokens)
      substr(tokens[1], 1, 1) <- toupper(substr(tokens[1], 1, 1))

      paste(tokens, collapse = " ")
    },
    character(1)
  )
}


## ---- per-file schema + row count + commit info -----------------------------
file_info <- do.call(
  rbind,
  lapply(seq_along(csv_files), function(i) {
    cols <- get_cols(csv_files[i])
    stats <- file_stats(csv_files[i]) # one read, gives nrows + has_content
    data.frame(
      file = csv_files[i],
      schema = if (all(is.na(cols))) NA else paste(cols, collapse = schema_sep),
      ncols = if (all(is.na(cols))) NA else length(cols),
      nrows = stats$nrows,
      focal_species_name = filename_to_scientific_name(csv_files[i]),
      has_content = stats$has_content,
      latest_commit = latest_commit_map[[to_rel(csv_files[i])]] %||%
        NA_character_,
      stringsAsFactors = FALSE
    )
  })
)

file_info$latest_commit <- lubridate::ymd_hms(
  file_info$latest_commit,
  tz = "UTC"
)

valid <- subset(file_info, !is.na(schema))

## ---- helpers shared by audit + register ------------------------------------

# Read the frozen key and return a named vector: schema string -> schema_name.
# Returns NULL if the key file does not exist yet (i.e. first-time bootstrap).
read_schema_map <- function() {
  if (!file.exists(schema_key_path)) {
    return(NULL)
  }
  key <- read.csv(
    schema_key_path,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (nrow(key) == 0) {
    return(NULL)
  }
  setNames(key$schema_name, key$schema)
}

# integer suffix of "schema_12" -> 12L (used to find the next free number)
schema_number <- function(nm) as.integer(sub("^schema_", "", nm))

# Build the schema key data.frame from `valid` and a frozen schema map.
# Numbering + schema strings come ENTIRELY from `schema_map`; the descriptive
# columns (file_count, commit range, example_file) are recomputed from the
# current data so the key stays current without ever renumbering.
build_schema_key <- function(valid, schema_map) {
  valid$schema_name <- schema_map[valid$schema]
  ordered_names <- unname(schema_map)[order(schema_number(unname(schema_map)))]

  key <- do.call(
    rbind,
    lapply(ordered_names, function(nm) {
      d <- valid[!is.na(valid$schema_name) & valid$schema_name == nm, ]
      dates <- d$latest_commit[!is.na(d$latest_commit)]
      schema_str <- names(schema_map)[schema_map == nm][1]
      data.frame(
        schema_name = nm,
        file_count = nrow(d),
        ncols = if (nrow(d)) {
          d$ncols[1]
        } else {
          length(strsplit(schema_str, schema_sep, fixed = TRUE)[[1]])
        },
        earliest_latest_commit = if (length(dates)) {
          min(dates)
        } else {
          as.POSIXct(NA)
        },
        latest_latest_commit = if (length(dates)) {
          max(dates)
        } else {
          as.POSIXct(NA)
        },
        example_file = if (nrow(d)) d$file[1] else NA_character_,
        schema = schema_str,
        stringsAsFactors = FALSE
      )
    })
  )
  row.names(key) <- NULL
  key
}

# Presence/absence matrix (rows = unique columns, cols = schemas) for the
# schemas in `schema_map`, ordered by schema number.
build_presence <- function(schema_map) {
  ord <- order(schema_number(unname(schema_map)))
  schema_levels <- names(schema_map)[ord]
  schema_names <- unname(schema_map)[ord]

  schema_cols <- lapply(schema_levels, function(s) {
    strsplit(s, schema_sep, fixed = TRUE)[[1]]
  })
  names(schema_cols) <- schema_names

  all_cols <- sort(unique(unlist(schema_cols)))

  presence <- vapply(
    schema_cols,
    function(cols) all_cols %in% cols,
    logical(length(all_cols))
  )
  if (is.null(dim(presence))) {
    # guard: single column or single schema
    presence <- matrix(
      presence,
      nrow = length(all_cols),
      dimnames = list(NULL, schema_names)
    )
  }
  data.frame(
    column = all_cols,
    presence,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}
