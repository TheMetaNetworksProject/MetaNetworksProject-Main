# TITLE:            3aux_clean_data_taxonomy_harmonize_names_to_gbif.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# DATA INPUT:       ./docs/master_metanetworks_gbif_crosswalk_full.csv (the
#                     crosswalk as it stood after the last run, if any)
#                   3aux_clean_data_taxonomy_gbif_manual_matches.csv (names a
#                     human has matched to GBIF by hand, if any)
#                   Paths are passed in by the caller; nothing is hard-coded.
# DATA OUTPUT:      ./docs/master_metanetworks_gbif_crosswalk.csv -- the
#                     published crosswalk: one row per name/group pair that
#                     resolved to a vetted GBIF taxon, with kingdom through
#                     subspecies and their GBIF keys. Rows still under review
#                     are left out.
#                   ./docs/master_metanetworks_gbif_crosswalk_full.csv -- the
#                     working crosswalk: every row, resolved or not, carrying
#                     every taxonomic rank GBIF can return. This is the file
#                     the next run reads back, so unresolved names are not
#                     re-queried while they wait for review.
#                   3aux_clean_data_taxonomy_gbif_manual_matches.csv -- names
#                     that GBIF could not match confidently, appended for a
#                     human to resolve.
# DATE:             initiated: summer 2026; last updated December 2026
# OVERVIEW:         Turns the taxon names typed into the MetaNetworks
#                   datasheets into accepted GBIF taxa.
#
#                   A "crosswalk" is a lookup table: one row per distinct
#                   (name, taxa_group) pair in the data, recording which GBIF
#                   taxon that pair resolves to. The pair is the key, not the
#                   name alone, because the same scientific name can belong to
#                   two different organisms under two different nomenclatural
#                   codes -- Prunella is both a bird and a plant.
#
#                   A name is matched once and then cached: later runs query
#                   GBIF only for pairs the crosswalk has never seen.
#
#                   Sections:
#                     0. taxa_group -> GBIF classification filter
#                     1. classify each name before querying
#                     2. ask GBIF to match a batch of names
#                     3. the crosswalk key
#                     4. build crosswalk rows and judge each match
#                     5. look up the accepted taxon behind a GBIF key
#                     6. apply matches a human made by hand
#                     7. fill in accepted taxonomy for automated rows
#                     8. read the crosswalk (the only accessors callers need)
#                     9. column order and the two output layouts
#                    10. update (or rebuild) the saved crosswalk
#
#                   Nothing here knows the MetaNetworks data frame schema --
#                   that lives in 3aux_clean_data_taxonomy.R. Everything here
#                   takes either a vector of names plus a matching vector of
#                   taxa_groups, or a crosswalk data frame.
# REQUIRES:         rgbif, dplyr, stringr (all namespace-qualified; this file
#                   attaches no packages). Sections 5, 7 and 10 call GBIF over
#                   the network, so a GBIF outage stops the pipeline.
# NOTE:             Original version of this code was manually created, but was refactored and
#                   comments were added using AI. All code was human-reviewed after refactoring.

# ---- 0. taxa_group -> GBIF classification filter ----------------------------
# Searching a name inside its own branch of the tree stops a bird from matching
# a plant of the same name. One row per taxa_group we know how to constrain;
# any other value (fish, invertebrate, bacteria, ...) is searched against the
# whole GBIF backbone.

taxa_group_filters <- function() {
  data.frame(
    taxa_group = c(
      "bird",
      "mammal",
      "amphibian",
      "reptile",
      "mollusk",
      "arthropod",
      "plant",
      "fungus"
    ),
    rank_field = c(
      "class",
      "class",
      "class",
      "class",
      "phylum",
      "phylum",
      "kingdom",
      "kingdom"
    ),
    taxon = c(
      "Aves",
      "Mammalia",
      "Amphibia",
      "Reptilia",
      "Mollusca",
      "Arthropoda",
      "Plantae",
      "Fungi"
    ),
    stringsAsFactors = FALSE
  )
}

# Which rank this group's search is pinned at, or NA for an unlisted group.
taxa_group_to_gbif_rank_field <- function(taxa_group) {
  lookup <- taxa_group_filters()
  lookup$rank_field[match(taxa_group, lookup$taxa_group)]
}

# The kingdom/phylum/class columns rgbif expects alongside each name: the
# group's taxon in its own rank's column, NA in the other two.
taxa_group_to_gbif_filter <- function(taxa_group) {
  lookup <- taxa_group_filters()
  i <- match(taxa_group, lookup$taxa_group)
  taxon <- lookup$taxon[i]
  field <- lookup$rank_field[i]

  data.frame(
    kingdom = ifelse(field == "kingdom", taxon, NA_character_),
    phylum = ifelse(field == "phylum", taxon, NA_character_),
    class = ifelse(field == "class", taxon, NA_character_),
    stringsAsFactors = FALSE
  )
}

# ---- 1. Classify each name before querying ----------------------------------
# Sorts every name into one of three kinds and works out what to actually send
# to GBIF:
#   excluded              "cf."/"aff." (a tentative identification) or a
#                         morphospecies code like "Hypogastrura sp. 2" -- no
#                         real GBIF taxon exists, so these are never queried
#   higher_rank_expected  a bare genus or family, or a name qualified with
#                         "sp."/"spp."/"unid."/"indet." -- should land at genus
#                         rank or coarser, never at species. The qualifier is
#                         stripped before querying.
#   full_name             everything else, sent to GBIF as written

taxa_classify_name_string <- function(raw_name) {
  clean_name <- stringr::str_squish(raw_name)
  word_count <- stringr::str_count(clean_name, "\\S+")

  is_excluded <- stringr::str_detect(
    clean_name,
    "\\bcf\\.?\\b|\\baff\\.?\\b|\\bsp{1,2}\\.\\s*[0-9A-Za-z]+$"
  )

  # the qualifier may lead or trail: "unid. Vireonidae" and "Vireonidae unid."
  qualifier <- "(sp{1,2}|unid|indet)"
  qualifier_pattern <- stringr::str_c(
    "^",
    qualifier,
    "\\.?(\\s|$)",
    "|",
    "(^|\\s)",
    qualifier,
    "\\.?$"
  )

  is_higher_rank <- !is_excluded &
    (word_count == 1 |
      stringr::str_detect(clean_name, qualifier_pattern))

  name_category <- dplyr::case_when(
    is_excluded ~ "excluded",
    is_higher_rank ~ "higher_rank_expected",
    TRUE ~ "full_name"
  )

  strip_pattern <- stringr::str_c(
    "^",
    qualifier,
    "\\.?\\s*",
    "|",
    "\\s*",
    qualifier,
    "\\.?$"
  )
  query_name <- dplyr::if_else(
    name_category == "higher_rank_expected",
    stringr::str_squish(stringr::str_remove(clean_name, strip_pattern)),
    clean_name
  )
  query_name <- dplyr::if_else(
    name_category == "excluded",
    NA_character_,
    query_name
  )

  data.frame(
    raw_name = raw_name,
    clean_name = clean_name,
    query_name = query_name,
    name_category = name_category,
    stringsAsFactors = FALSE
  )
}

# ---- 2. Ask GBIF to match a batch of names ----------------------------------
# One request for the whole batch, each name optionally pinned to its group's
# branch of the tree.

taxa_match_gbif <- function(query_names, taxa_group = NULL, verbose = FALSE) {
  name_data <- data.frame(
    scientificName = query_names,
    stringsAsFactors = FALSE
  )

  if (!is.null(taxa_group)) {
    name_data <- cbind(name_data, taxa_group_to_gbif_filter(taxa_group))
  }

  rgbif::name_backbone_checklist(name_data = name_data, verbose = verbose)
}

# ---- 3. The crosswalk key ---------------------------------------------------
# One crosswalk row per distinct (raw_name, taxa_group) pair, so a scientific
# name used in two groups is matched separately in each and can resolve to a
# different GBIF taxon. A missing taxa_group is a key in its own right and is
# searched without a filter.

# Lets match() compare both columns at once. "\r" cannot occur in a taxon name
# or a group label, so it is safe as a separator.
taxa_pair_key <- function(raw_name, taxa_group) {
  paste(raw_name, ifelse(is.na(taxa_group), "", taxa_group), sep = "\r")
}

# How many groups each name appears under, counted over every pair in the data
# rather than only the ones being queried this run. A count above 1 means
# either a genuine homonym or a mis-entered group; which one it is shows up in
# whether both pairs resolve.
# Returned as text, like every other crosswalk column, so that binding saved
# rows to new ones never hits a type clash.
taxa_group_counts <- function(taxa) {
  taxa |>
    dplyr::filter(!is.na(raw_name)) |>
    dplyr::distinct(raw_name, taxa_group) |>
    dplyr::count(raw_name, name = "n_distinct_groups") |>
    dplyr::mutate(n_distinct_groups = as.character(n_distinct_groups)) |>
    as.data.frame()
}

# ---- 4. Build crosswalk rows and judge each match ---------------------------
# Deduplicates to pairs, classifies each name, sends the queryable ones to
# GBIF, and records how much to trust each result in `match_status`. Statuses
# listed in taxa_resolved_statuses() (section 8) are accepted outright;
# everything else goes to a human via the manual-matches CSV.

taxa_build_gbif_crosswalk <- function(names_vector, taxa_group_vector) {
  stopifnot(length(names_vector) == length(taxa_group_vector))

  pairs <- data.frame(
    raw_name = names_vector,
    taxa_group = taxa_group_vector,
    stringsAsFactors = FALSE
  ) |>
    dplyr::filter(!is.na(raw_name)) |>
    dplyr::distinct() |>
    as.data.frame()

  classified <- cbind(
    taxa_classify_name_string(pairs$raw_name),
    pairs[, "taxa_group", drop = FALSE]
  )

  queryable <- classified[classified$name_category != "excluded", ]
  excluded <- classified[classified$name_category == "excluded", ]

  excluded <- excluded |>
    dplyr::mutate(
      final_usageKey = NA_character_,
      match_status = "excluded_manual_review"
    )

  # rgbif cannot take an empty query
  if (nrow(queryable) == 0) {
    return(excluded)
  }

  match_results <- taxa_match_gbif(
    query_names = queryable$query_name,
    taxa_group = queryable$taxa_group
  )

  # rgbif omits a column that is empty for the whole batch; put it back as NA
  # so the mutate() below always finds it
  expected_cols <- c(
    "usageKey",
    "acceptedUsageKey",
    "status",
    "rank",
    "canonicalName",
    "matchType",
    "confidence"
  )
  for (col in setdiff(expected_cols, names(match_results))) {
    match_results[[col]] <- NA
  }

  cbind(queryable, match_results) |>
    dplyr::mutate(
      is_synonym = stringr::str_detect(status, "SYNONYM"),
      # for a synonym the accepted taxon is a different record
      final_usageKey = as.character(dplyr::if_else(
        is_synonym & !is.na(acceptedUsageKey),
        acceptedUsageKey,
        usageKey
      )),
      coarsest_rank = taxa_group_to_gbif_rank_field(taxa_group),
      # NOTE: any status added here must also be classified in
      # taxa_resolved_statuses() (section 8)
      match_status = dplyr::case_when(
        is.na(usageKey) ~ "needs_manual_id",
        # GBIF got no further than the filter we gave it, which tells us
        # nothing taxa_group had not already said
        name_category == "higher_rank_expected" &
          !is.na(coarsest_rank) &
          !is.na(rank) &
          tolower(rank) == coarsest_rank ~ "needs_review_coarsest_group_only",
        matchType %in% c("EXACT", "VARIANT") ~ "matched",
        matchType == "FUZZY" &
          confidence > 90 ~ "matched_fuzzy_high_confidence",
        matchType == "FUZZY" ~ "needs_review_fuzzy",
        # a bare genus or "sp." SHOULD land above species rank
        matchType == "HIGHERRANK" &
          name_category == "higher_rank_expected" ~ "matched",
        matchType == "HIGHERRANK" ~ "needs_review_rank_mismatch",
        TRUE ~ "needs_review_other"
      )
    ) |>
    dplyr::bind_rows(excluded)
}

# ---- 5. Look up the accepted taxon behind a GBIF key ------------------------
# Matching a name returns whatever record GBIF matched, which for a synonym is
# the synonym itself. These functions fetch the ACCEPTED record and its full
# classification.
#
# GBIF v2 usage keys are alphanumeric, so lookups go through
# name_backbone_checklist() with a usageKey column; rgbif::name_usage() speaks
# only the old numeric v1 keys and fails on these.
#
# rgbif returns a record's classification as one column per rank, named by the
# lowercased rank, each paired with a "<rank>Key" column. That pairing is how
# rank columns are told apart from everything else:
taxa_gbif_rank_cols <- function(col_names) {
  col_names[paste0(col_names, "Key") %in% col_names]
}

# Returns one row per key passed in:
#   usageKey           the key you asked about (join on this)
#   accepted_usageKey  the accepted taxon's key, NA if GBIF did not know the key
#   canonicalName, rank, and the accepted taxon's rank + <rank>Key columns
taxa_lookup_gbif_usage <- function(usage_keys) {
  usage_keys <- unique(as.character(
    usage_keys[!is.na(usage_keys) & usage_keys != ""]
  ))
  out <- data.frame(usageKey = usage_keys, stringsAsFactors = FALSE)
  if (length(usage_keys) == 0) {
    out$accepted_usageKey <- character(0)
    out$canonicalName <- character(0)
    out$rank <- character(0)
    return(out)
  }

  fetch_by_key <- function(keys) {
    # scientificName is an all-NA dummy: given a one-column data frame rgbif
    # assumes that column is scientificName and renames it. NA values are
    # dropped from the query, so only usageKey is actually sent.
    res <- rgbif::name_backbone_checklist(
      name_data = data.frame(
        scientificName = NA_character_,
        usageKey = keys,
        stringsAsFactors = FALSE
      )
    )
    res <- dplyr::mutate(res, dplyr::across(dplyr::everything(), as.character))
    for (col in c("usageKey", "acceptedUsageKey")) {
      if (!col %in% names(res)) {
        res[[col]] <- NA_character_
      }
    }
    # a key GBIF does not recognise comes back with no usageKey
    res[!is.na(res$usageKey), ]
  }

  first <- fetch_by_key(usage_keys)
  m <- match(usage_keys, first$usageKey)
  out$accepted_usageKey <- dplyr::coalesce(
    first$acceptedUsageKey[m],
    first$usageKey[m]
  )

  # a synonym's own record carries the synonym's name, so fetch the accepted
  # record itself in a second batch
  synonym_targets <- unique(stats::na.omit(first$acceptedUsageKey))
  records <- first[is.na(first$acceptedUsageKey), ]
  if (length(synonym_targets) > 0) {
    records <- dplyr::bind_rows(records, fetch_by_key(synonym_targets))
  }
  records <- records[!duplicated(records$usageKey), ]

  rank_cols <- taxa_gbif_rank_cols(names(records))
  keep <- intersect(
    c("usageKey", "canonicalName", "rank", rank_cols, paste0(rank_cols, "Key")),
    names(records)
  )
  records <- records[, keep, drop = FALSE]
  names(records)[names(records) == "usageKey"] <- "accepted_usageKey"

  dplyr::left_join(out, records, by = "accepted_usageKey")
}

# Writes the accepted taxonomy from `accepted` onto crosswalk rows `rows`,
# matching them up by `lookup_keys` (one key per row). Every rank column is
# cleared first, so nothing from the previously matched name survives -- a
# synonym's leftover subspecies, say. Sets final_usageKey, final_rank and
# final_canonicalName; a key GBIF did not know leaves final_rank NA.
taxa_overwrite_taxonomy <- function(
  gbif_crosswalk,
  rows,
  lookup_keys,
  accepted
) {
  if (length(rows) == 0) {
    return(gbif_crosswalk)
  }
  m <- match(lookup_keys, accepted$usageKey)

  old_rank_cols <- taxa_gbif_rank_cols(names(gbif_crosswalk))
  for (col in c(old_rank_cols, paste0(old_rank_cols, "Key"))) {
    gbif_crosswalk[[col]][rows] <- NA_character_
  }

  new_rank_cols <- taxa_gbif_rank_cols(names(accepted))
  for (col in c(new_rank_cols, paste0(new_rank_cols, "Key"))) {
    if (!col %in% names(gbif_crosswalk)) {
      gbif_crosswalk[[col]] <- NA_character_
    }
    gbif_crosswalk[[col]][rows] <- accepted[[col]][m]
  }

  gbif_crosswalk$final_usageKey[rows] <- dplyr::coalesce(
    accepted$accepted_usageKey[m],
    gbif_crosswalk$final_usageKey[rows]
  )
  gbif_crosswalk$final_rank[rows] <- accepted$rank[m]
  gbif_crosswalk$final_canonicalName[rows] <- accepted$canonicalName[m]
  gbif_crosswalk
}

# ---- 6. Apply matches a human made by hand ----------------------------------
# Anything GBIF could not resolve confidently is written to a CSV for review.
# Someone fills in a GBIF usageKey (or "NO_MATCH" to record that they looked
# and there isn't one), and the next run picks it up. The CSV is append-only,
# so a filled-in row is never overwritten by the pipeline.

# Which source files each name/group pair occurs in, so a reviewer can find the
# datasheet to fix. `taxa` is the input to taxa_update_gbif_crosswalk().
taxa_review_context <- function(taxa) {
  join_distinct <- function(x) {
    x <- sort(unique(x[!is.na(x) & x != ""]))
    if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
  }

  if (!"source_file" %in% names(taxa)) {
    taxa$source_file <- NA_character_
  }

  taxa |>
    dplyr::filter(!is.na(raw_name)) |>
    dplyr::group_by(raw_name, taxa_group) |>
    dplyr::summarise(
      source_files = join_distinct(source_file),
      .groups = "drop"
    ) |>
    as.data.frame()
}

#' Append newly flagged pairs to the manual-matches CSV
#'
#' A pair already in the CSV is left exactly as it is, so to re-flag one (to
#' pick up a column added later, say) delete its row by hand.
#' @param gbif_crosswalk crosswalk to take flagged rows from
#' @param path manual-matches CSV
#' @param taxa the (raw_name, taxa_group[, source_file]) input; fills
#'   source_files. NULL leaves it NA.
taxa_export_gbif_review_template <- function(
  gbif_crosswalk,
  path,
  taxa = NULL
) {
  flagged <- gbif_crosswalk |>
    dplyr::filter(!match_status %in% taxa_resolved_statuses()) |>
    dplyr::distinct(
      raw_name,
      taxa_group,
      n_distinct_groups,
      clean_name,
      name_category,
      match_status
    )

  context <- if (is.null(taxa)) {
    data.frame(
      raw_name = character(0),
      taxa_group = character(0),
      source_files = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    taxa_review_context(taxa)
  }
  flagged <- dplyr::left_join(
    flagged,
    context,
    by = c("raw_name", "taxa_group")
  )

  existing <- if (file.exists(path)) {
    utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  } else {
    data.frame(
      raw_name = character(0),
      taxa_group = character(0),
      n_distinct_groups = character(0),
      clean_name = character(0),
      name_category = character(0),
      source_files = character(0),
      match_status = character(0),
      manual_gbif_usageKey = character(0),
      manual_gbif_canonicalName = character(0),
      notes = character(0),
      date_added = character(0),
      stringsAsFactors = FALSE
    )
  }
  if (!"taxa_group" %in% names(existing)) {
    existing$taxa_group <- NA_character_
  }

  new_rows <- dplyr::anti_join(
    flagged,
    existing,
    by = c("raw_name", "taxa_group")
  )
  if (nrow(new_rows) == 0) {
    message("taxa_export_gbif_review_template(): no new names to flag.")
    return(invisible(existing))
  }

  new_rows$manual_gbif_usageKey <- NA_character_
  new_rows$manual_gbif_canonicalName <- NA_character_
  new_rows$notes <- NA_character_
  new_rows$date_added <- as.character(Sys.Date())

  updated <- dplyr::bind_rows(existing, new_rows)
  utils::write.csv(updated, path, row.names = FALSE, na = "")
  message(
    "taxa_export_gbif_review_template(): added ",
    nrow(new_rows),
    " name(s) to ",
    path,
    " -- fill in manual_gbif_usageKey (or \"NO_MATCH\") by hand."
  )
  invisible(updated)
}

#' Overwrite matched rows with the usageKeys a human entered
#'
#' A correction row naming a taxa_group applies to that pair only; one whose
#' taxa_group is blank or absent applies to every row with that raw_name, so
#' corrections written before the crosswalk was keyed on pairs still work. For
#' a name used by two different organisms, fill in the taxa_group -- otherwise
#' both of them get the same key.
taxa_apply_gbif_manual_matches <- function(gbif_crosswalk, path) {
  if (!file.exists(path)) {
    message(
      "taxa_apply_gbif_manual_matches(): ",
      path,
      " does not exist yet -- nothing applied."
    )
    return(gbif_crosswalk)
  }

  corrections <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    colClasses = "character"
  ) |>
    dplyr::filter(!is.na(manual_gbif_usageKey) & manual_gbif_usageKey != "")
  if (nrow(corrections) == 0) {
    return(gbif_crosswalk)
  }

  if (!"taxa_group" %in% names(corrections)) {
    corrections$taxa_group <- NA_character_
  }
  corrections$taxa_group[
    !is.na(corrections$taxa_group) & corrections$taxa_group == ""
  ] <- NA_character_

  # which crosswalk rows each correction covers
  crosswalk_keys <- taxa_pair_key(
    gbif_crosswalk$raw_name,
    gbif_crosswalk$taxa_group
  )
  targets <- do.call(
    rbind,
    lapply(seq_len(nrow(corrections)), function(i) {
      hit <- if (is.na(corrections$taxa_group[i])) {
        which(gbif_crosswalk$raw_name == corrections$raw_name[i])
      } else {
        which(
          crosswalk_keys ==
            taxa_pair_key(
              corrections$raw_name[i],
              corrections$taxa_group[i]
            )
        )
      }
      if (length(hit) == 0) {
        return(NULL)
      }
      data.frame(
        row = hit,
        manual_gbif_usageKey = corrections$manual_gbif_usageKey[i],
        stringsAsFactors = FALSE
      )
    })
  )
  if (is.null(targets) || nrow(targets) == 0) {
    return(gbif_crosswalk)
  }
  # where a blank-group and a group-specific row both cover a pair, the
  # group-specific one wins
  targets <- targets[!duplicated(targets$row, fromLast = TRUE), ]

  for (col in c("final_rank", "final_canonicalName")) {
    if (!col %in% names(gbif_crosswalk)) {
      gbif_crosswalk[[col]] <- NA_character_
    }
  }

  is_no_match <- targets$manual_gbif_usageKey == "NO_MATCH"
  gbif_crosswalk$match_status[targets$row[is_no_match]] <- "confirmed_no_match"

  # rebuild the accepted taxonomy from the hand-entered key. usageKey, rank and
  # canonicalName still describe GBIF's own match and are left alone.
  manual_rows <- targets$row[!is_no_match]
  manual_keys <- targets$manual_gbif_usageKey[!is_no_match]
  if (length(manual_rows) > 0) {
    gbif_crosswalk$final_usageKey[manual_rows] <- manual_keys
    gbif_crosswalk <- taxa_overwrite_taxonomy(
      gbif_crosswalk,
      rows = manual_rows,
      lookup_keys = manual_keys,
      accepted = taxa_lookup_gbif_usage(manual_keys)
    )

    # a key GBIF does not recognise gets its own status, so it surfaces as an
    # error downstream instead of passing as a good manual match
    found <- !is.na(gbif_crosswalk$final_rank[manual_rows])
    gbif_crosswalk$match_status[manual_rows] <- ifelse(
      found,
      "manual",
      "manual_key_not_found"
    )
    if (any(!found)) {
      warning(
        "taxa_apply_gbif_manual_matches(): ",
        sum(!found),
        " manual usageKey(s) not found in GBIF: ",
        paste(unique(manual_keys[!found]), collapse = ", ")
      )
    }
  }

  gbif_crosswalk
}

# ---- 7. Fill in accepted taxonomy for automated rows ------------------------
# Rows corrected by hand were handled in section 6. For the rest:
#   synonym          fetch the accepted record and rebuild every rank column
#   accepted match   GBIF's response already describes the accepted taxon, so
#                    copy rank and canonicalName across without a GBIF call
# Only rows with no final_rank yet are touched, so after the first run just the
# new names cost network time. A failed lookup leaves final_rank NA and is
# retried next run.

taxa_resolve_accepted_taxonomy <- function(gbif_crosswalk) {
  needed <- c(
    "canonicalName",
    "rank",
    "is_synonym",
    "final_rank",
    "final_canonicalName"
  )
  for (col in needed) {
    if (!col %in% names(gbif_crosswalk)) {
      gbif_crosswalk[[col]] <- NA_character_
    }
  }

  handled_by_manual <- gbif_crosswalk$match_status %in%
    c("manual", "manual_key_not_found", "confirmed_no_match")
  is_synonym <- gbif_crosswalk$is_synonym %in% "TRUE"
  to_fill <- !handled_by_manual &
    !is.na(gbif_crosswalk$final_usageKey) &
    is.na(gbif_crosswalk$final_rank)

  rows <- which(to_fill & !is_synonym)
  gbif_crosswalk$final_rank[rows] <- gbif_crosswalk$rank[rows]
  gbif_crosswalk$final_canonicalName[rows] <- gbif_crosswalk$canonicalName[rows]

  rows <- which(to_fill & is_synonym)
  if (length(rows) > 0) {
    message(
      "taxa_resolve_accepted_taxonomy(): fetching accepted taxonomy for ",
      length(rows),
      " synonym(s)."
    )
    keys <- gbif_crosswalk$final_usageKey[rows]
    gbif_crosswalk <- taxa_overwrite_taxonomy(
      gbif_crosswalk,
      rows = rows,
      lookup_keys = keys,
      accepted = taxa_lookup_gbif_usage(keys)
    )

    n_failed <- sum(is.na(gbif_crosswalk$final_rank[rows]))
    if (n_failed > 0) {
      warning(
        "taxa_resolve_accepted_taxonomy(): ",
        n_failed,
        " accepted-taxonomy lookup(s) failed -- left NA for those rows ",
        "(retried on the next run)."
      )
    }
  }

  gbif_crosswalk
}

# ---- 8. Read the crosswalk --------------------------------------------------
# Callers use these and nothing else, so no other script has to know a column
# name or a match_status value.

# THE single definition of which statuses are trusted.
taxa_resolved_statuses <- function() {
  c("matched", "matched_fuzzy_high_confidence", "manual")
}

# Resolved = a trusted status, an accepted taxon actually looked up, and a
# name for it at its own rank. A trusted status whose lookup failed, or which
# came back with no name at that rank, is not resolved. Only valid on a
# crosswalk that has been through taxa_resolve_accepted_taxonomy().
taxa_is_resolved <- function(gbif_crosswalk) {
  gbif_crosswalk$match_status %in%
    taxa_resolved_statuses() &
    !is.na(gbif_crosswalk$final_usageKey) &
    !is.na(gbif_crosswalk$final_rank) &
    !is.na(taxa_accepted_name(gbif_crosswalk))
}

# match_status, except that a trusted status whose lookup failed says so --
# that is a transient GBIF failure, not a problem with the name.
taxa_match_status_label <- function(gbif_crosswalk) {
  label <- gbif_crosswalk$match_status
  lookup_failed <- gbif_crosswalk$match_status %in%
    taxa_resolved_statuses() &
    is.na(gbif_crosswalk$final_rank)
  label[lookup_failed] <- "accepted taxonomy lookup failed, retried next run"
  label
}

# The accepted name for each row: the value of the rank column that final_rank
# names, so a final_rank of SUBSPECIES reads the `subspecies` column. NA where
# GBIF gave no name at that rank -- deliberately not filled in from anywhere
# else, so a gap in GBIF's classification stays visible.
taxa_accepted_name <- function(gbif_crosswalk) {
  rank_col <- tolower(gbif_crosswalk$final_rank)

  name <- vapply(
    seq_len(nrow(gbif_crosswalk)),
    function(i) {
      if (!is.na(rank_col[i]) && rank_col[i] %in% names(gbif_crosswalk)) {
        as.character(gbif_crosswalk[[rank_col[i]]][i])
      } else {
        NA_character_
      }
    },
    character(1)
  )

  # a blank column read back from CSV is "", not NA
  name[!is.na(name) & name == ""] <- NA_character_
  name
}

# Look up (name, group) pairs. Returns one row per input pair, in input order:
#   raw_name, taxa_group, resolved, match_status, gbif_name, gbif_rank,
#   gbif_usageKey
# A pair the crosswalk does not hold, including any with a missing name, comes
# back resolved = FALSE and "not in crosswalk".
taxa_crosswalk_lookup <- function(gbif_crosswalk, taxon_names, taxa_groups) {
  stopifnot(length(taxon_names) == length(taxa_groups))

  idx <- match(
    taxa_pair_key(taxon_names, taxa_groups),
    taxa_pair_key(gbif_crosswalk$raw_name, gbif_crosswalk$taxa_group)
  )
  idx[is.na(taxon_names)] <- NA_integer_

  resolved <- taxa_is_resolved(gbif_crosswalk)[idx]
  resolved[is.na(resolved)] <- FALSE

  status <- taxa_match_status_label(gbif_crosswalk)[idx]
  status[is.na(status)] <- "not in crosswalk"

  data.frame(
    raw_name = taxon_names,
    taxa_group = taxa_groups,
    resolved = resolved,
    match_status = status,
    gbif_name = dplyr::if_else(
      resolved,
      taxa_accepted_name(gbif_crosswalk)[idx],
      NA_character_
    ),
    gbif_rank = dplyr::if_else(
      resolved,
      gbif_crosswalk$final_rank[idx],
      NA_character_
    ),
    gbif_usageKey = dplyr::if_else(
      resolved,
      gbif_crosswalk$final_usageKey[idx],
      NA_character_
    ),
    stringsAsFactors = FALSE
  )
}

# ---- 9. Column order and the two output layouts -----------------------------

# The non-hierarchy columns, in the order they are written: the key, how the
# name was parsed, what GBIF matched, then the accepted taxon. Any column not
# listed here is dropped on write.
taxa_nontaxon_col_order <- function() {
  c(
    # the key
    "raw_name",
    "taxa_group",
    # how the name was parsed, and the filter its group gave it
    "clean_name",
    "query_name",
    "name_category",
    "n_distinct_groups",
    "coarsest_rank",
    # what GBIF matched, and how far to trust it
    "usageKey",
    "canonicalName",
    "rank",
    "status",
    "is_synonym",
    "matchType",
    "confidence",
    "note",
    "acceptedUsageKey",
    "acceptedScientificName",
    # the verdict and the accepted taxon
    "match_status",
    "final_usageKey",
    "final_rank",
    "final_canonicalName"
  )
}

# Every rank GBIF can return, broadest to most specific. This vector fixes both
# the order of the hierarchy columns and how wide the full crosswalk is, so the
# file's shape never drifts: a rank missing from this list stops the write with
# an error naming it. rgbif lowercases GBIF's rank name for the column and
# appends "Key" for the paired key, and distinguishes the two homonymous ranks
# as section_botany / section_zoology and series_botany / series_zoology.
taxa_rank_order <- function() {
  c(
    # a classification node GBIF returns with no rank of its own
    "unranked",
    # domain and realm
    "superdomain",
    "domain",
    "subdomain",
    "infradomain",
    "empire",
    "realm",
    "subrealm",
    # kingdom
    "superkingdom",
    "kingdom",
    "subkingdom",
    "infrakingdom",
    "parvkingdom",
    # phylum
    "superphylum",
    "phylum",
    "subphylum",
    "infraphylum",
    "parvphylum",
    "microphylum",
    # class
    "gigaclass",
    "megaclass",
    "superclass",
    "class",
    "subclass",
    "infraclass",
    "subterclass",
    "parvclass",
    # division (botanical alternative to phylum)
    "superdivision",
    "division",
    "subdivision",
    "infradivision",
    # legion
    "superlegion",
    "legion",
    "sublegion",
    "infralegion",
    # cohort
    "supercohort",
    "cohort",
    "subcohort",
    "infracohort",
    # order
    "gigaorder",
    "magnorder",
    "grandorder",
    "mirorder",
    "superorder",
    "order",
    "hypoorder",
    "minorder",
    "suborder",
    "series_zoology",
    "section_zoology",
    "infraorder",
    "parvorder",
    "nanorder",
    # family
    "gigafamily",
    "megafamily",
    "grandfamily",
    "hyperfamily",
    "superfamily",
    "epifamily",
    "family",
    "subfamily",
    "infrafamily",
    # tribe
    "supertribe",
    "tribe",
    "subtribe",
    "infratribe",
    # genus
    "supergenus",
    "genus",
    "subgenus",
    "infragenus",
    # section and series (botanical, below genus)
    "section_botany",
    "subsection_botany",
    "series_botany",
    "subseries_botany",
    # species
    "species_aggregate",
    "species",
    # below species
    "infraspecific_name",
    "grex",
    "subspecies",
    "cultivar_group",
    "convariety",
    "infrasubspecific_name",
    "proles",
    "natio",
    "aberration",
    "morph",
    "variety",
    "subvariety",
    "form",
    "subform"
  )
}

# The ranks the published crosswalk keeps.
taxa_linnaean_ranks <- function() {
  c(
    "kingdom",
    "phylum",
    "class",
    "order",
    "family",
    "genus",
    "species",
    "subspecies"
  )
}

# Each rank followed by its key: kingdom, kingdomKey, phylum, phylumKey, ...
taxa_rank_cols_in_order <- function(ranks) {
  as.vector(rbind(ranks, paste0(ranks, "Key")))
}

# The full layout: non-hierarchy columns, then every rank with its key. Columns
# that do not exist yet are created empty; a rank GBIF returned that
# taxa_rank_order() does not list is an error rather than a silent new column.
taxa_arrange_crosswalk <- function(gbif_crosswalk) {
  ranks <- taxa_rank_order()

  unknown <- setdiff(taxa_gbif_rank_cols(names(gbif_crosswalk)), ranks)
  if (length(unknown) > 0) {
    stop(
      "taxa_arrange_crosswalk(): GBIF returned rank column(s) that ",
      "taxa_rank_order() does not list: ",
      paste(sort(unknown), collapse = ", "),
      ". Add them to taxa_rank_order() in their correct position.",
      call. = FALSE
    )
  }

  wanted <- c(taxa_nontaxon_col_order(), taxa_rank_cols_in_order(ranks))
  for (col in setdiff(wanted, names(gbif_crosswalk))) {
    gbif_crosswalk[[col]] <- NA_character_
  }

  gbif_crosswalk[, wanted, drop = FALSE]
}

# The published layout: the same rows, kingdom to subspecies only.
taxa_linnaean_crosswalk <- function(gbif_crosswalk) {
  wanted <- c(
    taxa_nontaxon_col_order(),
    taxa_rank_cols_in_order(taxa_linnaean_ranks())
  )
  gbif_crosswalk[, intersect(wanted, names(gbif_crosswalk)), drop = FALSE]
}

# ---- 10. Update (or rebuild) the saved crosswalk ----------------------------

#' Match a set of taxon names to GBIF and save the crosswalk
#'
#' Takes the (raw_name, taxa_group) pairs in the data, queries GBIF for any
#' pair the saved crosswalk has not seen, lets hand-entered corrections
#' override what GBIF said, resolves each row to an accepted taxon, and writes
#' both output files.
#'
#'   new_crosswalk = FALSE (default): query only pairs that are new, and append
#'     them. With no saved file, everything is queried.
#'   new_crosswalk = TRUE: ignore the saved crosswalk and re-query every pair.
#'
#' Corrections are applied either way, so usageKeys filled in by hand since the
#' last run are picked up without re-querying anything. The manual-matches CSV
#' is never reset.
#'
#' Pairs are matched on exact strings, so correcting a mis-entered taxa_group
#' creates a new pair and leaves the old one behind until the crosswalk is
#' rebuilt. Every column is stored as text, since GBIF keys are alphanumeric.
#' @param taxa data frame with raw_name and taxa_group columns, optionally
#'   source_file. Rows with no raw_name are dropped and the rest deduplicated
#'   here. source_file only fills the review CSV's source_files column; it
#'   never reaches the crosswalk.
#' @param crosswalk_path where to write the published crosswalk: kingdom to
#'   subspecies, and only rows with a vetted accepted taxon.
#' @param manual_matches_path the review CSV, created if it does not exist.
#' @param crosswalk_full_path where to write the working crosswalk: every rank
#'   and every row, including those still under review. This is the file read
#'   back on the next run. Defaults to crosswalk_path with "_full" before the
#'   extension.
#' @param new_crosswalk TRUE = re-query every pair against GBIF.
#' @returns the full crosswalk, unresolved rows included, so callers can see
#'   why a name did not resolve. Read it with the section 8 accessors.
taxa_update_gbif_crosswalk <- function(
  taxa,
  crosswalk_path,
  manual_matches_path,
  crosswalk_full_path = sub("\\.csv$", "_full.csv", crosswalk_path),
  new_crosswalk = FALSE
) {
  stopifnot(all(c("raw_name", "taxa_group") %in% names(taxa)))

  keep_cols <- intersect(
    c("raw_name", "taxa_group", "source_file"),
    names(taxa)
  )
  taxa <- unique(taxa[!is.na(taxa$raw_name), keep_cols, drop = FALSE])

  # which pairs still need a GBIF query
  if (new_crosswalk || !file.exists(crosswalk_full_path)) {
    message(
      "taxa_update_gbif_crosswalk(): ",
      if (new_crosswalk) {
        "new_crosswalk = TRUE"
      } else {
        paste("no crosswalk at", crosswalk_full_path)
      },
      " -- querying every name against GBIF."
    )
    existing <- NULL
    to_query <- taxa
  } else {
    existing <- utils::read.csv(
      crosswalk_full_path,
      stringsAsFactors = FALSE,
      colClasses = "character"
    )
    if (!"taxa_group" %in% names(existing)) {
      existing$taxa_group <- NA_character_
    }
    to_query <- taxa[
      !taxa_pair_key(taxa$raw_name, taxa$taxa_group) %in%
        taxa_pair_key(existing$raw_name, existing$taxa_group),
    ]
  }

  n_new <- nrow(unique(to_query[, c("raw_name", "taxa_group"), drop = FALSE]))

  if (n_new == 0) {
    message(
      "taxa_update_gbif_crosswalk(): no new names -- skipping GBIF matching."
    )
    crosswalk <- existing
  } else {
    message(
      "taxa_update_gbif_crosswalk(): querying GBIF for ",
      n_new,
      " name(s)."
    )
    new_rows <- taxa_build_gbif_crosswalk(
      names_vector = to_query$raw_name,
      taxa_group_vector = to_query$taxa_group
    ) |>
      dplyr::mutate(dplyr::across(dplyr::everything(), as.character))

    # bind_rows() fills columns missing from either side with NA
    crosswalk <- dplyr::bind_rows(existing, new_rows)
  }

  # recount over every pair, so a name that picks up a second group in a later
  # run has the count updated on both of its rows
  crosswalk$n_distinct_groups <- NULL
  crosswalk <- dplyr::left_join(
    crosswalk,
    taxa_group_counts(taxa),
    by = "raw_name"
  )

  # flag anything new for review, then apply every correction filled in so far
  taxa_export_gbif_review_template(crosswalk, manual_matches_path, taxa = taxa)
  crosswalk <- taxa_apply_gbif_manual_matches(crosswalk, manual_matches_path)

  crosswalk <- taxa_resolve_accepted_taxonomy(crosswalk)

  crosswalk <- taxa_arrange_crosswalk(crosswalk)
  stopifnot(
    !any(duplicated(
      taxa_pair_key(crosswalk$raw_name, crosswalk$taxa_group)
    ))
  )

  # the published file carries only vetted rows. The full file keeps every
  # row, including those still under review: it is the cache the next run
  # reads back, and it holds the GBIF evidence a reviewer needs.
  resolved <- taxa_is_resolved(crosswalk)
  linnaean <- taxa_linnaean_crosswalk(crosswalk[resolved, ])

  utils::write.csv(linnaean, crosswalk_path, row.names = FALSE)
  utils::write.csv(crosswalk, crosswalk_full_path, row.names = FALSE)
  message(
    "taxa_update_gbif_crosswalk(): wrote ",
    nrow(linnaean),
    " resolved row(s) to ",
    crosswalk_path,
    " (",
    ncol(linnaean),
    " columns) and all ",
    nrow(crosswalk),
    " row(s), ",
    sum(!resolved),
    " still unresolved, to ",
    crosswalk_full_path,
    " (",
    ncol(crosswalk),
    " columns)."
  )

  crosswalk
}
