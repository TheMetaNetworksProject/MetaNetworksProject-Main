# TITLE:            4_harmonize_names_to_checklist.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       (1) ./docs/master_metanetworks_gbif_crosswalk.csv -- the
#                       reviewed MetaNetworks -> GBIF crosswalk.
#                   (2) AviList-v2025-11Jun-extended.xlsx, from avilist.org.
#                   (3) 4_checklist_manual_matches.csv -- corrections, written
#                       by this script and edited by hand (optional).
#                   (4) 3aux_clean_data_taxonomy_taxa_sources.csv -- which
#                       datasheets each name came from, written by
#                       3aux_clean_data_taxonomy.R (optional).
# DATA OUTPUT:      ./docs/master_metanetworks_avilist_crosswalk.csv -- one row
#                     per MetaNetworks name: the name as entered, the GBIF
#                     taxon it resolved to, and the AviList taxon and Avibase
#                     concept ID.
#                   4_checklist_manual_matches.csv -- names needing review.
# DATE:             initiated: 17 September 2026; last updated December 2026
# OVERVIEW:         Adds a second hop to the GBIF crosswalk, matching each name
#                   against a more current checklist (AviList v2025).
#
#                   Two things go wrong without it, in opposite directions.
#                   GBIF's backbone can lag a checklist update, so MetaNetworks
#                   already has Astur gentilis while GBIF still says Accipiter.
#                   Or MetaNetworks has the old name and GBIF has already
#                   resolved it. Matching twice, on the MetaNetworks name and
#                   then on the GBIF-accepted one, catches both.
#
#                   MATCH ORDER, per name:
#                     1. direct   -- query_name against AviList
#                     2. via_gbif -- if 1 missed, final_canonicalName (the
#                                    accepted GBIF name) against AviList
#                     3. unmatched -> manual review
#                   Both are exact, case-insensitive, whitespace-squished. No
#                   rank aggregation anywhere: a row matches an AviList name or
#                   it goes to review. Nothing is rolled up to a coarser taxon
#                   to manufacture a match.
#
#                   HIERARCHY: kingdom..species merge AviList's over GBIF's,
#                   whichever matched. The checklist_order/family/genus/species
#                   columns are AviList's alone, NA where it did not match.
#                   checklist_species is the parent binomial on a subspecies
#                   row, which is what a species-level table joins on.
#
#                   IDENTIFIERS: Avibase IDs are circumscription IDs -- a
#                   rename keeps one, a split or lump replaces it -- so they
#                   are the only safe thing to join on across AviList
#                   releases. AviList publishes them at species and subspecies
#                   rank only, so checklist_id carries a minted
#                   "avilist:<rank>:<name>" above species and avibase_id stays
#                   NA there. checklist_id is therefore the only identifier
#                   populated at every rank, and what downstream scripts join
#                   on. Its two derivations live in
#                   aux_checklist_identifiers.R, sourced below, because
#                   5_generate_avilist_regions.R mints the same ids from the
#                   same workbook and the two must agree exactly.
#
#                   SPECIES CODES: checklist_cornell_code carries the
#                   eBird/Clements code AviList publishes at species rank, for
#                   joining out to eBird, BBS and Birds of the World. It is a
#                   label, not a key: NA above species AND at subspecies, so
#                   anything joining on it drops both. Join on checklist_id.
#                   The v2025 workbook read here does not carry the column, so
#                   checklist_load_avilist() emits it as all-NA to keep the
#                   adapter shape identical to checklist_load_avilist_2026().
#
#                   MANUAL CORRECTIONS: the frozen-registry pattern used
#                   elsewhere in this project. Export flags unmatched names,
#                   a human fills in manual_checklist_id (or "NO_MATCH"), and
#                   apply overrides the match. The CSV joins on raw_name, the
#                   one identifier stable across the whole pipeline, and
#                   carries checklist_source so one file serves several
#                   checklists. Existing rows are never rewritten.
#
#                   Sections:
#                     1. checklist adapter contract and the AviList adapter
#                     2. exact matching against a checklist
#                     3. orchestrator: GBIF crosswalk -> checklist crosswalk
#                     4. manual corrections
#                     5. the published layout
# REQUIRES:         3aux_clean_data_taxonomy_harmonize_names_to_gbif.R must
#                   have produced a fully reviewed crosswalk, including its
#                   query_name and final_canonicalName columns.
#                   ./R/auxiliary_scripts/aux_checklist_identifiers.R for
#                   checklist_clean_blank() and checklist_mint_id().
#                   dplyr, stringr, readxl.
# NOTES:            AviList carries only currently-recognized taxa, no synonym
#                   table, so a direct match only succeeds when a MetaNetworks
#                   name already equals AviList's current spelling. AviList can
#                   never correct an old name on its own the way GBIF's synonym
#                   table can -- that is what the via-GBIF tier is for.
#                   Column names changed in v2026 ("SCIENTIFIC NAME", "RANK",
#                   "AVIBASE ID"), so that release needs its own adapter.

library(tidyverse)

source("./R/L0/4_5_aux_make_checklist_id.R")

# ---- 1. Checklist adapter contract ------------------------------------------
# Every source needs a checklist_load_<source>() returning a list with:
#   $accepted  one row per recognized taxon: checklist_id, checklist_name,
#              checklist_common_name, checklist_cornell_code, checklist_rank,
#              kingdom..species (NA at ranks the source does not provide), plus
#              any source-specific columns (avibase_id here). Every one of
#              those is indexed by name below, so a source that does not
#              publish it must still emit the column as NA -- see
#              checklist_cornell_code in checklist_load_avilist().
#   $synonyms  synonym_name + checklist_id, or NULL where the source ships no
#              synonymy -- the AviList case
# A new adapter is one function returning this shape; nothing else changes.

# The extended workbook holds all five ranks as standalone rows (v2025: 46
# order, 252 family, 2,376 genus, 11,131 species, 19,879 subspecies), so
# genus/family/order names are matchable without synthesizing anything.
checklist_load_avilist <- function(
  path,
  sheet = "AviList v2025 extended",
  rank_filter = c("order", "family", "genus", "species", "subspecies")
) {
  avilist <- readxl::read_excel(path, sheet = sheet, col_types = "text")

  required_cols <- c(
    "Scientific_name",
    "English_name_AviList",
    "Taxon_rank",
    "Order",
    "Family",
    "AvibaseID"
  )
  missing_cols <- setdiff(required_cols, names(avilist))
  if (length(missing_cols) > 0) {
    stop(
      "checklist_load_avilist(): ",
      path,
      " sheet \"",
      sheet,
      "\" has no column(s): ",
      paste(missing_cols, collapse = ", "),
      ". Those are the AviList v2025 spellings; v2026 renames them to ",
      "\"SCIENTIFIC NAME\", \"RANK\" and \"AVIBASE ID\" (uppercase, with ",
      "spaces), so a newer release needs an adapter of its own.",
      call. = FALSE
    )
  }

  checklist_name <- stringr::str_squish(avilist$Scientific_name)
  checklist_rank <- tolower(trimws(avilist$Taxon_rank))

  # blank above species, where AviList publishes no ID
  avibase_id <- checklist_clean_blank(avilist$AvibaseID)

  accepted <- data.frame(
    avibase_id = avibase_id,
    # the join key: the real ID where there is one, a minted surrogate above
    # species. avibase_id stays NA there, so nothing invented is ever passed
    # off as an Avibase ID.
    checklist_id = checklist_mint_id(
      avibase_id,
      checklist_rank,
      checklist_name
    ),
    checklist_name = checklist_name,
    # AviList's English name for the concept. Blank above species, where
    # AviList publishes none, so it is never a substitute for checklist_name.
    checklist_common_name = stringr::str_squish(avilist$English_name_AviList),
    # The v2026 workbook publishes an eBird/Clements species code; this v2025
    # sheet is not read for one. Emitted as NA so $accepted has the same
    # columns whichever adapter produced it -- checklist_match_exact() and
    # everything downstream of it index this column by name and would fail on
    # a checklist that simply lacked it. If a v2025 run needs real codes, map
    # the workbook's own species-code column here; nothing else changes.
    checklist_cornell_code = NA_character_,
    checklist_rank = checklist_rank,
    kingdom = NA_character_,
    phylum = NA_character_,
    class = NA_character_,
    order = stringr::str_squish(avilist$Order),
    family = stringr::str_squish(avilist$Family),
    genus = if_else(
      checklist_rank %in% c("genus", "species", "subspecies"),
      word(checklist_name, 1),
      NA_character_
    ),
    species = if_else(
      checklist_rank %in% c("species", "subspecies"),
      word(checklist_name, 1, 2),
      NA_character_
    ),
    stringsAsFactors = FALSE
  )

  # the two derived columns above are nonsense on a higher-rank row (a family
  # row would claim genus = "Struthionidae")
  accepted <- checklist_blank_finer_ranks(accepted)

  if (!is.null(rank_filter)) {
    accepted <- accepted[accepted$checklist_rank %in% rank_filter, ]
  }
  accepted <- accepted[
    !is.na(accepted$checklist_name) & accepted$checklist_name != "",
  ]

  if (any(duplicated(accepted$checklist_name))) {
    warning(
      "checklist_load_avilist(): duplicate checklist_name values -- ",
      "checklist_match_exact() will use the first match only."
    )
  }

  list(accepted = accepted, synonyms = NULL)
}

# Sets every hierarchy column finer than a row's own rank to NA. Not
# AviList-specific -- it works on the $accepted shape above, so any adapter can
# call it. An unrecognized rank is left untouched rather than guessed at.
checklist_blank_finer_ranks <- function(df) {
  rank_level <- c(
    kingdom = 1,
    phylum = 2,
    class = 3,
    order = 4,
    family = 5,
    genus = 6,
    species = 7,
    subspecies = 7
  )
  hierarchy_cols <- c(
    "kingdom",
    "phylum",
    "class",
    "order",
    "family",
    "genus",
    "species"
  )

  row_level <- rank_level[df$checklist_rank]
  row_level[is.na(row_level)] <- length(hierarchy_cols)

  for (col in hierarchy_cols) {
    col_level <- rank_level[[col]]
    blank <- row_level < col_level
    df[[col]][blank] <- NA_character_
  }
  df
}

# ---- 2. Exact matching ------------------------------------------------------

# Case-insensitive, whitespace-squished exact match. $accepted first, then
# $synonyms if the source has one. One row out per name in, NA where nothing
# matched.
checklist_match_exact <- function(query_names, checklist) {
  key_query <- tolower(stringr::str_squish(query_names))
  accepted_key <- tolower(stringr::str_squish(
    checklist$accepted$checklist_name
  ))
  idx <- match(key_query, accepted_key)

  result <- data.frame(
    query_name = query_names,
    checklist_id = checklist$accepted$checklist_id[idx],
    avibase_id = checklist$accepted$avibase_id[idx],
    checklist_name = checklist$accepted$checklist_name[idx],
    checklist_common_name = checklist$accepted$checklist_common_name[idx],
    checklist_cornell_code = checklist$accepted$checklist_cornell_code[idx],
    checklist_rank = checklist$accepted$checklist_rank[idx],
    checklist_match_source = dplyr::if_else(
      !is.na(idx),
      "accepted",
      NA_character_
    ),
    kingdom = checklist$accepted$kingdom[idx],
    phylum = checklist$accepted$phylum[idx],
    class = checklist$accepted$class[idx],
    order = checklist$accepted$order[idx],
    family = checklist$accepted$family[idx],
    genus = checklist$accepted$genus[idx],
    species = checklist$accepted$species[idx],
    stringsAsFactors = FALSE
  )

  if (!is.null(checklist$synonyms)) {
    needs_synonym_lookup <- is.na(idx)
    if (any(needs_synonym_lookup)) {
      syn_key <- tolower(stringr::str_squish(checklist$synonyms$synonym_name))
      syn_idx <- match(key_query[needs_synonym_lookup], syn_key)
      accepted_via_syn <- match(
        checklist$synonyms$checklist_id[syn_idx],
        checklist$accepted$checklist_id
      )

      rows <- which(needs_synonym_lookup)
      result$checklist_id[rows] <- checklist$accepted$checklist_id[
        accepted_via_syn
      ]
      result$avibase_id[rows] <- checklist$accepted$avibase_id[accepted_via_syn]
      result$checklist_name[rows] <- checklist$accepted$checklist_name[
        accepted_via_syn
      ]
      result$checklist_common_name[
        rows
      ] <- checklist$accepted$checklist_common_name[accepted_via_syn]
      result$checklist_cornell_code[
        rows
      ] <- checklist$accepted$checklist_cornell_code[accepted_via_syn]
      result$checklist_rank[rows] <- checklist$accepted$checklist_rank[
        accepted_via_syn
      ]
      result$checklist_match_source[rows] <- dplyr::if_else(
        !is.na(accepted_via_syn),
        "synonym",
        NA_character_
      )
      result$kingdom[rows] <- checklist$accepted$kingdom[accepted_via_syn]
      result$phylum[rows] <- checklist$accepted$phylum[accepted_via_syn]
      result$class[rows] <- checklist$accepted$class[accepted_via_syn]
      result$order[rows] <- checklist$accepted$order[accepted_via_syn]
      result$family[rows] <- checklist$accepted$family[accepted_via_syn]
      result$genus[rows] <- checklist$accepted$genus[accepted_via_syn]
      result$species[rows] <- checklist$accepted$species[accepted_via_syn]
    }
  }

  result
}

# ---- 3. Orchestrator: GBIF crosswalk -> checklist crosswalk -----------------

# Keeps every intermediate column (direct_*, via_gbif_*) so a disagreement can
# be traced back to the hop that caused it; section 5 trims for publication.
taxa_build_checklist_crosswalk <- function(
  gbif_crosswalk, # output of taxa_build_gbif_crosswalk(), already reviewed
  checklist, # a checklist_load_*() result
  checklist_source # short label, e.g. "avilist_2025" -- stamped into output
) {
  stopifnot(all(
    c(
      "raw_name",
      "query_name",
      "final_usageKey",
      "final_canonicalName",
      "match_status"
    ) %in%
      names(gbif_crosswalk)
  ))

  # the GBIF hop already resolved this: final_canonicalName is the ACCEPTED
  # taxon's own name at its own rank (trinomials included), where
  # canonicalName keeps the queried spelling
  gbif_resolved_name <- gbif_crosswalk$final_canonicalName

  # cf./aff./morphospecies codes can never match anything; everything else,
  # higher ranks included, is worth attempting
  eligible <- !(gbif_crosswalk$name_category %in% "excluded")

  # tier 1 uses query_name, not raw_name -- it is the cleaned string the GBIF
  # hop itself sent, with any trailing "sp."/"unid." already stripped, so a
  # bare-genus entry can hit the checklist's genus row
  direct <- checklist_match_exact(gbif_crosswalk$query_name, checklist)
  names(direct) <- paste0("direct_", names(direct))

  via_gbif <- checklist_match_exact(gbif_resolved_name, checklist)
  names(via_gbif) <- paste0("via_gbif_", names(via_gbif))

  crosswalk <- cbind(gbif_crosswalk, direct, via_gbif)
  crosswalk$gbif_resolved_name <- gbif_resolved_name

  crosswalk <- crosswalk |>
    dplyr::mutate(
      checklist_source = checklist_source,
      metanetworks_to_checklist_method = dplyr::case_when(
        !eligible ~ "not_attempted",
        !is.na(direct_checklist_id) ~ paste0(
          "direct_",
          direct_checklist_match_source
        ),
        !is.na(via_gbif_checklist_id) ~ paste0(
          "via_gbif_",
          via_gbif_checklist_match_source
        ),
        TRUE ~ "unmatched"
      ),
      checklist_id = dplyr::coalesce(
        direct_checklist_id,
        via_gbif_checklist_id
      ),
      avibase_id = dplyr::coalesce(direct_avibase_id, via_gbif_avibase_id),
      checklist_name = dplyr::coalesce(
        direct_checklist_name,
        via_gbif_checklist_name
      ),
      checklist_common_name = dplyr::coalesce(
        direct_checklist_common_name,
        via_gbif_checklist_common_name
      ),
      checklist_cornell_code = dplyr::coalesce(
        direct_checklist_cornell_code,
        via_gbif_checklist_cornell_code
      ),
      checklist_rank = dplyr::coalesce(
        direct_checklist_rank,
        via_gbif_checklist_rank
      ),
      hierarchy_source = dplyr::if_else(
        !is.na(checklist_id),
        "checklist",
        "gbif"
      ),
      kingdom = dplyr::coalesce(direct_kingdom, via_gbif_kingdom, kingdom),
      phylum = dplyr::coalesce(direct_phylum, via_gbif_phylum, phylum),
      class = dplyr::coalesce(direct_class, via_gbif_class, class),
      order = dplyr::coalesce(direct_order, via_gbif_order, order),
      # the checklist's OWN hierarchy, with no GBIF fallback -- NA wherever
      # the checklist did not match. checklist_species is the parent binomial
      # on a subspecies row (AviList's species column is word(name, 1, 2)) and
      # the name itself on a species row, so it is the key for joining a
      # species-level table to a crosswalk that holds subspecies. NA above
      # genus, where there is no binomial to have.
      checklist_order = dplyr::coalesce(direct_order, via_gbif_order),
      checklist_family = dplyr::coalesce(direct_family, via_gbif_family),
      checklist_genus = dplyr::coalesce(direct_genus, via_gbif_genus),
      checklist_species = dplyr::coalesce(direct_species, via_gbif_species),
      genus_final = dplyr::coalesce(direct_genus, via_gbif_genus, genus),
      species_final = dplyr::coalesce(
        direct_species,
        via_gbif_species,
        species
      ),
      # family is the rank most likely to move under an AOS-type
      # reassignment -- flag disagreement for a human, never block. Compared
      # here, before the merged `family` below overwrites the GBIF value.
      hierarchy_conflict = !is.na(checklist_family) &
        !is.na(family) &
        tolower(checklist_family) != tolower(family)
    ) |>
    dplyr::mutate(
      family = dplyr::coalesce(checklist_family, family),
      genus = genus_final,
      species = species_final
    ) |>
    dplyr::select(-genus_final, -species_final)

  crosswalk
}

# ---- 4. Manual corrections --------------------------------------------------
# Base-R subsetting rather than dplyr::filter() for the checklist_source
# comparisons below, on purpose: the argument and the data column share that
# name, and data-masking would resolve both sides to the column once it exists.

# Which datasheets each name was typed into, so a reviewer can go find the one
# to fix. Written by harmonize_taxonomy_gbif() in 3aux_clean_data_taxonomy.R,
# which runs downstream of standardize_taxon_names() -- 2_harmonized_df.rds is
# saved before that, so its names no longer join to the crosswalk's raw_name.
checklist_load_taxa_sources <- function(
  path = "./R/L0/3aux_clean_data_taxonomy_taxa_sources.csv"
) {
  taxa <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    colClasses = "character"
  )

  missing_cols <- setdiff(
    c("raw_name", "taxa_group", "source_file"),
    names(taxa)
  )
  if (length(missing_cols) > 0) {
    stop(
      "checklist_load_taxa_sources(): ",
      path,
      " has no column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  taxa[!is.na(taxa$raw_name) & taxa$raw_name != "", ]
}

# Collapses taxa to one row per raw_name -- the registry's key, and what keeps
# the join below from duplicating a name used under two taxa_groups.
checklist_review_context <- function(taxa) {
  join_distinct <- function(x) {
    x <- sort(unique(x[!is.na(x) & x != ""]))
    if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
  }

  if (!"source_file" %in% names(taxa)) {
    taxa$source_file <- NA_character_
  }

  taxa |>
    dplyr::filter(!is.na(raw_name)) |>
    dplyr::group_by(raw_name) |>
    dplyr::summarise(
      source_files = join_distinct(source_file),
      .groups = "drop"
    ) |>
    as.data.frame()
}

# Appends newly-flagged names to the CSV. Rows already there are left exactly
# as they are, so hand-entered matches are never clobbered -- to re-flag one
# (to pick up a column added later, say) delete it by hand. `taxa` is optional
# and only fills source_files.
taxa_export_checklist_review_template <- function(
  checklist_crosswalk,
  checklist_source,
  path,
  taxa = NULL
) {
  flagged <- checklist_crosswalk |>
    dplyr::filter(metanetworks_to_checklist_method == "unmatched") |>
    dplyr::distinct(raw_name, query_name, gbif_resolved_name, checklist_source)

  context <- if (is.null(taxa)) {
    data.frame(
      raw_name = character(0),
      source_files = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    checklist_review_context(taxa)
  }
  flagged <- dplyr::left_join(flagged, context, by = "raw_name")

  n_without_context <- sum(is.na(flagged$source_files))
  if (!is.null(taxa) && n_without_context > 0) {
    warning(
      "taxa_export_checklist_review_template(): ",
      n_without_context,
      " of ",
      nrow(flagged),
      " flagged name(s) had no match in `taxa` -- source_files left blank ",
      "for those rows. If that is most of them, `taxa` was probably built ",
      "from datasheets that had not been through standardize_taxon_names()."
    )
  }

  existing <- if (file.exists(path)) {
    utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  } else {
    data.frame(
      raw_name = character(0),
      query_name = character(0),
      gbif_resolved_name = character(0),
      checklist_source = character(0),
      source_files = character(0),
      manual_checklist_id = character(0),
      manual_checklist_name = character(0),
      notes = character(0),
      date_added = character(0),
      stringsAsFactors = FALSE
    )
  }
  # a CSV written before source_files existed still binds cleanly
  if (!"source_files" %in% names(existing)) {
    existing$source_files <- NA_character_
  }

  already_covered <- existing[
    !is.na(existing$checklist_source) &
      existing$checklist_source == checklist_source,
  ]
  new_rows <- dplyr::anti_join(flagged, already_covered, by = "raw_name")
  if (nrow(new_rows) == 0) {
    message(
      "taxa_export_checklist_review_template(): no new names to flag for ",
      checklist_source,
      "."
    )
    return(invisible(existing))
  }

  new_rows$manual_checklist_id <- NA_character_
  new_rows$manual_checklist_name <- NA_character_
  new_rows$notes <- NA_character_
  new_rows$date_added <- as.character(Sys.Date())

  updated <- dplyr::bind_rows(existing, new_rows)
  utils::write.csv(updated, path, row.names = FALSE, na = "")
  message(
    "taxa_export_checklist_review_template(): added ",
    nrow(new_rows),
    " name(s) to ",
    path,
    " for ",
    checklist_source,
    " -- fill in manual_checklist_id (or \"NO_MATCH\") by hand."
  )
  invisible(updated)
}

# Reads the CSV back, overrides the match for rows it covers, and backfills
# the name, rank, Avibase id and hierarchy from the checklist -- a reviewer
# supplies one identifier, not a classification. That identifier can be an
# Avibase id in manual_checklist_id or a scientific name in
# manual_checklist_name; either column alone is enough. "NO_MATCH" records
# "looked, there isn't one" so the name stops being re-flagged.
taxa_apply_checklist_manual_matches <- function(
  checklist_crosswalk,
  checklist,
  checklist_source,
  path
) {
  if (!file.exists(path)) {
    message(
      "taxa_apply_checklist_manual_matches(): ",
      path,
      " does not exist yet -- nothing applied."
    )
    return(checklist_crosswalk)
  }

  corrections <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    colClasses = "character"
  )
  corrections <- corrections[
    !is.na(corrections$checklist_source) &
      corrections$checklist_source == checklist_source,
  ]

  # A reviewer may fill in manual_checklist_id (an Avibase id, or a minted
  # "avilist:<rank>:<name>" above species), or manual_checklist_name, or both.
  # Whichever is there becomes the lookup key, so a reviewer who only knows the
  # name never has to go find an id.
  blank_to_na <- function(x) {
    if (is.null(x)) {
      return(rep(NA_character_, nrow(corrections)))
    }
    x <- trimws(x)
    x[x == ""] <- NA_character_
    x
  }
  manual_key <- dplyr::coalesce(
    blank_to_na(corrections$manual_checklist_id),
    blank_to_na(corrections$manual_checklist_name)
  )

  corrections <- corrections[!is.na(manual_key), ]
  manual_key <- manual_key[!is.na(manual_key)]
  if (nrow(corrections) == 0) {
    return(checklist_crosswalk)
  }

  # the join below is on raw_name alone, so two rows for one name would
  # duplicate every crosswalk row they touch
  duplicated_names <- unique(corrections$raw_name[
    duplicated(corrections$raw_name)
  ])
  if (length(duplicated_names) > 0) {
    stop(
      "taxa_apply_checklist_manual_matches(): ",
      path,
      " has more than one row for checklist_source \"",
      checklist_source,
      "\" and raw_name: ",
      paste(duplicated_names, collapse = ", "),
      ". Delete the extra row(s) by hand.",
      call. = FALSE
    )
  }

  # try the key as an id first, then as a name
  hier_idx <- match(manual_key, checklist$accepted$checklist_id)
  by_name <- is.na(hier_idx) & manual_key != "NO_MATCH"
  if (any(by_name)) {
    hier_idx[by_name] <- match(
      tolower(stringr::str_squish(manual_key[by_name])),
      tolower(stringr::str_squish(checklist$accepted$checklist_name))
    )
  }

  # neither a known id nor a known name: a typo, which would otherwise write a
  # row of NAs over a perfectly good automated match
  unresolved <- is.na(hier_idx) & manual_key != "NO_MATCH"
  if (any(unresolved)) {
    warning(
      "taxa_apply_checklist_manual_matches(): ",
      sum(unresolved),
      " manual entr(ies) matched no checklist_id and no checklist_name, and ",
      "were skipped: ",
      paste(unique(manual_key[unresolved]), collapse = ", ")
    )
    corrections <- corrections[!unresolved, ]
    manual_key <- manual_key[!unresolved]
    hier_idx <- hier_idx[!unresolved]
    if (nrow(corrections) == 0) {
      return(checklist_crosswalk)
    }
  }

  # everything below comes from the checklist row the key resolved to, the
  # name included -- what a reviewer typed into manual_checklist_name is how
  # they found the taxon, not the spelling to publish. "NO_MATCH" resolves to
  # nothing and keeps its own value.
  corrections$manual_checklist_id <- dplyr::coalesce(
    checklist$accepted$checklist_id[hier_idx],
    manual_key
  )
  corrections$avibase_id <- checklist$accepted$avibase_id[hier_idx]
  corrections$checklist_name <- checklist$accepted$checklist_name[hier_idx]
  corrections$checklist_common_name <- checklist$accepted$checklist_common_name[
    hier_idx
  ]
  corrections$checklist_cornell_code <-
    checklist$accepted$checklist_cornell_code[hier_idx]
  corrections$checklist_rank <- checklist$accepted$checklist_rank[hier_idx]
  corrections$checklist_order <- checklist$accepted$order[hier_idx]
  corrections$checklist_family <- checklist$accepted$family[hier_idx]
  corrections$checklist_genus <- checklist$accepted$genus[hier_idx]
  corrections$checklist_species <- checklist$accepted$species[hier_idx]
  corrections$kingdom <- checklist$accepted$kingdom[hier_idx]
  corrections$phylum <- checklist$accepted$phylum[hier_idx]
  corrections$class <- checklist$accepted$class[hier_idx]
  corrections$order <- checklist$accepted$order[hier_idx]
  corrections$family <- checklist$accepted$family[hier_idx]
  corrections$genus <- checklist$accepted$genus[hier_idx]
  corrections$species <- checklist$accepted$species[hier_idx]

  checklist_crosswalk |>
    dplyr::left_join(
      corrections |>
        dplyr::select(
          raw_name,
          manual_checklist_id,
          avibase_id,
          checklist_name,
          checklist_common_name,
          checklist_cornell_code,
          checklist_rank,
          checklist_order,
          checklist_family,
          checklist_genus,
          checklist_species,
          kingdom,
          phylum,
          class,
          order,
          family,
          genus,
          species
        ),
      by = "raw_name",
      suffix = c("", "_manual")
    ) |>
    dplyr::mutate(
      is_no_match = manual_checklist_id == "NO_MATCH",
      is_manual_match = !is.na(manual_checklist_id) & !is_no_match,
      checklist_id = dplyr::if_else(
        is_manual_match,
        manual_checklist_id,
        checklist_id
      ),
      avibase_id = dplyr::if_else(
        is_manual_match,
        avibase_id_manual,
        avibase_id
      ),
      checklist_name = dplyr::if_else(
        is_manual_match,
        checklist_name_manual,
        checklist_name
      ),
      checklist_common_name = dplyr::if_else(
        is_manual_match,
        checklist_common_name_manual,
        checklist_common_name
      ),
      checklist_cornell_code = dplyr::if_else(
        is_manual_match,
        checklist_cornell_code_manual,
        checklist_cornell_code
      ),
      checklist_rank = dplyr::if_else(
        is_manual_match,
        checklist_rank_manual,
        checklist_rank
      ),
      checklist_order = dplyr::if_else(
        is_manual_match,
        checklist_order_manual,
        checklist_order
      ),
      checklist_family = dplyr::if_else(
        is_manual_match,
        checklist_family_manual,
        checklist_family
      ),
      checklist_genus = dplyr::if_else(
        is_manual_match,
        checklist_genus_manual,
        checklist_genus
      ),
      checklist_species = dplyr::if_else(
        is_manual_match,
        checklist_species_manual,
        checklist_species
      ),
      kingdom = dplyr::if_else(is_manual_match, kingdom_manual, kingdom),
      phylum = dplyr::if_else(is_manual_match, phylum_manual, phylum),
      class = dplyr::if_else(is_manual_match, class_manual, class),
      order = dplyr::if_else(is_manual_match, order_manual, order),
      family = dplyr::if_else(is_manual_match, family_manual, family),
      genus = dplyr::if_else(is_manual_match, genus_manual, genus),
      species = dplyr::if_else(is_manual_match, species_manual, species),
      hierarchy_source = dplyr::if_else(
        is_manual_match,
        "checklist_manual",
        hierarchy_source
      ),
      metanetworks_to_checklist_method = dplyr::case_when(
        is_no_match ~ "confirmed_no_match",
        is_manual_match ~ "manual",
        TRUE ~ metanetworks_to_checklist_method
      )
    ) |>
    dplyr::select(
      -manual_checklist_id,
      -checklist_name_manual,
      -checklist_common_name_manual,
      -checklist_cornell_code_manual,
      -avibase_id_manual,
      -checklist_rank_manual,
      -checklist_order_manual,
      -checklist_family_manual,
      -checklist_genus_manual,
      -checklist_species_manual,
      -is_no_match,
      -is_manual_match,
      -kingdom_manual,
      -phylum_manual,
      -class_manual,
      -order_manual,
      -family_manual,
      -genus_manual,
      -species_manual
    )
}

# ---- 5. The published layout ------------------------------------------------
# Selects columns; rows are untouched. One row per (raw_name, taxa_group) is
# already guaranteed -- taxa_update_gbif_crosswalk() asserts that key is unique
# and section 3 only cbind()s onto it.
taxa_checklist_published_cols <- function() {
  c(
    # the key, and the MetaNetworks name as entered and as queried
    "raw_name",
    "taxa_group",
    "query_name",
    # what GBIF resolved it to
    "final_canonicalName",
    "final_rank",
    "final_usageKey",
    # what the checklist resolved it to
    "checklist_source",
    "checklist_name",
    "checklist_common_name",
    # species rank only; NA above species and at subspecies
    "checklist_cornell_code",
    "checklist_rank",
    "avibase_id",
    "checklist_id",
    # the checklist's own hierarchy. checklist_species is the parent binomial
    # on a subspecies row, so a species-level table joins on it directly.
    "checklist_order",
    "checklist_family",
    "checklist_genus",
    "checklist_species",
    # which hop did it, so an exact hit is distinguishable from a hand match
    "metanetworks_to_checklist_method"
  )
}

# A missing column is an error, not a silent omission -- a dropped identifier
# should stop a release.
taxa_checklist_published_crosswalk <- function(checklist_crosswalk) {
  wanted <- taxa_checklist_published_cols()
  missing_cols <- setdiff(wanted, names(checklist_crosswalk))
  if (length(missing_cols) > 0) {
    stop(
      "taxa_checklist_published_crosswalk(): missing column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  checklist_crosswalk[, wanted, drop = FALSE]
}

# =============================================================================
# EXAMPLE USAGE
# =============================================================================
# The GBIF hop's own build -> export -> hand-fill -> apply cycle has already
# run in 3aux_clean_data_taxonomy_harmonize_names_to_gbif.R. Nothing here
# rebuilds or re-corrects it.

gbif_crosswalk <- read.csv("./docs/master_metanetworks_gbif_crosswalk.csv") |>
  filter(taxa_group == "bird")

avilist <- checklist_load_avilist(
  "./docs/checklists/AviList-v2025-11Jun-extended.xlsx"
)

checklist_crosswalk <- taxa_build_checklist_crosswalk(
  gbif_crosswalk = gbif_crosswalk,
  checklist = avilist,
  checklist_source = "avilist_2025"
)

# flag anything that still needs a human. `taxa` only fills source_files; drop
# it and that column is written as NA.
taxa <- checklist_load_taxa_sources(
  "./R/L0/3aux_clean_data_taxonomy_taxa_sources.csv"
)

taxa_export_checklist_review_template(
  checklist_crosswalk,
  "avilist_2025",
  "./R/L0/4_checklist_manual_matches.csv",
  taxa = taxa
)

# ... fill in the CSV by hand, then re-run with corrections applied:
checklist_crosswalk <- taxa_apply_checklist_manual_matches(
  checklist_crosswalk,
  avilist,
  "avilist_2025",
  "./R/L0/4_checklist_manual_matches.csv"
)

published <- taxa_checklist_published_crosswalk(checklist_crosswalk)

utils::write.csv(
  published,
  "./docs/master_metanetworks_avilist_crosswalk.csv",
  row.names = FALSE,
  na = ""
)
