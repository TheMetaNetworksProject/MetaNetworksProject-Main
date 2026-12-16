# TITLE:            4b_reconcile_checklist_versions.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       (1) ./docs/master_metanetworks_gbif_crosswalk.csv -- the
#                       reviewed MetaNetworks -> GBIF crosswalk.
#                   (2) ./docs/master_metanetworks_avilist_crosswalk.csv -- the
#                       published v2025 crosswalk, used as the Avibase ID
#                       bridge and as the "before" side of the comparison.
#                   (3) AviList-v2026-20Oct2026-extended-version.xlsx.
#                   (4) 4_checklist_manual_matches.csv -- the manual-match
#                       registry, read and appended to.
# DATA OUTPUT:      (1) ./docs/master_metanetworks_avilist2026_crosswalk.csv --
#                       the v2026 crosswalk, same layout as the v2025 one.
#                   (2) ./docs/checklist_version_reconciliation_2025_2026.csv --
#                       one row per MetaNetworks name saying what changed
#                       between the two releases and whether a human needs to
#                       look at it.
# DATE:             initiated: 14 December 2026
#
# OVERVIEW:         Moves the bird crosswalk from AviList v2025 to v2026.
#
#                   THE APPROACH, AND WHY IT IS NOT "EDIT THE OLD CROSSWALK":
#                   The crosswalk is rebuilt from the MetaNetworks names
#                   against v2026, then compared against the published v2025
#                   crosswalk. Rebuilding is cheap, it is repeatable, and it
#                   does not pile up a fresh layer of translation every time
#                   AviList publishes. Editing names in place does the
#                   opposite: each release inherits the last release's mistakes.
#
#                   THE BRIDGE THAT MAKES IT WORK: Avibase IDs are
#                   circumscription IDs. A taxon that is only renamed keeps its
#                   ID; a taxon that is split or lumped gets a new one. So the
#                   Avibase ID already stored in the v2025 crosswalk is a
#                   reliable pointer into v2026 for every pure rename -- and
#                   v2026 is full of pure renames, because several large genera
#                   were broken up (Emberiza -> Schoeniclus / Fringillaria /
#                   Melophus, Troglodytes -> Nannus, Basileuterus ->
#                   Euthlypis). Matching those by name finds nothing. Carrying
#                   the ID forward finds all of them.
#
#                   MATCH ORDER, per name (the first two are unchanged from
#                   4_harmonize_names_to_checklist.R):
#                     1. direct         -- query_name against v2026
#                     2. via_gbif       -- final_canonicalName against v2026
#                     3. via_avibase_id -- the v2025 crosswalk's avibase_id
#                                          looked up in v2026 (NEW, this file)
#                     4. unmatched      -> manual review
#
#
#                   Sections:
#                     1. reading the "changes from previous version" tab
#                     2. the Avibase ID bridge (match tier 3)
#                     3. comparing two versions of the crosswalk
#                     4. carrying manual matches forward to the new version
#
# REQUIRES:         4_harmonize_names_to_checklist.R and
#                   4a_avilist_2026_adapter.R must both be sourced first.
#                   dplyr, stringr, readxl.
#
# NOTES:            Measured against the published v2025 crosswalk (5,092 rows,
#                   5,078 with a match), v2026 moves 61 rows: 26 kept their
#                   name but changed concept, 20 lost their name, 15 kept their
#                   ID but moved in the hierarchy. The other ~5,000 are
#                   unaffected. The job is small; finding the 61 is the work.

# ---- 1. Reading the "changes from previous version" tab ---------------------

# Turns AviList's human-readable release-notes tab into a plain table of
# "this v2025 name became this v2026 name".
#
# Returns a data.frame with one row per old-name -> new-name pairing:
#   change_section   which table the row came from (e.g. "LUMPS")
#   old_name         the v2025 scientific name
#   new_name         the v2026 scientific name
#   new_avibase_id   the v2026 Avibase ID
# A split appears as several rows sharing one old_name; a lump appears as
# several rows sharing one new_name.
checklist_load_avilist_changes <- function(
  path,
  sheet = "Changes from previous version"
) {
  # Read with no header row, as text, so nothing is coerced or dropped.
  raw <- readxl::read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text"
  )

  # Work on a plain character matrix: easier to walk row by row than a tibble,
  # and blank cells become "" instead of NA so the tests below are simpler.
  raw <- as.matrix(raw)
  raw[is.na(raw)] <- ""
  raw <- trimws(raw)

  # These remember which table we are inside as we walk down the sheet.
  current_section <- NA_character_
  col_new_name <- NA_integer_
  col_new_id <- NA_integer_
  col_old_name <- NA_integer_
  have_header <- FALSE

  collected <- list()

  for (i in seq_len(nrow(raw))) {
    row <- raw[i, ]
    n_filled <- sum(row != "")

    # A row with exactly one filled cell, in column 1, is a table title.
    # Seeing one means we have left the previous table.
    if (n_filled == 1 && row[1] != "") {
      current_section <- row[1]
      have_header <- FALSE
      next
    }

    # A row whose first cell is "#" is a table's column header. Find the three
    # columns we care about and remember where they are.
    if (row[1] == "#") {
      col_new_name <- match("SCIENTIFIC NAME: AVILIST v2026", row)
      col_new_id <- match("AVIBASE ID", row)
      col_old_name <- match("AVILIST v2025 SCIENTIFIC NAME", row)
      have_header <- TRUE
      next
    }

    # Anything else with a value in column 1 is a data row, as long as we are
    # inside a table whose header we have already read.
    if (!have_header || row[1] == "") {
      next
    }
    # Tables that only list additions (newly-described species, subspecies
    # added) have no v2025 name column, so there is no mapping to collect.
    if (is.na(col_old_name) || is.na(col_new_name)) {
      next
    }

    old_name <- row[col_old_name]
    new_name <- row[col_new_name]
    if (old_name == "" || new_name == "") {
      next
    }

    collected[[length(collected) + 1]] <- data.frame(
      change_section = current_section,
      old_name = old_name,
      new_name = new_name,
      new_avibase_id = if (is.na(col_new_id)) {
        NA_character_
      } else {
        row[col_new_id]
      },
      stringsAsFactors = FALSE
    )
  }

  if (length(collected) == 0) {
    warning(
      "checklist_load_avilist_changes(): no old-name -> new-name rows found ",
      "in sheet \"",
      sheet,
      "\". Check the sheet name and that its header rows still start with \"#\"."
    )
    return(data.frame(
      change_section = character(0),
      old_name = character(0),
      new_name = character(0),
      new_avibase_id = character(0),
      stringsAsFactors = FALSE
    ))
  }

  do.call(rbind, collected)
}

# Collapses the table above to one row per old name, so it can be joined onto
# a review file without multiplying rows. A split's several daughters are
# pasted into one cell for a human to read and choose between.
checklist_changes_by_old_name <- function(changes) {
  changes |>
    dplyr::group_by(old_name) |>
    dplyr::summarise(
      change_sections = paste(sort(unique(change_section)), collapse = "; "),
      change_candidates = paste(sort(unique(new_name)), collapse = " | "),
      n_candidates = dplyr::n_distinct(new_name),
      .groups = "drop"
    ) |>
    as.data.frame()
}

# ---- 2. The Avibase ID bridge (match tier 3) --------------------------------

# Fills in matches that tiers 1 and 2 missed, by taking the Avibase ID the
# PREVIOUS crosswalk already resolved each name to and looking that ID up in
# the new checklist.
#
# This is what catches a pure rename. When AviList moves a species to a
# different genus it keeps the Avibase ID, so "Emberiza schoeniclus" with ID
# avibase-C0B97874 is found in v2026 as "Schoeniclus schoeniclus", carrying the
# same ID -- even though neither the MetaNetworks name nor the GBIF-accepted
# name appears anywhere in v2026.
#
# It deliberately does NOT touch rows that tiers 1 or 2 already matched. A name
# that still exists in the new checklist is matched against the new checklist.
#
# Arguments:
#   checklist_crosswalk  output of taxa_build_checklist_crosswalk() against the
#                        NEW checklist
#   previous_crosswalk   the published crosswalk from the PREVIOUS release,
#                        needing at least raw_name and avibase_id
#   checklist            the NEW checklist_load_*() result
taxa_carry_forward_avibase_ids <- function(
  checklist_crosswalk,
  previous_crosswalk,
  checklist
) {
  stopifnot(
    all(c("raw_name", "avibase_id") %in% names(previous_crosswalk)),
    all(
      c("raw_name", "checklist_id", "metanetworks_to_checklist_method") %in%
        names(checklist_crosswalk)
    )
  )

  # One Avibase ID per raw_name from the previous release. distinct() guards
  # against the join below multiplying rows if the old file ever held more
  # than one row per name.
  previous <- previous_crosswalk |>
    dplyr::select(raw_name, previous_avibase_id = avibase_id) |>
    dplyr::filter(!is.na(previous_avibase_id) & previous_avibase_id != "") |>
    dplyr::distinct(raw_name, .keep_all = TRUE)

  crosswalk <- dplyr::left_join(checklist_crosswalk, previous, by = "raw_name")

  # Which rows are we allowed to fill? Only ones still unmatched. Rows marked
  # "not_attempted" are the cf./aff./morphospecies codes that can never match
  # anything, and they stay that way.
  fillable <- crosswalk$metanetworks_to_checklist_method == "unmatched" &
    !is.na(crosswalk$previous_avibase_id)

  # Look each old ID up in the new checklist. match() gives the row number of
  # the first hit, or NA when the ID was retired -- which is what happens to a
  # taxon that was split or lumped.
  bridge_idx <- rep(NA_integer_, nrow(crosswalk))
  bridge_idx[fillable] <- match(
    crosswalk$previous_avibase_id[fillable],
    checklist$accepted$avibase_id
  )

  resolved <- !is.na(bridge_idx)

  # Copy the new checklist's values onto the rows the ID resolved. Everything
  # comes from the checklist row, so the crosswalk never holds a hand-built
  # classification.
  if (any(resolved)) {
    acc <- checklist$accepted
    idx <- bridge_idx[resolved]

    crosswalk$checklist_id[resolved] <- acc$checklist_id[idx]
    crosswalk$avibase_id[resolved] <- acc$avibase_id[idx]
    crosswalk$checklist_name[resolved] <- acc$checklist_name[idx]
    crosswalk$checklist_common_name[resolved] <- acc$checklist_common_name[idx]
    # Taken from the new release's row like everything else here. Without this
    # line every pure rename -- the whole Emberiza / Troglodytes /
    # Basileuterus set this tier exists to catch -- would reach the published
    # crosswalk with a NA species code.
    crosswalk$checklist_species_code[resolved] <- acc$checklist_species_code[
      idx
    ]
    crosswalk$checklist_rank[resolved] <- acc$checklist_rank[idx]

    # The checklist's own hierarchy columns.
    crosswalk$checklist_order[resolved] <- acc$order[idx]
    crosswalk$checklist_family[resolved] <- acc$family[idx]
    crosswalk$checklist_genus[resolved] <- acc$genus[idx]
    crosswalk$checklist_species[resolved] <- acc$species[idx]

    # The merged hierarchy columns, which prefer the checklist over GBIF.
    crosswalk$order[resolved] <- acc$order[idx]
    crosswalk$family[resolved] <- acc$family[idx]
    crosswalk$genus[resolved] <- acc$genus[idx]
    crosswalk$species[resolved] <- acc$species[idx]

    crosswalk$hierarchy_source[resolved] <- "checklist"
    crosswalk$metanetworks_to_checklist_method[resolved] <- "via_avibase_id"
  }

  message(
    "taxa_carry_forward_avibase_ids(): ",
    sum(resolved),
    " of ",
    sum(fillable),
    " unmatched name(s) with a previous Avibase ID were resolved by ID. ",
    sum(fillable) - sum(resolved),
    " had an ID that no longer exists in this release (split or lump) and ",
    "still need review."
  )

  crosswalk |> dplyr::select(-previous_avibase_id)
}

# ---- 3. Comparing two versions of the crosswalk -----------------------------

# Puts the old and new crosswalks side by side on raw_name and labels what
# happened to each name. This is the file a human actually reads.
#
# The categories, and what each one means:
#   unchanged        same ID, same name. Nothing to do.
#   renamed          same ID, different name. The taxon was renamed and the ID
#                    proves it is the same concept. Safe, no review needed.
#   hierarchy_moved  same ID and name, but a different order or family. A
#                    reclassification above the taxon itself. Safe.
#   rank_changed     same ID, but the rank changed -- usually a nominate
#                    subspecies raised to species by a split. Worth a look.
#   concept_changed  SAME NAME, DIFFERENT ID. The dangerous one. The name
#                    survived a split or lump but no longer means the same
#                    thing. Must be reviewed: if the data were recorded for
#                    the old, broader concept, the new name may be wrong.
#   replaced         different name AND different ID. Review.
#   lost_match       matched in the old release, matches nothing in the new
#                    one. Review.
#   newly_matched    did not match in the old release, matches now. A free win.
#   unmatched_both   never matched either release. Already in the registry.
#
# Arguments:
#   old_crosswalk  published crosswalk from the previous release
#   new_crosswalk  published crosswalk from the new release
#   checklist      the NEW checklist_load_*() result, used to attach each row's
#                  "v2026 CHANGES" note. Optional.
#   changes        output of checklist_changes_by_old_name(). Optional; adds
#                  suggested replacements for names that lost their match.
taxa_reconcile_checklist_versions <- function(
  old_crosswalk,
  new_crosswalk,
  checklist = NULL,
  changes = NULL
) {
  needed <- c(
    "raw_name",
    "checklist_name",
    "checklist_rank",
    "avibase_id",
    "checklist_id",
    "checklist_order",
    "checklist_family",
    "metanetworks_to_checklist_method"
  )
  stopifnot(
    all(needed %in% names(old_crosswalk)),
    all(needed %in% names(new_crosswalk))
  )

  # Rename every comparable column on each side so the two can sit in one row.
  old <- old_crosswalk |>
    dplyr::select(dplyr::all_of(needed)) |>
    dplyr::rename_with(~ paste0("old_", .x), -raw_name) |>
    dplyr::distinct(raw_name, .keep_all = TRUE)

  new <- new_crosswalk |>
    dplyr::select(dplyr::all_of(c(needed, "taxa_group"))) |>
    dplyr::rename_with(~ paste0("new_", .x), -c(raw_name, taxa_group)) |>
    dplyr::distinct(raw_name, .keep_all = TRUE)

  # full_join, not left_join: a name could in principle be in one file and not
  # the other, and that is itself worth seeing rather than silently dropping.
  report <- dplyr::full_join(old, new, by = "raw_name")

  # Treat "" and NA the same way. The CSVs are written with na = "", so a blank
  # cell read back in is "" rather than NA, and comparing the two directly
  # would call every unmatched row a change.
  blank_to_na <- function(x) {
    x <- trimws(x)
    x[x == ""] <- NA_character_
    x
  }
  for (col in grep("^(old|new)_", names(report), value = TRUE)) {
    report[[col]] <- blank_to_na(report[[col]])
  }

  # Compares two columns case-insensitively and counts "both blank" as equal.
  # Needed because the hierarchy columns are legitimately blank at coarse
  # ranks -- an order row has no family -- and a plain == would report those
  # as a change on every single order row.
  same_or_both_blank <- function(x, y) {
    x <- tolower(x)
    y <- tolower(y)
    (is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y)
  }

  report <- report |>
    dplyr::mutate(
      # Did each side resolve to anything at all?
      old_matched = !is.na(old_checklist_id),
      new_matched = !is.na(new_checklist_id),
      # Compare on checklist_id, which is the real Avibase ID at species and
      # subspecies rank and the minted "avilist:<rank>:<name>" above species.
      # It is the only identifier populated at every rank.
      same_id = old_matched &
        new_matched &
        old_checklist_id == new_checklist_id,
      same_name = old_matched &
        new_matched &
        tolower(old_checklist_name) == tolower(new_checklist_name),
      same_rank = old_matched &
        new_matched &
        old_checklist_rank == new_checklist_rank,
      # Compared separately because a reclassification above the taxon moves
      # these without touching the taxon's own identity.
      same_hierarchy = old_matched &
        new_matched &
        same_or_both_blank(old_checklist_order, new_checklist_order) &
        same_or_both_blank(old_checklist_family, new_checklist_family),

      version_change = dplyr::case_when(
        !old_matched & !new_matched ~ "unmatched_both",
        !old_matched & new_matched ~ "newly_matched",
        old_matched & !new_matched ~ "lost_match",
        # From here on both sides matched.
        !same_name & !same_id ~ "replaced",
        same_name & !same_id ~ "concept_changed",
        same_id & !same_rank ~ "rank_changed",
        same_id & !same_name ~ "renamed",
        same_id & same_name & !same_hierarchy ~ "hierarchy_moved",
        TRUE ~ "unchanged"
      ),

      # The short list of categories a human has to open the file for.
      action_needed = version_change %in%
        c("concept_changed", "replaced", "lost_match", "rank_changed")
    )

  # Attach AviList's own one-line note for the new row, where there is one.
  # It saves the reviewer a trip to the workbook: it says "split", "lump",
  # "Scientific name change (Genus)" and so on.
  if (
    !is.null(checklist) &&
      "checklist_change_note" %in% names(checklist$accepted)
  ) {
    notes <- checklist$accepted |>
      dplyr::select(
        new_checklist_name = checklist_name,
        checklist_change_note
      ) |>
      dplyr::filter(
        !is.na(checklist_change_note) & checklist_change_note != ""
      ) |>
      dplyr::distinct(new_checklist_name, .keep_all = TRUE)
    report <- dplyr::left_join(report, notes, by = "new_checklist_name")
  } else {
    report$checklist_change_note <- NA_character_
  }

  # For names that lost their match, suggest what the release notes say the old
  # name became. Several suggestions means the taxon was split and a human has
  # to pick; this code deliberately does not pick for them.
  if (!is.null(changes)) {
    report <- report |>
      dplyr::left_join(
        changes |> dplyr::rename(old_checklist_name = old_name),
        by = "old_checklist_name"
      )
  } else {
    report$change_sections <- NA_character_
    report$change_candidates <- NA_character_
    report$n_candidates <- NA_integer_
  }

  report <- report |>
    dplyr::select(
      raw_name,
      taxa_group,
      version_change,
      action_needed,
      old_checklist_name,
      new_checklist_name,
      old_checklist_rank,
      new_checklist_rank,
      old_avibase_id,
      new_avibase_id,
      old_checklist_id,
      new_checklist_id,
      old_checklist_order,
      new_checklist_order,
      old_checklist_family,
      new_checklist_family,
      old_metanetworks_to_checklist_method,
      new_metanetworks_to_checklist_method,
      checklist_change_note,
      change_sections,
      change_candidates,
      n_candidates
    ) |>
    # Rows needing attention first, so the reviewer does not have to sort.
    dplyr::arrange(dplyr::desc(action_needed), version_change, raw_name)

  message(
    "taxa_reconcile_checklist_versions(): ",
    nrow(report),
    " name(s) compared; ",
    sum(report$action_needed),
    " need review.\n",
    paste0(
      "  ",
      names(table(report$version_change)),
      ": ",
      as.integer(table(report$version_change)),
      collapse = "\n"
    )
  )

  report
}

# ---- 4. Carrying manual matches forward to the new version ------------------

# Copies hand-entered matches from the previous release into the new one, so a
# reviewer does not re-do work they have already done.
#
# The registry keys on raw_name AND checklist_source, so rows written for
# "avilist_2025" are invisible to a run against "avilist_2026". This function
# adds a parallel set of rows for the new source, translating each hand-entered
# answer into its new-release equivalent where the concept still exists.
#
# WHAT COUNTS AS A HAND-ENTERED ANSWER: either manual_checklist_id or
# manual_checklist_name, whichever the reviewer filled in. This is the same
# rule taxa_apply_checklist_manual_matches() uses, and the two MUST agree --
# a reviewer who wrote only a name has still answered the question.
#
# HOW THAT ANSWER IS LOOKED UP IN THE NEW RELEASE, in order:
#   1. as a real Avibase ID            ("avibase-C0B97874")
#   2. as a minted checklist_id        ("avilist:family:Anatidae")
#   3. as a scientific name            ("Anatidae"), case-insensitive
# Step 3 is what resolves the higher-rank answers, because a reviewer settling
# a hybrid or a vernacular entry types the family or genus NAME, not an ID --
# AviList publishes no ID above species for them to type.
#
# WHAT HAPPENS TO EACH OLD ANSWER:
#   NO_MATCH                 -> copied as NO_MATCH. "We looked, there is none"
#                               does not expire.
#   resolves in the release  -> copied with the new release's ID and name for
#                               the same concept.
#   does not resolve         -> copied with a BLANK answer and a note. The
#                               concept was retired by a split or a lump and
#                               only a human can say which way it went.
#
# WHERE EACH ROW IS WRITTEN: if the registry already has a row for the new
# source and this raw_name, that row is FILLED IN rather than appended to.
# This matters because taxa_export_checklist_review_template() may already have
# written a blank row for the same name, and
# taxa_apply_checklist_manual_matches() stops outright on two rows sharing a
# raw_name. A row that already has an answer is never touched.
taxa_seed_manual_matches_from_previous <- function(
  path,
  previous_checklist_source,
  new_checklist_source,
  checklist
) {
  if (!file.exists(path)) {
    message(
      "taxa_seed_manual_matches_from_previous(): ",
      path,
      " does not exist yet -- nothing to carry forward."
    )
    return(invisible(NULL))
  }

  registry <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    colClasses = "character"
  )

  # A registry written by an older version of the pipeline may be missing a
  # column this function writes to. Add any that are absent, so the assignments
  # below cannot fail.
  for (col in c(
    "source_files",
    "manual_checklist_id",
    "manual_checklist_name",
    "notes",
    "date_added"
  )) {
    if (!col %in% names(registry)) {
      registry[[col]] <- NA_character_
    }
  }

  # Treats an empty cell the same as a missing one. read.csv() turns a blank
  # cell into "" rather than NA, so without this every blank would look like a
  # filled-in answer.
  blank_to_na <- function(x) {
    x <- trimws(x)
    x[x == ""] <- NA_character_
    x
  }

  # Base-R subsetting rather than dplyr::filter() here, on purpose, for the
  # same reason as section 4 of 4_harmonize_names_to_checklist.R: the argument
  # and the data column share the name checklist_source, and data-masking
  # would resolve both sides of the comparison to the column.
  is_previous <- !is.na(registry$checklist_source) &
    registry$checklist_source == previous_checklist_source
  is_new <- !is.na(registry$checklist_source) &
    registry$checklist_source == new_checklist_source

  previous_rows <- registry[is_previous, ]

  # The reviewer's answer: whichever of the two columns they filled in.
  previous_key <- dplyr::coalesce(
    blank_to_na(previous_rows$manual_checklist_id),
    blank_to_na(previous_rows$manual_checklist_name)
  )

  # Rows where nobody answered anything have nothing to carry.
  answered <- !is.na(previous_key)
  previous_rows <- previous_rows[answered, ]
  previous_key <- previous_key[answered]

  if (nrow(previous_rows) == 0) {
    message(
      "taxa_seed_manual_matches_from_previous(): no answered rows to carry ",
      "forward from ",
      previous_checklist_source,
      " to ",
      new_checklist_source,
      "."
    )
    return(invisible(registry))
  }

  is_no_match <- previous_key == "NO_MATCH"

  # Three lookups, each one only on the keys the previous lookup did not
  # resolve. match() gives the row number of the first hit, or NA.
  idx <- match(previous_key, checklist$accepted$avibase_id)

  unresolved <- is.na(idx) & !is_no_match
  idx[unresolved] <- match(
    previous_key[unresolved],
    checklist$accepted$checklist_id
  )

  unresolved <- is.na(idx) & !is_no_match
  idx[unresolved] <- match(
    tolower(stringr::str_squish(previous_key[unresolved])),
    tolower(stringr::str_squish(checklist$accepted$checklist_name))
  )

  carried <- !is.na(idx)
  retired <- is.na(idx) & !is_no_match

  # What to write for each carried row. Everything comes from the checklist
  # row the key resolved to, so the registry never holds a hand-built answer.
  seeded_id <- dplyr::case_when(
    is_no_match ~ "NO_MATCH",
    carried ~ checklist$accepted$checklist_id[idx],
    TRUE ~ NA_character_
  )
  seeded_name <- dplyr::if_else(
    carried,
    checklist$accepted$checklist_name[idx],
    NA_character_
  )
  seeded_note <- dplyr::case_when(
    is_no_match ~ paste0("carried forward from ", previous_checklist_source),
    carried ~ paste0(
      "carried forward from ",
      previous_checklist_source,
      " (answer \"",
      previous_key,
      "\" still resolves)"
    ),
    TRUE ~ paste0(
      "REVIEW: ",
      previous_checklist_source,
      " answer \"",
      previous_key,
      "\" no longer exists in ",
      new_checklist_source,
      " (split or lump) -- pick a replacement by hand"
    )
  )

  # Does the registry already hold a row for the new source and this name?
  # which(is_new) converts the positions within the new-source subset back into
  # positions in the whole registry, so the rows can be edited in place.
  new_source_positions <- which(is_new)
  match_in_new <- match(previous_rows$raw_name, registry$raw_name[is_new])
  target_row <- new_source_positions[match_in_new]

  has_existing_row <- !is.na(target_row)

  # Of the existing rows, which already carry an answer? Those are left alone:
  # a human's later decision always beats a carried-forward one.
  existing_answer <- rep(NA_character_, nrow(previous_rows))
  if (any(has_existing_row)) {
    existing_answer[has_existing_row] <- dplyr::coalesce(
      blank_to_na(registry$manual_checklist_id[target_row[has_existing_row]]),
      blank_to_na(registry$manual_checklist_name[target_row[has_existing_row]])
    )
  }

  fill_in_place <- has_existing_row & is.na(existing_answer)
  leave_alone <- has_existing_row & !is.na(existing_answer)
  append_row <- !has_existing_row

  # --- fill blank rows that are already in the registry ---
  if (any(fill_in_place)) {
    rows <- target_row[fill_in_place]
    registry$manual_checklist_id[rows] <- seeded_id[fill_in_place]
    registry$manual_checklist_name[rows] <- seeded_name[fill_in_place]
    # Keep anything already written in notes; add to it rather than replace it.
    old_notes <- blank_to_na(registry$notes[rows])
    registry$notes[rows] <- dplyr::if_else(
      is.na(old_notes),
      seeded_note[fill_in_place],
      paste0(old_notes, " | ", seeded_note[fill_in_place])
    )
    registry$date_added[rows] <- as.character(Sys.Date())
  }

  # --- append rows the registry does not have yet ---
  if (any(append_row)) {
    new_rows <- data.frame(
      raw_name = previous_rows$raw_name[append_row],
      query_name = previous_rows$query_name[append_row],
      gbif_resolved_name = previous_rows$gbif_resolved_name[append_row],
      checklist_source = new_checklist_source,
      source_files = previous_rows$source_files[append_row],
      manual_checklist_id = seeded_id[append_row],
      manual_checklist_name = seeded_name[append_row],
      notes = seeded_note[append_row],
      date_added = as.character(Sys.Date()),
      stringsAsFactors = FALSE
    )
    registry <- dplyr::bind_rows(registry, new_rows)
  }

  utils::write.csv(registry, path, row.names = FALSE, na = "")

  message(
    "taxa_seed_manual_matches_from_previous(): carried ",
    sum(fill_in_place) + sum(append_row),
    " answer(s) forward to ",
    new_checklist_source,
    " (",
    sum(append_row),
    " appended, ",
    sum(fill_in_place),
    " filled into blank rows already present). Of these: ",
    sum(carried & !leave_alone),
    " resolved in the new release, ",
    sum(is_no_match & !leave_alone),
    " carried as NO_MATCH, ",
    sum(retired & !leave_alone),
    " need a hand-picked replacement. ",
    sum(leave_alone),
    " row(s) already had an answer and were left untouched."
  )

  invisible(registry)
}

# =============================================================================
# EXAMPLE USAGE
# =============================================================================
# Run this top to bottom. Steps 1-6 are automatic. Step 7 is where a human
# opens two CSVs and fills things in. Steps 8-9 re-run with those answers in
# place and write the published file.

library(tidyverse)

source("./R/L0/4_5_aux_make_checklist_id.R")
source("./R/L0/4_harmonize_names_to_checklist.R")
source("./R/L0/4a_avilist_2026_adapter.R")

# --- 1. Load the inputs ------------------------------------------------------
# The GBIF crosswalk is unchanged -- the GBIF hop is not re-run here.
gbif_crosswalk <- read.csv("./docs/master_metanetworks_gbif_crosswalk.csv") |>
  filter(taxa_group == "bird")

# The crosswalk as published against v2025. Used twice: as the Avibase ID
# bridge in step 3, and as the "before" side of the comparison in step 6.
crosswalk_2025 <- read.csv(
  "./docs/master_metanetworks_avilist_crosswalk.csv",
  colClasses = "character"
)

avilist_2026 <- checklist_load_avilist_2026(
  "./docs/checklists/AviList-v2026-20Oct2026-extended-version.xlsx"
)

# --- 2. Match every MetaNetworks name against v2026 --------------------------
# Tiers 1 and 2 (direct, then via the GBIF-accepted name), exactly as before.
crosswalk_2026 <- taxa_build_checklist_crosswalk(
  gbif_crosswalk = gbif_crosswalk,
  checklist = avilist_2026,
  checklist_source = "avilist_2026"
)

# --- 3. Tier 3: resolve the leftovers by Avibase ID --------------------------
# This is the step that finds the renamed genera. Without it, every
# Emberiza / Troglodytes / Basileuterus name goes to manual review.
crosswalk_2026 <- taxa_carry_forward_avibase_ids(
  checklist_crosswalk = crosswalk_2026,
  previous_crosswalk = crosswalk_2025,
  checklist = avilist_2026
)

# --- 4. Carry the v2025 hand-entered matches forward -------------------------
# Best done BEFORE exporting the review template in step 5, so names already
# settled for v2025 are not flagged again for v2026. If step 5 has already run
# and left blank v2026 rows behind, the seeder fills those rows in place rather
# than appending a second row for the same name, so running it afterwards is
# safe and needs no hand cleanup.
taxa_seed_manual_matches_from_previous(
  path = "./R/L0/4_checklist_manual_matches.csv",
  previous_checklist_source = "avilist_2025",
  new_checklist_source = "avilist_2026",
  checklist = avilist_2026
)

crosswalk_2026 <- taxa_apply_checklist_manual_matches(
  crosswalk_2026,
  avilist_2026,
  "avilist_2026",
  "./R/L0/4_checklist_manual_matches.csv"
)

# --- 5. Flag whatever is still unmatched -------------------------------------
taxa <- checklist_load_taxa_sources(
  "./R/L0/3aux_clean_data_taxonomy_taxa_sources.csv"
)

taxa_export_checklist_review_template(
  crosswalk_2026,
  "avilist_2026",
  "./R/L0/4_checklist_manual_matches.csv",
  taxa = taxa
)

# --- 6. Compare v2025 against v2026 ------------------------------------------
# A name can match v2026 cleanly and still have changed meaning, so matching
# is not the same as being correct. This is the step that catches that.
avilist_changes <- checklist_load_avilist_changes(
  "./docs/checklists/AviList-v2026-20Oct2026-extended-version.xlsx"
)

reconciliation <- taxa_reconcile_checklist_versions(
  old_crosswalk = crosswalk_2025,
  new_crosswalk = taxa_checklist_published_crosswalk(crosswalk_2026),
  checklist = avilist_2026,
  changes = checklist_changes_by_old_name(avilist_changes)
)

write.csv(
  reconciliation,
  "./docs/avilistversion_reconciliation_2025_2026.csv",
  row.names = FALSE,
  na = ""
)

# --- 7. HUMAN STEP -----------------------------------------------------------
# Open checklist_version_reconciliation_2025_2026.csv and filter to
# action_needed == TRUE. For each row decide whether the new match is right.
# The concept_changed rows are the important ones: the name is the same but
# the taxon it names is narrower or broader than it was. Ask whether the
# interaction records behind that name were recorded for the old concept.
# Record any correction in 4_checklist_manual_matches.csv against
# checklist_source "avilist_2026", then re-run steps 4, 6, 8 and 9.

# --- 8. Publish ---------------------------------------------------------------
published_2026 <- taxa_checklist_published_crosswalk(crosswalk_2026)

write.csv(
  published_2026,
  "./docs/master_metanetworks_avilist2026_crosswalk.csv",
  row.names = FALSE,
  na = ""
)

# --- 9. Keep the v2025 file ----------------------------------------------------
# Do not overwrite master_metanetworks_avilist_crosswalk.csv. Anything already
# analysed against v2025 needs that file to stay reproducible, and the next
# release will need it as its own Avibase ID bridge.
