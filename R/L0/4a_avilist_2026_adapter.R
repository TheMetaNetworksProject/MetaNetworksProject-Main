# TITLE:            4a_avilist_2026_adapter.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       AviList-v2026-20Oct2026-extended-version.xlsx, from avilist.org.
# DATA OUTPUT:      None. This file only defines functions.
# DATE:             initiated: 14 December 2026
#
# OVERVIEW:         Defines one new checklist adapter,
#                   checklist_load_avilist_2026(), for the October 2026 AviList
#                   release. It is the v2026 counterpart to
#                   checklist_load_avilist() in 4_harmonize_names_to_checklist.R
#                   and returns the same $accepted / $synonyms shape, so every
#                   function in that script works on it unchanged.
#
#                   WHY A SECOND ADAPTER INSTEAD OF AN EDIT: AviList v2026
#                   renamed almost every column in the workbook. Rather than
#                   teach one function both spellings, the project's adapter
#                   contract says a new source is a new function. Keeping the
#                   two side by side also means the v2025 crosswalk can still
#                   be rebuilt exactly as published, which a reviewer may ask
#                   for.
#
#                   THREE BEHAVIOUR DIFFERENCES TO KNOW ABOUT:
#                     1. v2026 fills in an English name at order and family
#                        rank (45 and 250 rows); v2025 left those blank and
#                        kept family English names in their own column. So
#                        checklist_common_name is now populated above species.
#                        This affects nothing that joins -- it is a label only.
#                     2. v2026 adds a "v2026 CHANGES" column: a short note on
#                        each row that moved ("split", "lump", "Scientific name
#                        change (Genus)", and so on), filled in on 357 of 33,698
#                        rows. This adapter carries it through as
#                        checklist_change_note, because it tells a reviewer in
#                        one glance why a name moved.
#                     3. This adapter carries the "SPECIES CODE CORNELL LAB"
#                        column through as checklist_cornell_code, for joining
#                        out to eBird, BBS and Birds of the World. The v2025
#                        adapter emits the column as all-NA so the two shapes
#                        still match; see checklist_load_avilist().
#
# REQUIRES:         4_harmonize_names_to_checklist.R must be sourced first --
#                   this file uses checklist_blank_finer_ranks() from it.
#                   ./R/L0/4_5_aux_make_checklist_id.R for
#                   checklist_clean_blank() and checklist_mint_id().
#                   dplyr, stringr, readxl.
#
# NOTES:            Row counts in v2026, for reference: 45 order, 250 family,
#                   2,379 genus, 11,172 species, 19,852 subspecies.
#                   Avibase IDs are still published at species and subspecies
#                   rank only, so checklist_id still carries a minted
#                   "avilist:<rank>:<name>" above species.
#                   checklist_cornell_code is narrower still: species rank
#                   only, NA everywhere else, subspecies included.

# ---- 1. The v2026 adapter ---------------------------------------------------

# Reads the AviList v2026 extended workbook and returns it in the shape every
# other function in this project expects:
#   $accepted  one row per recognized taxon
#   $synonyms  NULL -- AviList ships no synonym table, in any release
#
# Arguments:
#   path         file path to the v2026 .xlsx
#   sheet        name of the sheet holding the checklist
#   rank_filter  which ranks to keep; set to NULL to keep all of them
checklist_load_avilist_2026 <- function(
  path,
  sheet = "AviList v2026",
  rank_filter = c("order", "family", "genus", "species", "subspecies")
) {
  # Read every cell as text. Reading as text stops readxl from guessing that
  # a column of digits is a number, which would mangle IDs and sequence values.
  avilist <- readxl::read_excel(path, sheet = sheet, col_types = "text")

  # Stop early and say exactly what is wrong if the workbook is not the one
  # this adapter was written for. A clear error here is much easier to debug
  # than a crosswalk full of NAs further down the pipeline.
  required_cols <- c(
    "SCIENTIFIC NAME",
    "ENGLISH NAME: AVILIST",
    "RANK",
    "ORDER",
    "FAMILY",
    "AVIBASE ID",
    "SPECIES CODE CORNELL LAB"
  )
  missing_cols <- setdiff(required_cols, names(avilist))
  if (length(missing_cols) > 0) {
    stop(
      "checklist_load_avilist_2026(): ",
      path,
      " sheet \"",
      sheet,
      "\" has no column(s): ",
      paste(missing_cols, collapse = ", "),
      ". Those are the AviList v2026 spellings (uppercase, with spaces). If ",
      "this file is the v2025 release, use checklist_load_avilist() instead.",
      call. = FALSE
    )
  }

  # Squish collapses runs of spaces and trims the ends, so "Turdus  migratorius"
  # and "Turdus migratorius " both become "Turdus migratorius".
  checklist_name <- stringr::str_squish(avilist[["SCIENTIFIC NAME"]])
  checklist_rank <- tolower(trimws(avilist[["RANK"]]))

  # Blank out anything in the ID column that is not a real Avibase ID. AviList
  # publishes IDs at species and subspecies rank only, so this comes back NA
  # on every order, family and genus row.
  avibase_id <- checklist_clean_blank(avilist[["AVIBASE ID"]])

  # The "v2026 CHANGES" column is new in this release and is not guaranteed to
  # be present in a future one, so read it only if it is there.
  change_note <- if ("v2026 CHANGES" %in% names(avilist)) {
    stringr::str_squish(avilist[["v2026 CHANGES"]])
  } else {
    NA_character_
  }

  accepted <- data.frame(
    avibase_id = avibase_id,
    # The join key for the rest of the pipeline: the real Avibase ID where
    # AviList publishes one, and a minted "avilist:<rank>:<name>" above
    # species. avibase_id itself stays NA above species, so nothing invented
    # is ever passed off as a real Avibase ID.
    checklist_id = checklist_mint_id(
      avibase_id,
      checklist_rank,
      checklist_name
    ),
    checklist_name = checklist_name,
    # AviList's English name. Unlike v2025 this is filled in at order and
    # family rank too, so do not treat a non-blank value here as proof that
    # the row is a species.
    checklist_common_name = stringr::str_squish(
      avilist[["ENGLISH NAME: AVILIST"]]
    ),
    # The eBird/Clements species code from the Cornell Lab ("amerob",
    # "norcar"), for joining out to eBird, BBS and Birds of the World.
    checklist_cornell_code = checklist_clean_blank(avilist[[
      "SPECIES CODE CORNELL LAB"
    ]]),
    checklist_rank = checklist_rank,
    # AviList does not publish these three ranks at all; they are kept so the
    # column layout matches checklist_load_avilist() exactly.
    kingdom = NA_character_,
    phylum = NA_character_,
    class = NA_character_,
    order = stringr::str_squish(avilist[["ORDER"]]),
    family = stringr::str_squish(avilist[["FAMILY"]]),
    # First word of the scientific name.
    genus = stringr::word(checklist_name, 1),
    # First two words of the scientific name. On a subspecies row that is the
    # parent binomial; on a species row it is the name itself; on a one-word
    # name (genus, family, order) word() returns NA.
    species = stringr::word(checklist_name, 1, 2),
    # The release note for this row, where there is one. Review aid only --
    # nothing joins on it.
    checklist_change_note = change_note,
    stringsAsFactors = FALSE
  )

  # genus and species above were derived by chopping up the name, which is
  # nonsense on a higher-rank row: without this, the Struthionidae family row
  # would claim genus = "Struthionidae".
  accepted <- checklist_blank_finer_ranks(accepted)

  # Keep only the ranks the caller asked for.
  if (!is.null(rank_filter)) {
    accepted <- accepted[accepted$checklist_rank %in% rank_filter, ]
  }

  # Drop rows with no name at all; they can never match anything.
  accepted <- accepted[
    !is.na(accepted$checklist_name) & accepted$checklist_name != "",
  ]

  # checklist_match_exact() matches on name and takes the first hit, so two
  # rows sharing a name would make the match silently arbitrary. There are no
  # duplicates in v2026 as published, but check anyway in case of an errata.
  if (any(duplicated(accepted$checklist_name))) {
    warning(
      "checklist_load_avilist_2026(): duplicate checklist_name values -- ",
      "checklist_match_exact() will use the first match only."
    )
  }

  list(accepted = accepted, synonyms = NULL)
}
