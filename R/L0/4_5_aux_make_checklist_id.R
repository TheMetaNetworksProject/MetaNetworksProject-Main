# TITLE:            aux_checklist_identifiers.R
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly Kapsar, Phoebe Zarnetske, Lucas Mansfield, Jenna Baljunas,
#                   Minyoung Lee, Patrick Bills
# COLLABORATORS:
# DATA INPUT:       none -- function definitions only
# DATA OUTPUT:      none -- function definitions only
# DATE:             initiated: 11 December 2026
# OVERVIEW:         The two steps that turn an AviList row into a taxon
#                   identifier -- normalizing the workbook's blanks, then
#                   minting the id from what survives -- shared by every script
#                   that needs to key on one.
#
#                   Avibase IDs are circumscription IDs -- a rename keeps one, a
#                   split or lump replaces it -- so they are the only safe thing
#                   to join on across AviList releases. AviList publishes them
#                   at species and subspecies rank only, so checklist_id carries
#                   a minted "avilist:<rank>:<name>" above species while
#                   avibase_id stays NA there. checklist_id is therefore the
#                   only identifier populated at every rank, and what anything
#                   downstream should join on.
#
#                   These live in their own file because two scripts mint the
#                   same ids from the same workbook:
#                   4_harmonize_names_to_checklist.R, building the crosswalk,
#                   and 5_generate_avilist_regions.R, keying AviList rows to
#                   join that crosswalk back on. An id built one way in one
#                   script and another way in the other would differ by a space
#                   or a capital and silently fail to join above species rank.
# REQUIRES:         dplyr.
# NOTES:            AviList column names changed in v2026 ("SCIENTIFIC NAME",
#                   "RANK", "AVIBASE ID"). The derivations below take values,
#                   not column names, so they are unaffected; the callers that
#                   read the workbook are the ones that need updating.

# Normalizes the workbook's several spellings of "nothing here" to NA. AviList
# leaves a cell blank, "n/a" or the literal string "NA" more or less
# interchangeably, and readxl returns all three as text under col_types =
# "text", so every column read off the workbook needs this before it is
# compared, joined on, or tested with is.na().
#
# This is what empties the AVIBASE ID column above species rank, where AviList
# writes "n/a" rather than leaving the cell blank -- checklist_mint_id() below
# depends on that being a true NA.
checklist_clean_blank <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "n/a", "N/A", "NA")] <- NA_character_
  x
}

# The universal taxon key: the real Avibase id where there is one, a minted
# surrogate above species. avibase_id stays NA there, so nothing invented is
# ever passed off as an Avibase id. Inputs must already be normalized -- name
# whitespace-squished, rank lowercased -- or two callers will mint ids that
# differ by a space or a capital and never join.
checklist_mint_id <- function(avibase_id, checklist_rank, checklist_name) {
  dplyr::coalesce(
    avibase_id,
    paste0("avilist:", checklist_rank, ":", checklist_name)
  )
}
