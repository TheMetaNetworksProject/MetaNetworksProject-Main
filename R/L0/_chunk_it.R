# TITLE:            chunk_it.R -- write and read a data frame in fixed-size chunks
# PROJECT:          The MetaNetworks Project
# AUTHORS:          Kelly
# COLLABORATORS:    Pat Bills, Phoebe Zarnetske
# DATA INPUT:       chunk_it(): any data frame held in memory.
#                   load_chunk(): a set of chunk files on disk (.rds or .csv) written by chunk_it().
# DATA OUTPUT:      chunk_it(): one file per chunk, named <stem>_chunk01.<ext>, <stem>_chunk02.<ext>, ...
#                   load_chunk(): a single data frame holding all chunks stacked back together.
# DATE:             initiated: 16 December 2026
# OVERVIEW:         Large data frames are awkward to store and to move around as one file. These two
#                   functions split a data frame into a set of smaller files and read it back again.
#                   chunk_it() writes the chunks; load_chunk() finds them and rebinds them into one
#                   data frame. Both take the SAME path, e.g. "data/taxa.rds" -- that path is a
#                   template, not a file that exists on disk. The file extension in the path decides
#                   the format: ".rds" writes/reads RDS, anything else is treated as CSV.
# REQUIRES:         Base R only (tools is part of base R and does not need installing).
# NOTES:            Chunks are numbered with leading zeros so that an alphabetical file listing is
#                   also the correct row order. The destination folder must already exist.

# ---- chunk_it() --------------------------------------------------------------
# Splits a data frame by row and writes each block to its own file.
#
#   data        data frame to write out
#   path        template path, e.g. "data/taxa.rds" or "data/taxa.csv". The extension sets the format
#   chunk_size  maximum number of rows per file (default 25,000)
#
# Returns the vector of file paths that were written.

chunk_it <- function(data, path, chunk_size = 25000) {
  # How many files are needed, and which chunk each row belongs to.
  # ceiling() rounds up so the final chunk holds whatever rows are left over.
  n_chunks <- ceiling(nrow(data) / chunk_size)
  chunk_id <- rep(seq_len(n_chunks), each = chunk_size, length.out = nrow(data))

  # Take the path apart so the chunk number can be inserted before the extension:
  # "data/taxa.rds" -> "data/taxa_chunk01.rds", "data/taxa_chunk02.rds", ...
  extension <- tolower(tools::file_ext(path))
  stem <- tools::file_path_sans_ext(path)

  # Pad the chunk numbers to a fixed width (01, 02 ... or 001, 002 ... for 100+ chunks)
  # so the files sort into the right order when they are listed later.
  width <- nchar(as.character(n_chunks))
  number <- formatC(seq_len(n_chunks), width = width, flag = "0")
  paths <- paste0(stem, "_chunk", number, ".", extension)

  for (i in seq_len(n_chunks)) {
    chunk <- data[chunk_id == i, , drop = FALSE]
    if (extension == "rds") {
      saveRDS(chunk, paths[i])
    } else {
      write.csv(chunk, paths[i], row.names = FALSE)
    }
  }

  paths
}


# ---- load_chunk() ------------------------------------------------------------
# Finds the chunk files matching a path template and stacks them into one data frame.
#
#   path  the SAME template path given to chunk_it(), e.g. "data/taxa.rds"
#
# Returns a single data frame with the chunks rebound in chunk-number order.

load_chunk <- function(path) {
  extension <- tolower(tools::file_ext(path))
  folder <- dirname(path)
  stem <- basename(tools::file_path_sans_ext(path))

  # Match only files written by chunk_it() for this stem and format:
  # the stem, then "_chunk", then digits, then the extension, and nothing else.
  pattern <- paste0("^", stem, "_chunk[0-9]+\\.", extension, "$")
  files <- sort(list.files(folder, pattern = pattern, full.names = TRUE))

  chunks <- lapply(files, function(file) {
    if (extension == "rds") readRDS(file) else read.csv(file)
  })

  do.call(rbind, chunks)
}
