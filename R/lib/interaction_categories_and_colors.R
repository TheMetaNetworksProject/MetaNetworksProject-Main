generate_interaction_table <- function(){
  interaction_categories <- data.frame(
    interaction = c(
      "predation",
      "mobbing",
      "competition",
      "facilitation", "facilitation-mixed flocking", "facilitation-comigration",
      "facilitation-feeding/foraging", "communal nesting", "communal roosting",
      "commensalism", "commensalism-scavenge", "commensalism-chick adoption",
      "commensalism-call mimicry",
      "kleptoparasitism", "brood parasitism", "nest takeover",
      "amensalism",
      "co-occur", "hybridization", "copulation", "courtship", "play", "accidental killing"
    ),
    category = c(
      "Trophic", "Mobbing", "Competition",
      rep("Facilitation", 6), rep("Commensalism", 4), rep("Parasitism", 3),
      "Amenalism", rep("Other", 6)
    ),
    stringsAsFactors = FALSE
  )

  # Base color per category (Okabe-Ito-based, colorblind safe)
  category_palette <- c(
    "Trophic"      = "#D55E00",
    "Mobbing"      = "#CC79A7",
    "Competition"  = "#0072B2",
    "Facilitation" = "#009E73",
    "Commensalism" = "#E69F00",
    "Parasitism"   = "#000000",
    "Amenalism"    = "#999999",
    "Other"        = "#F0E442"
  )

  # Make n shades of a base color: the base itself first, then alternating
  # darker / lighter steps. `step` controls how far each shade moves.
  make_shades <- function(base, n, step = 0.18) {
    if (n == 1) return(base)
    # ramp: black -> base -> white
    ramp <- colorRampPalette(c("black", base, "white"))(201)
    mid  <- 101                              # index of the base color
    offsets <- c(0, rep(seq_len(ceiling((n - 1) / 2)), each = 2) * c(-1, 1))
    offsets <- offsets[seq_len(n)]
    idx <- pmin(pmax(mid + round(offsets * step * 100), 1), 201)
    ramp[idx]
  }

  category_order <- names(category_palette)
  interaction_categories$category <- factor(interaction_categories$category,
                                            levels = category_order)

  interaction_categories$category_color <-
    unname(category_palette[as.character(interaction_categories$category)])

  # Sub-shades within each category
  interaction_categories$color <- NA_character_
  for (cat in category_order) {
    rows <- which(interaction_categories$category == cat)
    n_cat <- length(rows)
    # tighter spread for categories with many subtypes so shades stay in family
    step <- if (n_cat > 3) 0.12 else 0.18
    interaction_categories$color[rows] <-
      make_shades(category_palette[[cat]], n_cat, step = step)
  }

  return(interaction_categories)
}

interaction_categories <- generate_interaction_table()
