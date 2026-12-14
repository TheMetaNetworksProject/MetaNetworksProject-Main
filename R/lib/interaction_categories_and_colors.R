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

  # Color per category (Okabe-Ito-based, colorblind safe)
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

  category_order <- names(category_palette)
  interaction_categories$category <- factor(interaction_categories$category,
                                            levels = category_order)

  interaction_categories$category_color <-
    unname(category_palette[as.character(interaction_categories$category)])

  return(interaction_categories)
}

interaction_categories <- generate_interaction_table()
