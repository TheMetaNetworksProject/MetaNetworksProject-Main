#This script provides the data formatting and cleaning needed to produce the figures that appear in the paper from the North American Avian Interaction Databse
#This script has little annotating information, as the same code is present in 7_figure_processing_vignette.qmd
#Vignette 7 contains a walkthrough of the process, with explanations of the logic and explanations of intermediate outputs.
#This script exists so it can be sourced by the final vignette, 8_summary_vignette.qmd

# --------------------------------------------------------------------
# Libraries and data
# --------------------------------------------------------------------

library(tidyverse)
library(stringr)
library(clootl)
library(ggtree)
library(ggplot2)
library(ggnewscale)
library(igraph)
library(ggraph)
library(cowplot)

source(here::here("./R/L0/_chunk_it.R"))

inter_NA <- load_chunk(here::here(
  "../MetaNetworksProject-Working/L1/avian_metanetwork_canada_ak_conus_avilist2026_wide.csv"
)) #NA avian interaction data

# --------------------------------------------------------------------
# Interaction color scheme and ordering
# --------------------------------------------------------------------
#Load in from separate script
source(here::here("./R/lib/interaction_categories_and_colors.R"))

# --------------------------------------------------------------------
# Slimming dataset
# --------------------------------------------------------------------

inter_NA_slim <- inter_NA %>%
  rowwise() %>%
  mutate(
    #Create columns of the species pairs in alphabetical order
    sp_min = min(taxa1_avilist_checklist_id, taxa2_avilist_checklist_id),
    sp_max = max(taxa1_avilist_checklist_id, taxa2_avilist_checklist_id),
    #Check if order is swapped
    swapped = taxa1_avilist_checklist_id > taxa2_avilist_checklist_id,
    #Normalize effects based on alphabetical order. effect_on_tx2 is the effect
    #taxa1 has ON taxa2, and effect_on_tx1 the effect taxa2 has ON taxa1.
    eff_min_on_max = if_else(swapped, effect_on_tx1, effect_on_tx2),
    eff_max_on_min = if_else(swapped, effect_on_tx2, effect_on_tx1)
  ) %>%
  ungroup() %>%
  #Remove duplicates based on normalized columns
  distinct(
    sp_min,
    sp_max,
    interaction,
    eff_min_on_max,
    eff_max_on_min,
    .keep_all = TRUE
  ) %>%
  #Delete the helper columns
  select(-sp_min, -sp_max, -swapped, -eff_min_on_max, -eff_max_on_min)


# --------------------------------------------------------------------
# Distribution figure data processing (no plot function for this fig)
# --------------------------------------------------------------------

type_summ <- inter_NA %>%
  group_by(interaction) %>%
  summarize(total = n()) %>%
  left_join(interaction_categories, by = "interaction") %>%
  arrange(category, desc(total))

#Repeat for slim dataset
type_summ_slim <- inter_NA_slim %>%
  group_by(interaction) %>%
  summarize(unique = n()) %>%
  left_join(interaction_categories, by = "interaction") %>%
  arrange(category, desc(unique))


#Join to have total and unique for each type
type_summ_total <- merge(type_summ, type_summ_slim, sort = FALSE)
type_summ_total$interaction <- factor(
  type_summ_total$interaction,
  levels = rev(type_summ_total$interaction)
)
# --------------------------------------------------------------------
# Phylogeny figure data processing, tree generation, and plot function
# --------------------------------------------------------------------

#load in avilist checklist for attaching families and IDs. "" is read as NA so
#the crosswalk's blank cells behave as missing: without it,
#plot_phylo_combined's filter(!is.na(checklist_family)) lets blank-family rows
#through and draws a ring segment for them.
checklist <- read.csv(
  here::here(
    "./docs/master_metanetworks_avilist2026_crosswalk_with_regions.csv"
  ),
  na.strings = c("NA", "")
)

inter_NA_trim <- inter_NA_slim %>%
  #Drop anything that is not a species or a subspecies (genera, families,
  #orders, hybrids and unidentified taxa have no tip on the tree)
  filter(
    taxa1_avilist_rank %in% c("species", "subspecies"),
    taxa2_avilist_rank %in% c("species", "subspecies")
  ) %>%
  #Collapse all to species level (simplifying subspecies)
  mutate(
    taxa1_avilist_scientific_name = word(taxa1_avilist_scientific_name, 1, 2),
    taxa2_avilist_scientific_name = word(taxa2_avilist_scientific_name, 1, 2)
  ) %>%
  #reassign the IDs and the common name for the new level. The common name has
  #to be refreshed too: a row collapsed from a subspecies still carries the
  #subspecies' common name, which AviList leaves blank below species rank.
  select(
    -taxa1_avilist_checklist_id,
    -taxa2_avilist_checklist_id,
    -taxa1_avilist_avibase_id,
    -taxa2_avilist_avibase_id,
    -taxa1_avilist_common_name,
    -taxa2_avilist_common_name
  ) %>%
  left_join(
    checklist %>%
      select(
        checklist_name,
        checklist_common_name,
        checklist_id,
        avibase_id
      ) %>%
      rename(
        taxa1_avilist_scientific_name = checklist_name,
        taxa1_avilist_common_name = checklist_common_name,
        taxa1_avilist_checklist_id = checklist_id,
        taxa1_avilist_avibase_id = avibase_id
      ) %>%
      distinct(),
    by = "taxa1_avilist_scientific_name"
  ) %>%
  left_join(
    checklist %>%
      select(
        checklist_name,
        checklist_common_name,
        checklist_id,
        avibase_id
      ) %>%
      rename(
        taxa2_avilist_scientific_name = checklist_name,
        taxa2_avilist_common_name = checklist_common_name,
        taxa2_avilist_checklist_id = checklist_id,
        taxa2_avilist_avibase_id = avibase_id
      ) %>%
      distinct(),
    by = "taxa2_avilist_scientific_name"
  ) %>%
  #Remove self interactions
  filter(taxa1_avilist_checklist_id != taxa2_avilist_checklist_id)

inter_NA_clean <- inter_NA_trim %>%
  rowwise() %>% #This removes duplicate interactions (same sp pair and int type)
  mutate(
    #by creating columns of the species pairs in alphabetical order
    sp_min = min(taxa1_avilist_checklist_id, taxa2_avilist_checklist_id),
    sp_max = max(taxa1_avilist_checklist_id, taxa2_avilist_checklist_id)
  ) %>%
  ungroup() %>%
  distinct(sp_min, sp_max, interaction, .keep_all = TRUE) %>% #removing duplicates
  select(-sp_min, -sp_max) %>% #and deleting the helper columns
  select(
    taxa1_avilist_common_name,
    taxa1_avilist_scientific_name,
    taxa2_avilist_common_name,
    taxa2_avilist_scientific_name,
    taxa1_avilist_checklist_id,
    taxa2_avilist_checklist_id,
    interaction,
    both_taxa_focal
  )

inter_NA_flip <- inter_NA_clean %>%
  rename(
    temp_sp1_com = .data[["taxa2_avilist_common_name"]],
    temp_sp2_com = .data[["taxa1_avilist_common_name"]],
    temp_sp1_avi = .data[["taxa2_avilist_scientific_name"]],
    temp_sp2_avi = .data[["taxa1_avilist_scientific_name"]],
    temp_sp1_id = .data[["taxa2_avilist_checklist_id"]],
    temp_sp2_id = .data[["taxa1_avilist_checklist_id"]]
  ) %>%
  rename(
    taxa1_avilist_common_name = temp_sp1_com,
    taxa2_avilist_common_name = temp_sp2_com,
    taxa1_avilist_scientific_name = temp_sp1_avi,
    taxa2_avilist_scientific_name = temp_sp2_avi,
    taxa1_avilist_checklist_id = temp_sp1_id,
    taxa2_avilist_checklist_id = temp_sp2_id
  )

inter_NA_full <- dplyr::union(inter_NA_clean, inter_NA_flip)

taxa_fix <- c(
  "Camptostoma flaviventre" = "Camptostoma obsoletum",
  "Icterus bullockiorum" = "Icterus bullockii",
  "Nannus hiemalis" = "Troglodytes hiemalis",
  "Nannus pacificus" = "Troglodytes pacificus",
  "Nannus troglodytes" = "Troglodytes troglodytes",
  "Pica nuttallii" = "Pica nuttalli",
  "Ramphocelus bresilia" = "Ramphocelus bresilius",
  "Schoeniclus schoeniclus" = "Emberiza schoeniclus",
  "Cistothorus paludicola" = "Cistothorus palustris",
  "Tringa inornata" = "Tringa semipalmata"
)

inter_NA_phylo <- inter_NA_full %>%
  count(checklist_id = taxa1_avilist_checklist_id, name = "n_int") %>%
  left_join(
    inter_NA_full %>%
      group_by(taxa1_avilist_checklist_id) %>%
      summarize(n_type = n_distinct(interaction), .groups = "drop") %>%
      rename(checklist_id = taxa1_avilist_checklist_id),
    by = "checklist_id"
  ) %>%
  left_join(
    checklist %>%
      select(
        checklist_id,
        checklist_name,
        checklist_common_name,
        checklist_family
      ) %>%
      distinct(),
    by = "checklist_id"
  ) %>%
  mutate(
    checklist_name = recode(
      checklist_name,
      !!!taxa_fix,
      .default = checklist_name
    )
  )

#same per-species summary, restricted to the focal species. The focal list from
#6_generate_focal_species_list.R, not the crosswalk's regional flag on its own:
#the focal list also drops the manually excluded species, so this matches the
#dataset 7_subset_data_for_avian_data_paper.R built.
focal_species <- read.csv(here::here("./R/L0/6_focal_species.csv"))

inter_NAONLY_phylo <- inter_NA_phylo %>%
  filter(checklist_id %in% focal_species$checklist_id)


NA_tree <- extractTree(
  species = inter_NA_phylo$checklist_name,
  label_type = "scientific",
  taxonomy_year = 2025
)
NAONLY_tree <- extractTree(
  species = inter_NAONLY_phylo$checklist_name,
  label_type = "scientific",
  taxonomy_year = 2025
)

plot_phylo_combined <- function(
  tree, #input data
  data, #input tree
  value_col = "n_int", #value to summarize per family
  legend_title = "Mean interactions\nper species",
  scale_trans = c("log10", "sqrt", "identity"), #transformation to legend bar
  legend_ticks, #numbers ticked on legend bar
  number_all = FALSE, #when true, all families labelled with numbers
  label_size = 5,
  label_dist = 0.14,
  key_text_size = 3.5
) {
  scale_trans <- match.arg(scale_trans)

  #----- Fixed layout constants ------------------------------------------------
  ring_width <- 0.07
  ring_gap <- 0.02
  n_arc <- 12
  plot_lim <- 1.6
  key_row_h <- 0.055
  key_col_w <- 0.60
  palette <- viridisLite::plasma(6, end = 0.8, direction = -1)
  leg <- list(x = 0.3, y = -0.28, w = 0.8, h = 0.05)

  #----- One row per species ---------------------------------------------------
  plot_data <- data %>%
    rename(label = checklist_name) %>%
    distinct(label, .keep_all = TRUE)

  #----- Family stats ----------------------------------------------------------
  fam_stats <- plot_data %>%
    filter(!is.na(checklist_family)) %>%
    group_by(checklist_family) %>%
    summarise(
      n_species = n(),
      fam_mean = mean(.data[[value_col]], na.rm = TRUE),
      .groups = "drop"
    )

  top_fams <- slice_max(
    fam_stats,
    n_species,
    n = 40,
    with_ties = FALSE
  )$checklist_family

  #----- Tree geometry ---------------------------------------------------------
  td <- ggtree(tree)$data %>%
    left_join(plot_data %>% select(label, checklist_family), by = "label")
  n_tips <- length(tree$tip.label)
  x_max <- max(td$x)
  to_angle <- function(y) 2 * pi * y / (n_tips + 1)

  #----- Tips with no family (leave gaps in the ring) --------------------------
  unassigned <- td %>%
    filter(isTip) %>%
    arrange(y) %>%
    mutate(
      prev_family = lag(checklist_family),
      next_family = lead(checklist_family)
    ) %>%
    filter(is.na(checklist_family)) %>%
    transmute(
      label,
      tip_index = y,
      reason = ifelse(
        label %in% plot_data$label,
        "family is NA in data",
        "tip not in data"
      ),
      between_families = paste(prev_family, "|", next_family)
    )
  if (nrow(unassigned) > 0) {
    message(
      nrow(unassigned),
      " tip(s) have no family ring segment (see ",
      "attr(<plot>, \"unassigned_tips\")):\n",
      paste0(
        "  ",
        unassigned$label,
        " [",
        unassigned$reason,
        "] between ",
        unassigned$between_families,
        collapse = "\n"
      )
    )
  }

  #----- Branches --------------------------------------------------------------
  parents <- td %>% select(node, x_par = x, y_par = y)
  edges <- td %>%
    filter(parent != node) %>%
    select(node, parent, x, y) %>%
    left_join(parents, by = c("parent" = "node"))

  paths <- bind_rows(
    edges %>%
      tidyr::crossing(t = seq(0, 1, length.out = n_arc)) %>%
      mutate(r = x_par, yy = y_par + t * (y - y_par), ord = t),
    edges %>% mutate(r = x, yy = y, ord = 2)
  ) %>%
    arrange(node, ord) %>%
    mutate(px = r * cos(to_angle(yy)), py = r * sin(to_angle(yy)))

  #----- Family ring and label anchors -----------------------------------------
  r_in <- x_max * (1 + ring_gap)
  r_out <- x_max * (1 + ring_gap + ring_width)
  r_lab <- r_out * (1 + label_dist)

  fam_ext <- td %>%
    filter(isTip, !is.na(checklist_family)) %>%
    inner_join(fam_stats, by = "checklist_family") %>%
    group_by(checklist_family, fam_mean) %>%
    summarise(y0 = min(y) - 0.5, y1 = max(y) + 0.5, .groups = "drop") %>%
    arrange(y0) %>%
    mutate(
      name = trimws(sub("\\s*\\(.*$", "", checklist_family)),
      num = row_number(),
      lab = if (number_all) {
        as.character(num)
      } else {
        ifelse(checklist_family %in% top_fams, name, NA_character_)
      },
      ang = to_angle((y0 + y1) / 2),
      ax = r_out * cos(ang),
      ay = r_out * sin(ang),
      cx = r_lab * cos(ang) - ax,
      cy = r_lab * sin(ang) - ay,
      hj = (1 - cos(ang)) / 2
    )

  fam_lab <- filter(fam_ext, !is.na(lab))

  ring_df <- bind_rows(lapply(seq_len(nrow(fam_ext)), function(i) {
    ys <- seq(fam_ext$y0[i], fam_ext$y1[i], length.out = 40)
    th <- to_angle(c(ys, rev(ys)))
    r <- c(rep(r_out, 40), rep(r_in, 40))
    data.frame(
      checklist_family = fam_ext$checklist_family[i],
      fam_mean = fam_ext$fam_mean[i],
      x = r * cos(th),
      y = r * sin(th)
    )
  }))

  # ---- Color legend ----------------------------------------------------------
  lims <- range(fam_ext$fam_mean)
  fwd <- switch(scale_trans, log10 = log10, sqrt = sqrt, identity = identity)
  inv <- switch(
    scale_trans,
    log10 = function(z) 10^z,
    sqrt = function(z) z^2,
    identity = identity
  )

  bw <- leg$w * x_max
  bh <- leg$h * x_max
  x0 <- leg$x * x_max - bw / 2
  yc <- leg$y * x_max
  pos <- function(v) x0 + (fwd(v) - fwd(lims[1])) / diff(fwd(lims)) * bw

  n_bar <- 200
  bar_df <- data.frame(
    v = inv(seq(fwd(lims[1]), fwd(lims[2]), length.out = n_bar))
  )
  bar_df$x <- pos(bar_df$v)

  interior <- sort(unique(legend_ticks))
  interior <- interior[interior > lims[1] & interior < lims[2]]
  min_gap <- 0.10 * bw
  ok <- (pos(interior) - pos(lims[1]) >= min_gap) &
    (pos(lims[2]) - pos(interior) >= min_gap)

  ticks <- data.frame(v = c(lims[1], interior[ok], lims[2]))
  ticks$x <- pos(ticks$v)
  ticks$label <- vapply(
    ticks$v,
    function(v) format(signif(v, 3), trim = TRUE),
    ""
  )

  legend_layers <- list(
    geom_tile(
      data = bar_df,
      aes(x = x, y = yc, fill = v),
      width = bw / n_bar * 1.05,
      height = bh
    ),
    geom_segment(
      data = ticks,
      aes(x = x, xend = x, y = yc - bh / 2, yend = yc - bh / 2 - 0.02 * x_max),
      linewidth = 0.4
    ),
    geom_text(
      data = ticks,
      aes(x = x, y = yc - bh / 2 - 0.05 * x_max, label = label),
      size = 5,
      vjust = 1
    ),
    annotate(
      "text",
      x = x0 + bw / 2,
      y = yc + bh / 2 + 0.025 * x_max,
      label = legend_title,
      size = 6,
      vjust = 0,
      lineheight = 0.9
    )
  )

  # ---- Family key (table beneath the tree; only when number_all = TRUE) -------
  x_left <- -plot_lim * x_max
  x_right <- plot_lim * x_max
  y_top <- plot_lim * x_max
  y_bottom <- -plot_lim * x_max
  key_layers <- list()

  if (number_all) {
    rh <- key_row_h * x_max
    n_key <- nrow(fam_ext)
    box_w <- x_right - x_left
    ncols <- min(
      max(1, floor((box_w - 0.04 * x_max) / (key_col_w * x_max))),
      n_key
    )
    rows <- ceiling(n_key / ncols)
    cw <- (box_w - 0.04 * x_max) / ncols
    kx0 <- x_left + 0.02 * x_max
    box_top <- y_bottom
    box <- data.frame(
      xmin = x_left,
      xmax = x_right,
      ymin = box_top - (rows + 2.2) * rh,
      ymax = box_top
    )
    first_row_y <- box_top - 2.0 * rh
    title_y <- box_top - 0.9 * rh
    y_bottom <- box$ymin - 0.05 * x_max

    key_df <- fam_ext %>%
      mutate(
        i = row_number() - 1,
        nx = kx0 + (i %/% rows) * cw + 0.10 * x_max,
        tx = nx + 0.02 * x_max,
        ky = first_row_y - (i %% rows) * rh
      )

    key_layers <- list(
      geom_rect(
        data = box,
        aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
        fill = NA,
        color = "grey30",
        linewidth = 0.4
      ),
      annotate(
        "text",
        x = box$xmin + 0.03 * x_max,
        y = title_y,
        label = "Family key",
        hjust = 0,
        fontface = "bold",
        size = key_text_size + 1
      ),
      geom_text(
        data = key_df,
        aes(x = nx, y = ky, label = num, color = fam_mean),
        hjust = 1,
        fontface = "bold",
        size = key_text_size
      ),
      geom_text(
        data = key_df,
        aes(x = tx, y = ky, label = name),
        hjust = 0,
        size = key_text_size,
        color = "black"
      )
    )
  }

  # ---- Plot ------------------------------------------------------------------
  p <- ggplot() +
    geom_path(
      data = paths,
      aes(px, py, group = node),
      color = "grey35",
      linewidth = 0.3,
      lineend = "round"
    ) +
    geom_polygon(
      data = ring_df,
      aes(x, y, group = checklist_family, fill = fam_mean),
      color = "white",
      linewidth = 0.25
    ) +
    legend_layers +
    key_layers +
    ggrepel::geom_text_repel(
      data = fam_lab,
      aes(x = ax, y = ay, label = lab, color = fam_mean, hjust = hj),
      size = label_size,
      nudge_x = fam_lab$cx,
      nudge_y = fam_lab$cy,
      direction = "both",
      fontface = "bold",
      box.padding = 0.25,
      point.padding = 0,
      min.segment.length = 0,
      segment.size = 0.3,
      segment.alpha = 0.8,
      max.overlaps = Inf,
      force = 3,
      force_pull = 0.5,
      max.iter = 20000,
      seed = 1
    ) +
    scale_fill_gradientn(
      trans = scale_trans,
      colors = palette,
      limits = lims,
      guide = "none"
    ) +
    scale_color_gradientn(
      trans = scale_trans,
      colors = palette,
      limits = lims,
      guide = "none"
    ) +
    scale_x_continuous(expand = c(0, 0), limits = c(x_left, x_right)) +
    scale_y_continuous(expand = c(0, 0), limits = c(y_bottom, y_top)) +
    coord_fixed(clip = "off") +
    theme_void()

  attr(p, "aspect") <- (x_right - x_left) / (y_top - y_bottom)
  attr(p, "unassigned_tips") <- unassigned
  p
}

# --------------------------------------------------------------------
# Network figure data processing and plot function
# --------------------------------------------------------------------

source(here::here("R/lib/avicommons_clem.r"))
avi <- jsonlite::fromJSON(here::here("data/L2/aux_avicommons_full.json"))

inter_NA_int <- inter_NA_clean %>% #removing "non-interactions"
  filter(interaction != "co-occur" & interaction != "hybridization") %>%
  left_join(interaction_categories, by = "interaction") %>%
  rowwise() %>% #This removes duplicate interactions (same sp pair and cat type)
  mutate(
    #by creating columns of the species pairs in alphabetical order
    sp_min = min(taxa1_avilist_checklist_id, taxa2_avilist_checklist_id),
    sp_max = max(taxa1_avilist_checklist_id, taxa2_avilist_checklist_id)
  ) %>%
  ungroup() %>%
  distinct(sp_min, sp_max, category, .keep_all = TRUE) %>% #removing duplicates
  select(-sp_min, -sp_max) #and deleting the helper columns

# --------------------------------------------------------------------
# Shared helpers
# --------------------------------------------------------------------

#Named vector of category -> color
get_category_palette <- function() {
  interaction_categories %>%
    mutate(category = as.character(category)) %>%
    distinct(category, category_color) %>%
    {
      setNames(.$category_color, .$category)
    }
}

#Subset of `data` containing the focal species and every interaction
#among the species it interacts with
get_focal_network_data <- function(data, focal_species) {
  focal_rows <- data %>%
    filter(
      taxa1_avilist_scientific_name == focal_species |
        taxa2_avilist_scientific_name == focal_species
    )

  network_species <- unique(c(
    focal_rows$taxa1_avilist_checklist_id,
    focal_rows$taxa2_avilist_checklist_id
  ))

  data %>%
    filter(
      taxa1_avilist_checklist_id %in% network_species,
      taxa2_avilist_checklist_id %in% network_species
    ) %>%
    mutate(category = as.character(category))
}

#Build an igraph object with category edge attribute and node style attributes.
#`styles` is a data.frame with columns: species, shape, color
build_network_graph <- function(network_data, focal_species, styles) {
  g <- graph_from_data_frame(
    d = network_data[, c(
      "taxa1_avilist_scientific_name",
      "taxa2_avilist_scientific_name"
    )],
    vertices = NULL
  )
  E(g)$category <- network_data$category

  nm <- V(g)$name
  idx <- match(nm, styles$species)
  is_styled <- !is.na(idx)

  V(g)$node_shape <- ifelse(is_styled, styles$shape[idx], 21)
  V(g)$node_fill <- ifelse(is_styled, styles$color[idx], "white")
  V(g)$node_type <- dplyr::case_when(
    nm == focal_species ~ "focal",
    is_styled ~ "other_focal",
    TRUE ~ "regular"
  )
  g
}

#Edges colored by category (curved/fanned if curve_edges = TRUE)
add_category_edges <- function(plot, curve_edges, edge_width, edge_alpha) {
  pal <- get_category_palette()
  edge_layer <- if (curve_edges) {
    geom_edge_fan(
      aes(color = category),
      strength = 0.75,
      width = edge_width,
      alpha = edge_alpha
    )
  } else {
    geom_edge_link(
      aes(color = category),
      width = edge_width,
      alpha = edge_alpha
    )
  }
  plot +
    edge_layer +
    scale_edge_color_manual(
      values = unname(pal),
      limits = names(pal),
      breaks = names(pal)
    )
}

#Focal, other-focal, and regular nodes
add_network_nodes <- function(
  plot,
  focal_node_size,
  node_size,
  node_stroke,
  focal_node_stroke
) {
  plot +
    geom_node_point(
      data = function(x) x[x$node_type == "regular", ],
      shape = 21,
      color = "black",
      fill = "white",
      size = node_size,
      stroke = node_stroke
    ) +
    geom_node_point(
      data = function(x) x[x$node_type == "other_focal", ],
      aes(shape = node_shape, fill = node_fill),
      color = "black",
      size = focal_node_size * 0.8,
      stroke = node_stroke
    ) +
    geom_node_point(
      data = function(x) x[x$node_type == "focal", ],
      aes(shape = node_shape, fill = node_fill),
      color = "black",
      size = focal_node_size,
      stroke = focal_node_stroke
    ) +
    scale_shape_identity() +
    scale_fill_identity()
}

# --------------------------------------------------------------------
# Single-species network
# --------------------------------------------------------------------

create_network <- function(
  data, #input dataset, should be inter_NA_int
  focal_species, #scientific name of a species of interest
  layout = "fr", #geometric layout algorithm for plot
  show_labels = TRUE, #option to label species names
  image_size = 480, #size of bird image, options are 240, 320, 480, 900
  curve_edges = FALSE
) {
  #set true for visualizing multiple int. between two species

  # ---- Fixed layout constants ------------------------------------------------
  #Panel proportions
  bird_width <- 0.3 #relative size of bird image
  network_width <- 0.7 #relative size of network

  #Edges
  edge_alpha <- 0.8 #alpha value of interactions (transparency)
  edge_width <- 1.25 #linewidth of interactions

  #Nodes
  focal_node_size <- 10 #size of species of interest
  node_size <- 8 #size of interacting species
  node_stroke <- 1.2 #node outline width
  focal_node_stroke <- 1.5 #focal species outline width

  #Node labels (if show_labels = TRUE)
  focal_label_size <- 5 #focal species text size
  label_size <- 4 #interacting species text size

  #Legend and plot text
  legend_text_size <- 23 #category text size
  legend_title_size <- 25 #legend title text size
  plot_title_size <- 18 #plot title text size
  plot_margin <- 15 #margin around the network plot

  #Bird photo labels
  common_name_size <- 22 #common name text size
  sci_name_size <- 20 #scientific name text size
  credit_size <- 18 #photo credit text size

  # ---- Network data and graph ------------------------------------------------
  network_data <- get_focal_network_data(data, focal_species)
  styles <- data.frame(species = focal_species, shape = 23, color = "red")
  network_graph <- build_network_graph(network_data, focal_species, styles)

  # ---- Network plot ----------------------------------------------------------
  network_plot <- ggraph(network_graph, layout = layout) %>%
    add_category_edges(curve_edges, edge_width, edge_alpha) %>%
    add_network_nodes(
      focal_node_size,
      node_size,
      node_stroke,
      focal_node_stroke
    )

  if (show_labels) {
    network_plot <- network_plot +
      geom_node_text(
        data = function(x) x[x$node_type == "focal", ],
        aes(label = name),
        repel = TRUE,
        size = focal_label_size,
        fontface = "bold",
        color = "black"
      ) +
      geom_node_text(
        data = function(x) x[x$node_type != "focal", ],
        aes(label = name),
        repel = TRUE,
        size = label_size
      )
  }

  network_plot <- network_plot +
    theme_void() +
    labs(edge_color = "Interaction Category") +
    theme(
      legend.position = "right",
      legend.text = element_text(size = legend_text_size),
      legend.title = element_text(size = legend_title_size),
      plot.title = element_text(
        size = plot_title_size,
        face = "bold",
        hjust = 0.5
      ),
      plot.margin = margin(plot_margin, plot_margin, plot_margin, plot_margin)
    ) +
    guides(edge_color = guide_legend(ncol = 1))

  # ---- Bird photo panel ------------------------------------------------------
  bird_info <- get_avicommons_image(focal_species, size = image_size)

  bird_plot <- ggdraw() +
    draw_image(bird_info$url, x = 0, y = 0.2, width = 1, height = 0.8) +
    draw_label(
      bird_info$common_name,
      x = 0.5,
      y = 0.26,
      size = common_name_size,
      fontface = "bold",
      hjust = 0.5
    ) +
    draw_label(
      bird_info$scientific_name,
      x = 0.5,
      y = 0.22,
      size = sci_name_size,
      fontface = "italic",
      hjust = 0.5
    ) +
    draw_label(
      paste0(
        "Photo: ",
        bird_info$photographer,
        " | ",
        toupper(bird_info$license)
      ),
      x = 0.5,
      y = 0.18,
      size = credit_size,
      hjust = 0.5
    )

  # ---- Combine ---------------------------------------------------------------
  combined_plot <- plot_grid(
    bird_plot,
    ggdraw() +
      draw_plot(network_plot, x = 0.02, y = 0.02, width = 0.96, height = 0.96),
    ncol = 2,
    rel_widths = c(bird_width, network_width)
  )

  ggdraw() + draw_plot(combined_plot, x = 0.02, y = 0, width = 0.96, height = 1)
}

# --------------------------------------------------------------------
# Three-species combined network
# --------------------------------------------------------------------

create_combined_network <- function(
  data, #dataset (inter_NA_int)
  focal_species_vector, #vector of three species scientific names
  layout = "fr", #geometric layout algorithm for plot
  image_size = 480, #size of bird image, options are 240, 320, 480, 900
  curve_edges = FALSE
) {
  #set true for visualizing multiple int. between two species

  # ---- Fixed layout constants ------------------------------------------------
  #Edges
  edge_alpha <- 0.8 #alpha value of interactions (transparency)
  edge_width <- 1.25 #linewidth of interactions

  #Nodes
  focal_node_size <- 10 #size of species of interest
  node_size <- 8 #size of interacting species
  node_stroke <- 1.2 #node outline width
  focal_node_stroke <- 1.5 #focal species outline width
  network_margin <- 10 #margin around each network plot

  #Legend
  legend_text_size <- 35 #category text size
  legend_line_size <- 5 #size of lines in legend

  #Bird photo labels and symbol key
  common_name_size <- 26 #common name text size
  sci_name_size <- 24 #scientific name text size
  symbol_size <- 8 #size of the node symbol shown under each photo
  symbol_stroke <- 1.5 #outline width of that symbol

  #Dashed dividers between columns
  divider_width <- 0.8 #linewidth of divider lines

  # ---- Node styles -----------------------------------------------------------
  styles <- data.frame(
    species = focal_species_vector,
    shape = c(23, 24, 22),
    color = c("red", "blue", "gold")
  )

  network_data_list <- lapply(
    focal_species_vector,
    get_focal_network_data,
    data = data
  )

  #One column per focal species: bird photo + network
  bird_plots <- lapply(seq_along(focal_species_vector), function(i) {
    sp <- focal_species_vector[i]
    bird_info <- get_avicommons_image(sp, size = image_size)

    symbol_plot <- ggplot() +
      geom_point(
        aes(x = 0, y = 0),
        shape = styles$shape[i],
        fill = styles$color[i],
        color = "black",
        size = symbol_size,
        stroke = symbol_stroke
      ) +
      theme_void() +
      coord_cartesian(xlim = c(-1, 1), ylim = c(-1, 1))

    ggdraw() +
      draw_image(bird_info$url, x = 0, y = 0.15, width = 1, height = 0.85) +
      draw_plot(symbol_plot, x = 0.78, y = -0.06, width = 0.08, height = 0.16) +
      draw_label(
        bird_info$common_name,
        x = 0.5,
        y = 0.08,
        size = common_name_size,
        fontface = "bold",
        hjust = 0.5
      ) +
      draw_label(
        bird_info$scientific_name,
        x = 0.5,
        y = -0.02,
        size = sci_name_size,
        fontface = "italic",
        hjust = 0.5
      )
  })

  network_plots <- lapply(seq_along(focal_species_vector), function(i) {
    g <- build_network_graph(
      network_data_list[[i]],
      focal_species_vector[i],
      styles
    )

    ggraph(g, layout = layout) %>%
      add_category_edges(curve_edges, edge_width, edge_alpha) %>%
      add_network_nodes(
        focal_node_size,
        node_size,
        node_stroke,
        focal_node_stroke
      ) +
      theme_void() +
      theme(
        legend.position = "none", #shared legend is used instead
        plot.margin = margin(
          network_margin,
          network_margin,
          network_margin,
          network_margin
        )
      )
  })

  #Shared legend, only categories present in at least one network
  present <- unique(unlist(lapply(network_data_list, `[[`, "category")))
  palette <- get_category_palette()
  palette <- palette[names(palette) %in% present]

  legend_data <- data.frame(
    category = factor(names(palette), levels = names(palette))
  )

  legend_plot <- ggplot(
    legend_data,
    aes(x = category, y = 1, color = category, group = category)
  ) +
    geom_line(linewidth = legend_line_size) +
    scale_color_manual(
      values = setNames(alpha(palette, edge_alpha), names(palette))
    ) +
    theme_void() +
    theme(
      legend.position = "bottom",
      legend.text = element_text(size = legend_text_size),
      legend.box.margin = margin(t = 10, b = 5),
      legend.title = element_blank()
    ) +
    guides(
      color = guide_legend(
        nrow = 2,
        byrow = TRUE,
        override.aes = list(linewidth = legend_line_size)
      )
    )

  legend_grob <- cowplot::get_legend(legend_plot)

  # ---- Assemble --------------------------------------------------------------
  bird_row <- plot_grid(plotlist = bird_plots, ncol = 3)
  network_row <- plot_grid(plotlist = network_plots, ncol = 3)
  network_with_legend <- plot_grid(
    network_row,
    legend_grob,
    ncol = 1,
    rel_heights = c(1, 0.15)
  )

  combined_plot <- plot_grid(
    bird_row,
    network_with_legend,
    ncol = 1,
    rel_heights = c(0.2, 0.8)
  )

  #Dashed dividers between columns
  ggdraw(combined_plot) +
    geom_segment(
      aes(x = 1 / 3, xend = 1 / 3, y = 0.15, yend = 1),
      linetype = "dashed",
      color = "black",
      linewidth = divider_width
    ) +
    geom_segment(
      aes(x = 2 / 3, xend = 2 / 3, y = 0.15, yend = 1),
      linetype = "dashed",
      color = "black",
      linewidth = divider_width
    )
}
