#jogsmith@ucsc.edu

rm(list = ls())

################################################################################
#Load packages and set directories

librarian::shelf(
  tidyverse, sf, readr, here, fs, janitor, vegan,
  ggplot2, ggspatial, rnaturalearth, rnaturalearthdata,
  patchwork, grid, scales, ggrepel
)

datin <- "/Volumes/enhydra/data/kelp_recovery/MBA_kelp_forest_database/processed"
datadir <- "/Volumes/enhydra/data/kelp_recovery/"

fig_dir <- here("figures")
dir_create(fig_dir)

################################################################################
#Step 1 - load data

planet_dat <- st_read(
  here("output", "planet_dat", "processed",
       "planet_kelp_presence_monterey_2024_09.gpkg"),
  quiet = FALSE
) %>%
  clean_names() %>%
  st_transform(4326)

forage_orig <- read_csv(
  "/Volumes/enhydra/data/foraging_data/processed/foraging_data_2024_2025_processed.csv",
  show_col_types = FALSE
) %>%
  clean_names()

margin_dat_raw <- read_csv(
  here("output", "margin_data", "Processed", "margin_data.csv"),
  show_col_types = FALSE
) %>%
  clean_names()

################################################################################
#Step 2 - theme and colors

base_theme <- theme(
  axis.text = element_text(size = 11, color = "black"),
  axis.text.y = element_text(angle = 90, hjust = 0.5, color = "black"),
  axis.title = element_text(size = 12, color = "black"),
  plot.tag = element_text(size = 12, color = "black"),
  plot.title = element_text(size = 12, face = "bold", color = "black"),
  panel.grid.major = element_blank(),
  panel.grid.minor = element_blank(),
  panel.background = element_blank(),
  axis.line = element_line(colour = "black"),
  legend.key = element_blank(),
  legend.background = element_rect(fill = alpha("blue", 0)),
  legend.text = element_text(size = 10, color = "black"),
  legend.title = element_text(size = 11, color = "black"),
  strip.background = element_blank(),
  strip.text = element_text(size = 10, face = "bold", color = "black")
)

state_cols <- c(
  "Barren side" = "#7570B3",
  "Margin" = "#D95F02",
  "Forest side" = "forestgreen"
)

################################################################################
#Step 3 - build kelp edge from 2024 canopy

kelp_utm <- planet_dat %>%
  st_transform(32610) %>%
  st_make_valid()

kelp_forest <- kelp_utm %>%
  summarise() %>%
  st_union() %>%
  st_as_sf() %>%
  st_make_valid() %>%
  mutate(kelp_layer = "forest")

kelp_edge <- kelp_forest %>%
  st_boundary() %>%
  st_as_sf() %>%
  st_make_valid()

################################################################################
#Step 4 - extract all successful urchin prey dives

urchin_dives <- forage_orig %>%
  mutate(
    prey = str_to_lower(str_trim(prey)),
    date = as.Date(date),
    year = year(date),
    month = month(date)
  ) %>%
  filter(
    year %in% 2024:2025,
    month %in% 7:10,
    prey %in% c("urc", "pur", "red"),
    success == "y"
  ) %>%
  st_as_sf(
    coords = c("long", "lat"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(32610)

################################################################################
#Step 5 - calculate signed distance of dives to nearest kelp patch edge

urchin_dives_dist <- urchin_dives %>%
  mutate(
    in_forest = lengths(st_intersects(geometry, kelp_forest)) > 0,
    dist_to_nearest_kelp_edge_m = as.numeric(st_distance(geometry, kelp_edge)),
    signed_dist_to_nearest_kelp_edge_m = case_when(
      in_forest ~ dist_to_nearest_kelp_edge_m,
      TRUE ~ -dist_to_nearest_kelp_edge_m
    ),
    dist_bin_20m = round(signed_dist_to_nearest_kelp_edge_m / 20) * 20
  ) %>%
  st_drop_geometry() %>%
  filter(
    signed_dist_to_nearest_kelp_edge_m >= -500
  )

urchin_dive_bins <- urchin_dives_dist %>%
  count(dist_bin_20m, name = "n_urchin_dives")

################################################################################
#Step 6 - calculate biodiversity and urchin state across margin gradient

upc_names <- names(margin_dat_raw)[str_detect(names(margin_dat_raw), "^upc_")]

margin_state <- margin_dat_raw %>%
  mutate(
    across(all_of(upc_names), ~ replace_na(.x, 0)),
    prop_exposed = 1 - prop_concealed,
    margin_zone = case_when(
      dist_from_margin < 0 ~ "Barren side",
      dist_from_margin == 0 ~ "Margin",
      dist_from_margin > 0 ~ "Forest side",
      TRUE ~ NA_character_
    ),
    margin_zone = factor(
      margin_zone,
      levels = c("Barren side", "Margin", "Forest side")
    )
  ) %>%
  group_by(dist_from_margin, margin_zone) %>%
  summarize(
    mean_prop_exposed = mean(prop_exposed, na.rm = TRUE),
    mean_urchin_density_10m2 = mean(den_purple_urchin, na.rm = TRUE),
    mean_urchin_density_m2 = mean_urchin_density_10m2 / 10,
    across(all_of(upc_names), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    shannon = diversity(c_across(all_of(upc_names)), index = "shannon"),
    richness = sum(c_across(all_of(upc_names)) > 0),
    evenness = if_else(
      richness > 1,
      shannon / log(richness),
      NA_real_
    )
  ) %>%
  ungroup() %>%
  mutate(
    dist_bin_20m = round(dist_from_margin / 20) * 20
  )

################################################################################
# Step 6b. PERMANOVA on replicated transect-by-zone state vectors
################################################################################

# These transect-level vectors provide replication for inference; they are not
# the pooled distance-level points used to draw the state-space trajectory.
transect_zone_state <- margin_dat_raw %>%
  mutate(
    across(all_of(upc_names), ~ replace_na(.x, 0)),
    prop_exposed = 1 - prop_concealed,
    margin_zone = case_when(
      dist_from_margin < 0 ~ "Barren side",
      dist_from_margin == 0 ~ "Margin",
      dist_from_margin > 0 ~ "Forest side",
      TRUE ~ NA_character_
    ),
    margin_zone = factor(
      margin_zone,
      levels = c("Barren side", "Margin", "Forest side")
    )
  ) %>%
  group_by(site, transect_id, margin_zone) %>%
  summarize(
    mean_prop_exposed = if (all(is.na(prop_exposed))) {
      NA_real_
    } else {
      mean(prop_exposed, na.rm = TRUE)
    },
    mean_urchin_density_m2 = if (all(is.na(den_purple_urchin))) {
      NA_real_
    } else {
      mean(den_purple_urchin, na.rm = TRUE) / 10
    },
    across(all_of(upc_names), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    shannon = diversity(c_across(all_of(upc_names)), index = "shannon")
  ) %>%
  ungroup() %>%
  select(
    site,
    transect_id,
    margin_zone,
    mean_prop_exposed,
    shannon,
    mean_urchin_density_m2
  )

# Keep only transects with complete states in all three zones. Exposure is
# undefined for transect-zones with no observed purple urchins.
state_test_dat <- transect_zone_state %>%
  filter(
    complete.cases(
      mean_prop_exposed,
      shannon,
      mean_urchin_density_m2
    )
  ) %>%
  group_by(transect_id) %>%
  filter(n_distinct(margin_zone) == 3) %>%
  ungroup()

state_vars_3d <- state_test_dat %>%
  select(mean_prop_exposed, shannon, mean_urchin_density_m2) %>%
  scale() %>%
  as.data.frame()

state_dist_3d <- dist(state_vars_3d)

state_permutations <- permute::how(
  nperm = 9999,
  blocks = state_test_dat$transect_id
)

set.seed(5039)

state_permanova_3d <- adonis2(
  state_dist_3d ~ margin_zone,
  data = state_test_dat,
  permutations = state_permutations
)

state_dispersion_3d <- betadisper(
  state_dist_3d,
  group = state_test_dat$margin_zone,
  type = "median"
)

state_permdisp_3d <- permutest(
  state_dispersion_3d,
  permutations = state_permutations
)

state_zone_pairs <- combn(
  levels(state_test_dat$margin_zone),
  2,
  simplify = FALSE
)

set.seed(7741)

state_pairwise_permanova_3d <- purrr::map_dfr(
  state_zone_pairs,
  function(zone_pair) {
    keep <- state_test_dat$margin_zone %in% zone_pair
    pair_dat <- droplevels(state_test_dat[keep, ])
    pair_dist <- dist(state_vars_3d[keep, , drop = FALSE])
    pair_permutations <- permute::how(
      nperm = 9999,
      blocks = pair_dat$transect_id
    )
    pair_test <- adonis2(
      pair_dist ~ margin_zone,
      data = pair_dat,
      permutations = pair_permutations
    )

    tibble(
      contrast = paste(zone_pair, collapse = " vs "),
      n_transects = n_distinct(pair_dat$transect_id),
      pseudo_f = pair_test$F[1],
      r_squared = pair_test$R2[1],
      p_value = pair_test$`Pr(>F)`[1]
    )
  }
) %>%
  mutate(
    p_holm = p.adjust(p_value, method = "holm")
  )

# The two-dimensional test corresponds to the axes used to draw the ellipses.
state_vars_2d <- state_test_dat %>%
  select(mean_prop_exposed, shannon) %>%
  scale() %>%
  as.data.frame()

state_dist_2d <- dist(state_vars_2d)

set.seed(2693)

state_permanova_2d <- adonis2(
  state_dist_2d ~ margin_zone,
  data = state_test_dat,
  permutations = state_permutations
)

state_dispersion_2d <- betadisper(
  state_dist_2d,
  group = state_test_dat$margin_zone,
  type = "median"
)

state_permdisp_2d <- permutest(
  state_dispersion_2d,
  permutations = state_permutations
)

adonis_row <- function(test, term = "Model") {
  as.data.frame(test)[term, , drop = FALSE]
}

dispersion_row <- function(test, term = "Groups") {
  as.data.frame(test$tab)[term, , drop = FALSE]
}

state_permanova_summary <- bind_rows(
  tibble(
    analysis = "Three-variable state PERMANOVA",
    n_transects = n_distinct(state_test_dat$transect_id),
    n_sites = n_distinct(state_test_dat$site),
    n_state_vectors = nrow(state_test_dat),
    df_num = adonis_row(state_permanova_3d)$Df,
    df_den = adonis_row(state_permanova_3d, "Residual")$Df,
    statistic = adonis_row(state_permanova_3d)$F,
    r_squared = adonis_row(state_permanova_3d)$R2,
    p_value = adonis_row(state_permanova_3d)$`Pr(>F)`
  ),
  tibble(
    analysis = "Three-variable state PERMDISP",
    n_transects = n_distinct(state_test_dat$transect_id),
    n_sites = n_distinct(state_test_dat$site),
    n_state_vectors = nrow(state_test_dat),
    df_num = dispersion_row(state_permdisp_3d)$Df,
    df_den = dispersion_row(state_permdisp_3d, "Residuals")$Df,
    statistic = dispersion_row(state_permdisp_3d)$F,
    r_squared = NA_real_,
    p_value = dispersion_row(state_permdisp_3d)$`Pr(>F)`
  ),
  tibble(
    analysis = "Two-variable ellipse-plane PERMANOVA",
    n_transects = n_distinct(state_test_dat$transect_id),
    n_sites = n_distinct(state_test_dat$site),
    n_state_vectors = nrow(state_test_dat),
    df_num = adonis_row(state_permanova_2d)$Df,
    df_den = adonis_row(state_permanova_2d, "Residual")$Df,
    statistic = adonis_row(state_permanova_2d)$F,
    r_squared = adonis_row(state_permanova_2d)$R2,
    p_value = adonis_row(state_permanova_2d)$`Pr(>F)`
  ),
  tibble(
    analysis = "Two-variable ellipse-plane PERMDISP",
    n_transects = n_distinct(state_test_dat$transect_id),
    n_sites = n_distinct(state_test_dat$site),
    n_state_vectors = nrow(state_test_dat),
    df_num = dispersion_row(state_permdisp_2d)$Df,
    df_den = dispersion_row(state_permdisp_2d, "Residuals")$Df,
    statistic = dispersion_row(state_permdisp_2d)$F,
    r_squared = NA_real_,
    p_value = dispersion_row(state_permdisp_2d)$`Pr(>F)`
  )
)

state_dispersion_by_zone <- tibble(
  margin_zone = state_test_dat$margin_zone,
  distance_to_median_3d = state_dispersion_3d$distances
) %>%
  group_by(margin_zone) %>%
  summarize(
    n_transects = n(),
    mean_distance_to_median = mean(distance_to_median_3d),
    sd_distance_to_median = sd(distance_to_median_3d),
    .groups = "drop"
  )

write_csv(
  state_permanova_summary,
  file.path(fig_dir, "Fig4_state_permanova_and_dispersion.csv")
)

write_csv(
  state_pairwise_permanova_3d,
  file.path(fig_dir, "Fig4_state_pairwise_permanova.csv")
)

write_csv(
  state_dispersion_by_zone,
  file.path(fig_dir, "Fig4_state_dispersion_by_zone.csv")
)

################################################################################
#Step 7 - join otter urchin-foraging intensity to margin-gradient states

fig4_dat <- margin_state %>%
  left_join(urchin_dive_bins, by = "dist_bin_20m") %>%
  mutate(
    n_urchin_dives = replace_na(n_urchin_dives, 0),
    dive_size = n_urchin_dives + 1
  ) %>%
  arrange(dist_from_margin)

################################################################################
#Step 8 - focal labels

label_dat <- fig4_dat %>%
  filter(
    dist_from_margin %in% c(
      min(dist_from_margin, na.rm = TRUE),
      0,
      max(dist_from_margin, na.rm = TRUE)
    )
  ) %>%
  mutate(
    label = case_when(
      dist_from_margin < 0 ~ "Barren",
      dist_from_margin == 0 ~ "Margin",
      dist_from_margin > 0 ~ "Forest"
    )
  )

################################################################################
#Step 9 - synthesis state-space figure

p_fig4 <- ggplot(
  fig4_dat,
  aes(
    x = mean_prop_exposed,
    y = shannon
  )
) +
  stat_ellipse(
    aes(
      color = margin_zone,
      group = margin_zone
    ),
    type = "norm",
    linewidth = 0.7,
    alpha = 0.5,
    show.legend = FALSE
  ) +
  geom_path(
    aes(group = 1),
    linewidth = 0.9,
    color = "grey35",
    arrow = arrow(
      type = "closed",
      length = unit(0.12, "inches")
    )
  ) +
  geom_point(
    aes(
      fill = margin_zone,
      size = mean_urchin_density_m2
    ),
    shape = 21,
    color = "black",
    alpha = 0.90,
    stroke = 0.35
  ) +
  geom_text_repel(
    data = label_dat,
    aes(label = label),
    size = 3.5,
    color = "black",
    min.segment.length = 0,
    box.padding = 0.35,
    point.padding = 0.3
  ) +
  scale_fill_manual(
    values = state_cols,
    name = NULL
  ) +
  scale_color_manual(
    values = state_cols,
    guide = "none"
  ) +
  scale_size_continuous(
    name = expression(
      "Purple urchin density\n(indiv. per m²)"
    ),
    range = c(2.5, 8),
    breaks = pretty_breaks(n = 4)
  ) +
  labs(
    x = "Mean proportion of urchins exposed",
    y = "Shannon diversity"
  ) +
  theme_bw() +
  base_theme +
  theme(
    legend.position = "right",
    legend.box = "vertical",
    axis.text.y = element_text(
      angle = 90,
      hjust = 0.5,
      color = "black"
    )
  )

p_fig4

################################################################################
#Step 10 - save figure

ggsave(
  filename = file.path(
    fig_dir,
    "Fig4_state_space.png"
  ),
  plot = p_fig4,
  width = 7.5,
  height = 5.5,
  dpi = 600,
  bg = "white"
)
