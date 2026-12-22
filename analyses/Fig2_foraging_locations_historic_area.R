rm(list = ls())

################################################################################
# Successful urchin dives and bouts relative to annual kelp canopy edges
# Retain dives within the all-time maximum occupiable canopy footprint.
# Negative distance = outside annual canopy; positive = inside.
################################################################################

librarian::shelf(
  tidyverse, sf, readr, here, fs, janitor, lubridate,
  ggplot2, ggspatial, rnaturalearth, rnaturalearthdata,
  ggpubr, grid, scales
)

years_to_analyze <- c(2024L, 2025L)
dist_bin_width_m <- 20
dive_proximity_threshold_m <- 20
max_outside_m <- 200
utm_crs <- 32610

fig_dir <- here("figures")
dir_create(fig_dir)

planet_path <- here(
  "output", "planet_dat", "processed",
  "planet_kelp_presence_monterey_2024_2025.gpkg"
)

historical_path <- paste0(
  "/Volumes/enhydra/data/kelp_remote_sensing/landsat/processed/",
  "monterey_peninsula/mpen_occupiable_canopy_area.shp"
)

forage_path <- paste0(
  "/Volumes/enhydra/data/foraging_data/processed/",
  "foraging_data_2024_2025_processed.csv"
)

counties_path <- paste0(
  "/Volumes/enhydra/data/kelp_recovery/gis_data/raw/",
  "ca_county_boundaries/s7vc7n.shp"
)

################################################################################
# 1. Read spatial data
################################################################################

planet_dat <- st_read(planet_path, quiet = TRUE) %>%
  clean_names() %>%
  st_transform(utm_crs) %>%
  st_make_valid() %>%
  filter(year %in% years_to_analyze)

historical_extent <- st_read(historical_path, quiet = TRUE) %>%
  st_transform(utm_crs) %>%
  st_make_valid() %>%
  summarise()

ca_counties <- st_read(counties_path, quiet = TRUE) %>%
  st_transform(utm_crs)

forage_orig <- read_csv(
  forage_path,
  show_col_types = FALSE
) %>%
  clean_names()

# One canopy geometry per year
annual_canopy <- planet_dat %>%
  group_by(year) %>%
  summarise(.groups = "drop") %>%
  st_make_valid()

# Boundary of each year's mapped canopy
annual_edges <- st_boundary(annual_canopy)

if (!all(years_to_analyze %in% annual_canopy$year)) {
  stop("Annual Planet canopy is missing one or more requested years.")
}

################################################################################
# 2. Select successful urchin dives within historical canopy extent
################################################################################

all_urchin_dives <- forage_orig %>%
  mutate(
    prey = str_to_lower(str_trim(as.character(prey))),
    success = str_to_lower(str_trim(as.character(success))),
    date = as.Date(date),
    year = lubridate::year(date),
    month = lubridate::month(date)
  ) %>%
  filter(
    year %in% years_to_analyze,
    month %in% 7:10,
    prey %in% c("urc", "pur", "red"),
    success == "y",
    !is.na(long),
    !is.na(lat)
  ) %>%
  st_as_sf(
    coords = c("long", "lat"),
    crs = 4326,
    remove = FALSE
  ) %>%
  st_transform(utm_crs) %>%
  # The prey table can contain multiple urchin records for one dive.
  distinct(year, foragdiv_id, .keep_all = TRUE)

# This historical footprint replaces the earlier white-zone screen.
focal_dives <- all_urchin_dives[
  lengths(
    st_intersects(all_urchin_dives, historical_extent)
  ) > 0,
]

message(
  "Successful urchin dives in historical footprint: ",
  nrow(focal_dives),
  " of ",
  nrow(all_urchin_dives)
)

################################################################################
# 3. Calculate distance to each year's Planet canopy edge
################################################################################

classify_year <- function(focal_year) {
  
  dives <- focal_dives %>%
    filter(year == focal_year)
  
  canopy <- annual_canopy %>%
    filter(year == focal_year)
  
  edge <- annual_edges %>%
    filter(year == focal_year)
  
  if (nrow(dives) == 0) {
    stop("No retained successful urchin dives in ", focal_year)
  }
  
  inside <- lengths(
    st_intersects(dives, canopy)
  ) > 0
  
  distance_m <- as.numeric(
    st_distance(dives, edge)
  )
  
  dives %>%
    mutate(
      in_annual_canopy = inside,
      signed_distance_m = if_else(
        inside,
        distance_m,
        -distance_m
      )
    )
}

focal_dives <- map(
  years_to_analyze,
  classify_year
) %>%
  bind_rows()

################################################################################
# 4. Bin distances across years
################################################################################

max_inside_m <- focal_dives %>%
  st_drop_geometry() %>%
  filter(in_annual_canopy) %>%
  pull(signed_distance_m) %>%
  max(na.rm = TRUE)

if (!is.finite(max_inside_m)) {
  stop("No successful urchin dives fell inside annual canopy.")
}

max_inside_bin_m <- max(
  dist_bin_width_m,
  ceiling(max_inside_m / dist_bin_width_m) *
    dist_bin_width_m
)

dives_in_plot <- focal_dives %>%
  filter(
    signed_distance_m >= -max_outside_m,
    signed_distance_m <= max_inside_bin_m
  ) %>%
  mutate(
    # The zero-centered bin pools dives from about 10 m outside to 10 m inside.
    dist_bin_m = round(
      signed_distance_m / dist_bin_width_m
    ) * dist_bin_width_m
  )

distance_summary <- dives_in_plot %>%
  st_drop_geometry() %>%
  group_by(dist_bin_m) %>%
  summarise(
    n_dives = n_distinct(foragdiv_id),
    n_bouts = n_distinct(year, bout, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  complete(
    dist_bin_m = seq(
      -max_outside_m,
      max_inside_bin_m,
      by = dist_bin_width_m
    ),
    fill = list(
      n_dives = 0L,
      n_bouts = 0L
    )
  )

dive_proximity_summary <- dives_in_plot %>%
  st_drop_geometry() %>%
  summarise(
    n_plotted_dives = n_distinct(year, foragdiv_id),
    n_within_20m = sum(
      abs(signed_distance_m) <= dive_proximity_threshold_m
    ),
    pct_within_20m = 100 * n_within_20m / n_plotted_dives,
    n_in_bins_centered_at_edge_and_20m_inside = sum(
      dist_bin_m %in% c(0, dist_bin_width_m)
    ),
    pct_in_bins_centered_at_edge_and_20m_inside =
      100 * n_in_bins_centered_at_edge_and_20m_inside / n_plotted_dives
  )

write_csv(
  dive_proximity_summary,
  file.path(fig_dir, "Fig2_dive_proximity_summary.csv")
)

write_csv(
  distance_summary,
  file.path(
    fig_dir,
    "Fig2_distance_bin_dives_and_bouts.csv"
  )
)

message(
  "Missing bout IDs among plotted dives: ",
  sum(is.na(dives_in_plot$bout))
)

message(
  "A bout is counted once in each bin where it has at least ",
  "one successful urchin dive; a bout can occur in multiple bins."
)

################################################################################
# 5. Prepare California inset
################################################################################

usa <- ne_states(
  country = "United States of America",
  returnclass = "sf"
)

foreign <- ne_countries(
  country = c("Canada", "Mexico"),
  returnclass = "sf"
)

ca_inset <- ggplot() +
  geom_sf(
    data = foreign,
    fill = "grey85",
    color = "white",
    linewidth = 0.2
  ) +
  geom_sf(
    data = usa,
    fill = "grey85",
    color = "white",
    linewidth = 0.2
  ) +
  annotate(
    "rect",
    xmin = -122.6,
    xmax = -121,
    ymin = 36.2,
    ymax = 37.1,
    color = "black",
    fill = NA,
    linewidth = 0.8
  ) +
  coord_sf(
    xlim = c(-124.5, -117),
    ylim = c(32.5, 42),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.margin = margin(0, 0, 0, 0),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.5
    )
  )

ca_inset_grob <- ggplotGrob(ca_inset)

################################################################################
# 6. Make map panels A and B
################################################################################

map_panel <- function(
    focal_year,
    panel_tag,
    include_inset = FALSE
) {
  
  p <- ggplot() +
    
    # Historical maximum extent: light blue background
    geom_sf(
      data = historical_extent %>%
        st_transform(4326),
      aes(fill = "Occupiable canopy area"),
      color = NA,
      alpha = 0.35
    ) +
    
    # Annual Planet canopy: green, above historical extent
    geom_sf(
      data = annual_canopy %>%
        filter(year == focal_year) %>%
        st_transform(4326),
      aes(fill = "Canopy presence"),
      color = NA,
      alpha = 0.72
    ) +
    
    geom_sf(
      data = ca_counties %>%
        st_transform(4326),
      fill = "grey85",
      color = "grey70",
      linewidth = 0.2,
      show.legend = FALSE
    ) +
    
    # Successful urchin dives: above both canopy layers
    geom_sf(
      data = focal_dives %>%
        filter(year == focal_year) %>%
        st_transform(4326),
      aes(shape = "Successful urchin dive"),
      color = "black",
      fill = "#7570B3",
      size = 0.65,
      alpha = 0.4,
      show.legend = FALSE
    ) +
    geom_point(
      data = data.frame(longitude = -121.9, latitude = 36.6),
      aes(
        x = longitude,
        y = latitude,
        shape = "Successful urchin dive"
      ),
      inherit.aes = FALSE,
      color = "black",
      fill = "#7570B3",
      size = 0.65,
      alpha = 0
    ) +

    scale_x_continuous(
      breaks = seq(-121.98, -121.88, by = 0.02),
      labels = function(x) {
        ifelse(
          seq_along(x) %% 2 == 1,
          scales::label_number(accuracy = 0.01)(x),
          ""
        )
      }
    ) +
    
    scale_fill_manual(
      values = c(
        "Occupiable canopy area" = "#74B9E0",
        "Canopy presence" = "#1B9E77"
      ),
      breaks = c(
        "Occupiable canopy area",
        "Canopy presence"
      ),
      name = "Canopy layers"
    ) +
    
    scale_shape_manual(
      values = c(
        "Successful urchin dive" = 21
      ),
      name = "Successful dive"
    ) +
    
    guides(
      fill = guide_legend(
        order = 1,
        override.aes = list(
          alpha = c(0.65, 0.8),
          color = NA
        )
      ),
      shape = guide_legend(
        order = 2,
        override.aes = list(
          shape = 21,
          size = 3,
          color = "black",
          fill = "#7570B3",
          alpha = 0.8
        )
      )
    ) +
    
    annotation_scale(
      location = "br",
      width_hint = 0.25,
      text_cex = 1
    ) +
    
    coord_sf(
      xlim = c(-121.99, -121.87),
      ylim = c(36.53, 36.64),
      expand = FALSE
    ) +
    
    labs(
      x = NULL,
      y = NULL,
      tag = panel_tag,
      title = as.character(focal_year)
    ) +
    
    theme_bw() +
    
    theme(
      panel.grid = element_blank(),
      panel.background = element_rect(fill = "white"),
      plot.tag = element_text(size = 14),
      plot.title = element_text(
        size = 15,
        face = "bold"
      ),
      plot.title.position = "panel",
      axis.text = element_text(
        size = 11,
        color = "black"
      ),
      axis.title = element_blank(),
      legend.position = c(0.98, 0.09),
      legend.justification = c(1, 0),
      legend.direction = "vertical",
      legend.background = element_rect(
        fill = NA,
        color = NA
      ),
      legend.title = element_blank(),
      legend.key = element_blank(),
      legend.text = element_text(
        size = 11,
        color = "black"
      ),
      legend.spacing.y = unit(0.03, "cm"),
      legend.key.height = unit(0.45, "cm"),
      legend.key.width = unit(0.45, "cm"),
      plot.margin = margin(2, 2, 0, 2)
    )
  
  if (include_inset) {
    p <- p +
      annotation_custom(
        grob = ca_inset_grob,
        xmin = -121.9065,
        xmax = -121.8575,
        ymin = 36.6093,
        ymax = 36.6398
      ) +
      annotation_north_arrow(
        location = "tl",
        which_north = "true",
        height = unit(0.5, "cm"),
        width = unit(0.5, "cm"),
        style = north_arrow_orienteering(
          text_col = NA
        )
      )
  }
  
  if (focal_year == 2025) {
    p <- p +
      theme(
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()
      )
  }
  
  p
}

A <- map_panel(
  focal_year = 2024,
  panel_tag = "A",
  include_inset = TRUE
)

B <- map_panel(
  focal_year = 2025,
  panel_tag = "B"
)

################################################################################
# 7. Panel C: successful urchin dives and bouts
################################################################################

# Rescale bouts to the dive axis; the secondary axis converts them back.
bout_scale_factor <- max(distance_summary$n_dives, na.rm = TRUE) /
  max(distance_summary$n_bouts, na.rm = TRUE)

plot_counts <- distance_summary %>%
  pivot_longer(
    cols = c(n_dives, n_bouts),
    names_to = "measure",
    values_to = "count"
  ) %>%
  mutate(
    count_plot = if_else(
      measure == "n_bouts",
      count * bout_scale_factor,
      as.numeric(count)
    ),
    measure = factor(
      measure,
      levels = c("n_dives", "n_bouts"),
      labels = c(
        "Successful urchin dives",
        "Bouts with ≥1 successful urchin dive"
      )
    )
  )

C <- ggplot(
  plot_counts,
  aes(
    x = dist_bin_m,
    y = count_plot,
    color = measure
  )
) +
  
  # Highlight the bin centered on the annual canopy edge.
  # With 20 m bins, this spans approximately -10 to +10 m.
  annotate(
    "rect",
    xmin = -dist_bin_width_m / 2,
    xmax = dist_bin_width_m / 2,
    ymin = -Inf,
    ymax = Inf,
    fill = "grey70",
    alpha = 0.16
  ) +
  
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    linewidth = 0.65,
    color = "grey30"
  ) +
  
  geom_line(
    linewidth = 1.1
  ) +
  
  geom_point(
    size = 2
  ) +
  
  scale_color_manual(
    values = c(
      "Successful urchin dives" = "#262626",
      "Bouts with ≥1 successful urchin dive" = "#7652A5"
    ),
    name = NULL
  ) +
  
  scale_x_continuous(
    breaks = scales::pretty_breaks(n = 8),
    limits = c(
      -max_outside_m,
      max_inside_bin_m
    ),
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    name = "Dive count",
    breaks = scales::breaks_pretty(n = 5),
    sec.axis = sec_axis(
      ~ . / bout_scale_factor,
      name = "Bout count",
      breaks = scales::breaks_pretty(n = 5)
    ),
    expand = expansion(mult = c(0, 0.13))
  ) +
  
  labs(
    x = paste0(
      "Distance to nearest annual kelp canopy edge ",
      "(m; outside −, inside +)"
    ),
    tag = "C"
  ) +
  
  theme_bw() +
  
  theme(
    panel.grid = element_blank(),
    plot.tag = element_text(size = 14),
    axis.text = element_text(
      size = 13,
      color = "black"
    ),
    axis.text.y.right = element_text(color = "#7652A5"),
    axis.title = element_text(
      size = 14,
      color = "black"
    ),
    axis.title.y.left = element_text(color = "#262626"),
    axis.title.y.right = element_text(color = "#7652A5"),
    legend.position = "bottom",
    legend.text = element_text(size = 12),
    plot.margin = margin(0, 2, 2, 2)
  )

################################################################################
# 8. Combine and save
################################################################################

top_row <- ggarrange(
  A,
  B,
  ncol = 2,
  nrow = 1,
  widths = c(1, 1),
  align = "hv"
)

final_figure <- ggarrange(
  top_row,
  C,
  ncol = 1,
  nrow = 2,
  heights = c(1.1, 0.75),
  align = "v"
)

print(final_figure)

ggsave(
  filename = file.path(
    fig_dir,
    "Fig2_urchin_dives_bouts_historical_extent.png"
  ),
  plot = final_figure,
  width = 12,
  height = 10,
  dpi = 600,
  bg = "white"
)