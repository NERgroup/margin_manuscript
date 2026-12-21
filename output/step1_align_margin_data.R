# jogsmith@ucsc.edu

rm(list = ls())

################################################################################
# About
# Process margin data
# Align transects to sustained stipitate macroalgal occurrence, defined as
# three consecutive positive 5 m segments:
#   0  = first segment in a qualifying three-segment run
#   <0 = barren side of the sustained margin
#   >0 = forest side of the sustained margin
#
################################################################################

# Load packages and set directories

librarian::shelf(
  tidyverse
)

# set dir
datin <- "/Volumes/enhydra/data/kelp_recovery/MBA_kelp_forest_database"
datout <- here::here("output", "margin_data", "Processed")
fig_dir <- here::here("figures")
dir.create(datout, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# load data
margin_dat_raw <- read_csv(
  file.path(datin, "processed/margin_combined_datav2.csv"),
  show_col_types = FALSE
)

################################################################################
# Basic cleaning + define variables
################################################################################

margin_dat <- margin_dat_raw %>%
  mutate(
    date = as.Date(date)
  )

################################################################################
# Define segment-level macroalgal presence
#
# A segment is positive if any of these fields indicate stipitate macroalgae:
#   - n_macro_plants > 0
#   - den_nereocystis > 0
#   - den_laminaria_setchellii > 0
#   - den_pterygophora > 0
#
# Missing values count as absence for this operational definition.
################################################################################

margin_dat <- margin_dat %>%
  mutate(
    macro_present = case_when(
      coalesce(n_macro_plants, 0) > 0 ~ TRUE,
      coalesce(den_nereocystis, 0) > 0 ~ TRUE,
      coalesce(den_laminaria_setchellii, 0) > 0 ~ TRUE,
      coalesce(den_pterygophora, 0) > 0 ~ TRUE,
      TRUE ~ FALSE
    )
  )

################################################################################
# Find one-, two-, and three-segment candidate margins per transect
#
# Grouping keys: site + date + transect
################################################################################

segment_spacing <- 5

alignment_by_transect <- margin_dat %>%
  group_by(site, date, transect) %>%
  arrange(segment, .by_group = TRUE) %>%
  mutate(
    starts_two = macro_present &
      lead(macro_present, default = FALSE) &
      coalesce(
        lead(segment, default = NA_real_) == segment + segment_spacing,
        FALSE
      ),
    starts_three = starts_two &
      lead(macro_present, n = 2, default = FALSE) &
      coalesce(
        lead(segment, n = 2, default = NA_real_) ==
          segment + 2 * segment_spacing,
        FALSE
      )
  ) %>%
  summarize(
    has_macroalgae = any(macro_present, na.rm = TRUE),
    has_barren = any(!macro_present, na.rm = TRUE),
    margin_segment_1 = if (any(macro_present, na.rm = TRUE)) {
      min(segment[macro_present], na.rm = TRUE)
    } else {
      NA_real_
    },
    margin_segment_2 = if (any(starts_two, na.rm = TRUE)) {
      min(segment[starts_two], na.rm = TRUE)
    } else {
      NA_real_
    },
    margin_segment_3 = if (any(starts_three, na.rm = TRUE)) {
      min(segment[starts_three], na.rm = TRUE)
    } else {
      NA_real_
    },
    .groups = "drop"
  )

transect_check <- alignment_by_transect %>%
  mutate(
    crosses_margin = has_macroalgae & has_barren,
    has_three_segment_margin = !is.na(margin_segment_3)
  )

alignment_support <- transect_check %>%
  filter(crosses_margin) %>%
  summarize(
    crossing_transects = n(),
    with_two_consecutive = sum(!is.na(margin_segment_2)),
    with_three_consecutive = sum(has_three_segment_margin),
    retained_for_analysis = sum(has_three_segment_margin)
  )

alignment_support

transects_keep <- transect_check %>%
  filter(crosses_margin, has_three_segment_margin)

transects_drop <- transect_check %>%
  filter(!crosses_margin | !has_three_segment_margin)

print(transects_drop)

margin_dat <- margin_dat %>%
  left_join(
    alignment_by_transect %>%
      select(
        site,
        date,
        transect,
        margin_segment_1,
        margin_segment_2,
        margin_segment_3
      ),
    by = c("site", "date", "transect")
  ) %>%
  mutate(
    margin_segment = margin_segment_3,
    dist_from_margin = segment - margin_segment
  )

################################################################################
# Calculate response variables
################################################################################

margin_dat <- margin_dat %>%
  mutate(
    prop_concealed = case_when(
      is.na(den_purple_urchin) ~ NA_real_,
      den_purple_urchin <= 0 ~ NA_real_,
      TRUE ~ den_purple_conceiled / den_purple_urchin
    ),
    prop_concealed = case_when(
      is.na(prop_concealed) ~ NA_real_,
      prop_concealed < 0 ~ 0,
      prop_concealed > 1 ~ 1,
      TRUE ~ prop_concealed
    )
  )

# Keep transects with both sides of the margin and a qualifying three-segment run
################################################################################

margin_crossers <- margin_dat %>%
  semi_join(transects_keep, by = c("site", "date", "transect"))

################################################################################
# Trim to a common window around the margin for cleaner comparison
################################################################################

plot_window <- 40

margin_plot_dat <- margin_crossers %>%
  filter(
    dist_from_margin >= -plot_window,
    dist_from_margin <=  plot_window
  )

################################################################################
# Create a transect ID for plotting
################################################################################

margin_plot_dat <- margin_plot_dat %>%
  mutate(
    transect_id = str_c(site, date, "T", transect, sep = "_")
  )


write_csv(margin_plot_dat, file.path(datout,"margin_data.csv"))

################################################################################
# Step 14 - supplementary comparison of margin definitions
################################################################################

alignment_comparison_dat <- margin_crossers %>%
  pivot_longer(
    cols = c(margin_segment_1, margin_segment_2, margin_segment_3),
    names_to = "alignment",
    values_to = "margin_origin"
  ) %>%
  mutate(
    alignment = recode(
      alignment,
      margin_segment_1 = "First positive segment",
      margin_segment_2 = "Two consecutive",
      margin_segment_3 = "Three consecutive"
    ),
    alignment = factor(
      alignment,
      levels = c(
        "First positive segment",
        "Two consecutive",
        "Three consecutive"
      )
    ),
    dist_from_margin = segment - margin_origin,
    macro_density =
      coalesce(den_nereocystis, 0) +
      coalesce(den_laminaria_setchellii, 0) +
      coalesce(den_pterygophora, 0)
  ) %>%
  filter(
    dist_from_margin >= -plot_window,
    dist_from_margin <= plot_window
  ) %>%
  pivot_longer(
    cols = c(
      macro_density,
      prop_concealed,
      den_purple_urchin,
      mean_gonad_index
    ),
    names_to = "metric",
    values_to = "value"
  )

alignment_comparison_summary <- alignment_comparison_dat %>%
  group_by(alignment, dist_from_margin, metric) %>%
  summarize(
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    n = sum(!is.na(value)),
    se = sd / sqrt(n),
    .groups = "drop"
  ) %>%
  filter(n > 0) %>%
  mutate(
    mean_plot = if_else(metric == "macro_density", log1p(mean), mean),
    se_plot = if_else(
      metric == "macro_density",
      log1p(mean + se) - log1p(mean),
      se
    ),
    metric = recode(
      metric,
      macro_density = "Macroalgal density",
      prop_concealed = "Behavior",
      den_purple_urchin = "Urchin density",
      mean_gonad_index = "Gonad index"
    ),
    metric = factor(
      metric,
      levels = c(
        "Macroalgal density",
        "Behavior",
        "Urchin density",
        "Gonad index"
      )
    )
  )

alignment_sensitivity_plot <- ggplot(
  alignment_comparison_summary,
  aes(
    x = dist_from_margin,
    y = mean_plot,
    color = alignment,
    fill = alignment,
    group = alignment
  )
) +
  annotate(
    "rect",
    xmin = -Inf,
    xmax = 0,
    ymin = -Inf,
    ymax = Inf,
    fill = "#7570B3",
    alpha = 0.12
  ) +
  annotate(
    "rect",
    xmin = 0,
    xmax = Inf,
    ymin = -Inf,
    ymax = Inf,
    fill = "#1B9E77",
    alpha = 0.12
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    linewidth = 0.8,
    color = "black"
  ) +
  geom_ribbon(
    aes(
      ymin = mean_plot - se_plot,
      ymax = mean_plot + se_plot
    ),
    alpha = 0.15,
    color = NA
  ) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.7) +
  scale_color_manual(
    values = c(
      "First positive segment" = "#333333",
      "Two consecutive" = "#7570B3",
      "Three consecutive" = "#1B9E77"
    ),
    breaks = c("First positive segment", "Two consecutive", "Three consecutive")
  ) +
  scale_fill_manual(
    values = c(
      "First positive segment" = "#333333",
      "Two consecutive" = "#7570B3",
      "Three consecutive" = "#1B9E77"
    ),
    breaks = c("First positive segment", "Two consecutive", "Three consecutive")
  ) +
  scale_x_continuous(breaks = seq(-plot_window, plot_window, by = 10)) +
  scale_y_continuous(breaks = scales::breaks_pretty(n = 3)) +
  facet_wrap(
    ~ metric,
    ncol = 1,
    scales = "free_y",
    labeller = labeller(
      metric = c(
        "Macroalgal density" =
          "Macroalgal density [log(x + 1)\n(no. stipe per 10m²)]",
        "Behavior" = "Proportion of concealed sea urchins",
        "Urchin density" =
          "Purple urchin density\n(no. indiv. per 10m²)",
        "Gonad index" = "Gonad index"
      )
    )
  ) +
  labs(
    title = "Sensitivity to margin definition",
    subtitle = paste(
      "Same",
      alignment_support$retained_for_analysis,
      "transects; criteria require 1, 2, or 3 positive segments"
    ),
    x = "Distance from macroalgal margin (m)",
    y = NULL,
    color = NULL,
    fill = NULL
  ) +
  theme_bw() +
  theme(
    axis.text = element_text(size = 10, color = "black"),
    axis.title = element_text(size = 11, color = "black"),
    plot.title = element_text(size = 12, face = "bold", color = "black"),
    plot.subtitle = element_text(size = 9, color = "black"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(colour = "black"),
    legend.position = "bottom",
    legend.key = element_blank(),
    legend.text = element_text(size = 9, color = "black"),
    strip.background = element_blank(),
    strip.text = element_text(
      size = 10,
      face = "bold",
      hjust = 0,
      color = "black"
    ),
    plot.margin = margin(5, 8, 5, 8)
  )

ggsave(
  here::here("figures", "FigS1_margin_alignment_sensitivity.png"),
  alignment_sensitivity_plot,
  width = 6.5,
  height = 10,
  dpi = 600,
  bg = "white"
)

alignment_sensitivity_plot

