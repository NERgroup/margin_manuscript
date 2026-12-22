# Fig. 5: exploratory optimal-foraging payoff model
#
# This is an operational payoff index, not a full energetic-rate model:
# the available data do not include prey energy content or otter search,
# capture, and handling times. Gonad index represents relative prey reward;
# concealment is varied as a sensitivity parameter for accessibility.

library(dplyr)
library(ggplot2)
library(here)
library(readr)
library(tidyr)
library(purrr)

margin_path <- here("output", "margin_data", "Processed", "margin_data.csv")
output_dir <- here("output", "margin_data", "Processed")
figure_dir <- here("figures")

if (!file.exists(margin_path)) {
  stop("Margin data not found: ", margin_path)
}

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

margin_data <- read_csv(margin_path, show_col_types = FALSE)

required_columns <- c(
  "site", "transect_id", "dist_from_margin", "den_purple_urchin",
  "prop_concealed", "mean_gonad_index"
)
missing_columns <- setdiff(required_columns, names(margin_data))
if (length(missing_columns) > 0) {
  stop("Required columns missing: ", paste(missing_columns, collapse = ", "))
}

# A zero-density segment has zero prey reward even when concealment or gonad
# measurements are unavailable. Positive-density segments require both.
payoff_data <- margin_data %>%
  filter(between(dist_from_margin, -40, 40), !is.na(den_purple_urchin)) %>%
  mutate(
    accessible_fraction = case_when(
      den_purple_urchin <= 0 ~ 1,
      !is.na(prop_concealed) ~ pmax(0, 1 - prop_concealed),
      TRUE ~ NA_real_
    ),
    reward_per_urchin = case_when(
      den_purple_urchin <= 0 ~ 0,
      !is.na(mean_gonad_index) ~ mean_gonad_index,
      TRUE ~ NA_real_
    ),
    margin_zone = case_when(
      dist_from_margin < 0 ~ "Barren side",
      dist_from_margin == 0 ~ "Margin",
      dist_from_margin > 0 ~ "Forest side"
    )
  ) %>%
  filter(!is.na(accessible_fraction), !is.na(reward_per_urchin))

if (nrow(payoff_data) == 0) {
  stop("No complete observations available to calculate the payoff index.")
}

# lambda = 0 ignores concealment; lambda = 1 treats the exposed fraction as
# fully accessible; lambda = 0.5 is an intermediate accessibility penalty.
penalty_values <- c(0, 0.5, 1)
penalty_labels <- c(
  "No concealment penalty",
  "Intermediate penalty",
  "Full exposed-fraction penalty"
)

site_profile <- payoff_data %>%
  crossing(concealment_penalty = penalty_values) %>%
  mutate(
    payoff_index = den_purple_urchin * reward_per_urchin *
      accessible_fraction^concealment_penalty
  ) %>%
  group_by(site, dist_from_margin, concealment_penalty) %>%
  summarize(site_mean_index = mean(payoff_index), .groups = "drop")

profile <- site_profile %>%
  group_by(dist_from_margin, concealment_penalty) %>%
  summarize(
    mean_payoff_index = mean(site_mean_index),
    n_sites = n_distinct(site),
    .groups = "drop"
  )

# Resample whole sites so repeated distance measurements within a site remain
# together. The interval describes sampling variation among surveyed sites.
set.seed(5841)
n_boot <- 1000
site_ids <- unique(site_profile$site)

bootstrap_profile <- map_dfr(seq_len(n_boot), function(iteration) {
  sampled_sites <- sample(site_ids, length(site_ids), replace = TRUE)

  map2_dfr(sampled_sites, seq_along(sampled_sites), function(site_id, draw_id) {
    site_profile %>%
      filter(site == site_id) %>%
      mutate(bootstrap_site = draw_id)
  }) %>%
    group_by(dist_from_margin, concealment_penalty) %>%
    summarize(estimate = mean(site_mean_index), .groups = "drop") %>%
    mutate(iteration = iteration)
})

profile_intervals <- bootstrap_profile %>%
  group_by(dist_from_margin, concealment_penalty) %>%
  summarize(
    lower = quantile(estimate, 0.025, na.rm = TRUE),
    upper = quantile(estimate, 0.975, na.rm = TRUE),
    .groups = "drop"
  )

profile <- profile %>%
  left_join(profile_intervals, by = c("dist_from_margin", "concealment_penalty")) %>%
  mutate(
    concealment_scenario = factor(
      concealment_penalty,
      levels = penalty_values,
      labels = penalty_labels
    )
  )

zone_summary <- payoff_data %>%
  crossing(concealment_penalty = penalty_values) %>%
  mutate(
    payoff_index = den_purple_urchin * reward_per_urchin *
      accessible_fraction^concealment_penalty
  ) %>%
  group_by(site, margin_zone, concealment_penalty) %>%
  summarize(site_mean_index = mean(payoff_index), .groups = "drop") %>%
  group_by(margin_zone, concealment_penalty) %>%
  summarize(
    mean_payoff_index = mean(site_mean_index),
    n_sites = n_distinct(site),
    .groups = "drop"
  ) %>%
  mutate(
    concealment_scenario = factor(
      concealment_penalty,
      levels = penalty_values,
      labels = penalty_labels
    )
  )

fig5 <- ggplot(
  profile,
  aes(x = dist_from_margin, y = mean_payoff_index)
) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
  geom_line() +
  geom_point() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~ concealment_scenario, ncol = 1, scales = "fixed") +
  scale_x_continuous(breaks = seq(-40, 40, by = 10)) +
  labs(
    x = "Distance from macroalgal margin (m)",
    y = "Accessible-quality index\n(density × gonad index × accessibility)",
    title = "Relative urchin payoff across the margin",
    subtitle = "Site-bootstrap 95% intervals; index is not net energy per time"
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(size = 9)
  )

write_csv(
  profile,
  file.path(output_dir, "Fig5_payoff_index_by_distance.csv")
)
write_csv(
  zone_summary,
  file.path(output_dir, "Fig5_payoff_index_by_zone.csv")
)
ggsave(
  file.path(figure_dir, "Fig5_optimal_foraging_model.png"),
  fig5,
  width = 8,
  height = 8,
  dpi = 600,
  bg = "white"
)

fig5
