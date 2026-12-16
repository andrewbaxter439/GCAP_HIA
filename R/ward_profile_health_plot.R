# Ward profile module: health plot ------------------------------------------------
#
# Restyled version of graph_ward_health_stats() for the ward profiles, using
# the same collated_health_stats target. The original function is unchanged.

# Direction of "better" for each health indicator (1 = higher is better).
# Used by the profile plot and the summary matrix shading.
health_profile_directions <- tibble::tribble(
  ~Variable, ~dir,
  "greenspace", 1,
  "NO2", -1,
  "SO2", -1,
  "PM10", -1,
  "health_bad_health", -1,
  "HLE_Female", 1,
  "HLE_Male", 1
)

#' Ward health indicators relative to the Glasgow average
#'
#' x = (ward value - Glasgow average) / largest |ward value - Glasgow average|
#' among the 23 wards (std_value from collate_health_stats()), flipped where
#' higher is worse so that right of 0 is always better.
graph_ward_health_profile <- function(collated_health_stats, ward_name) {

  plot_data <- collated_health_stats |>
    left_join(health_profile_directions, by = join_by(Variable)) |>
    mutate(
      std_value = std_value * dir,
      direction = if_else(std_value >= 0, "Better than Glasgow average", "Poorer than Glasgow average")
    ) |>
    filter(MMWard_Name == ward_name)

  ggplot(plot_data, aes(std_value, Description)) +
    annotate("rect", xmin = -1.05, xmax = 0, ymin = -Inf, ymax = Inf, fill = "#FDAE6B", alpha = 0.12) +
    annotate("rect", xmin = 0, xmax = 1.05, ymin = -Inf, ymax = Inf, fill = "#A1D99B", alpha = 0.15) +
    geom_vline(xintercept = 0, colour = "grey30", linewidth = 0.6) +
    geom_segment(aes(x = 0, xend = std_value, yend = Description, colour = direction), linewidth = 0.8) +
    geom_point(aes(colour = direction), size = 2.6) +
    annotate("text", x = -0.98, y = Inf, label = "\u2190 Poorer than Glasgow average",
             hjust = 0, vjust = 1.3, size = 2.7, colour = "#A63603") +
    annotate("text", x = 0.98, y = Inf, label = "Better than Glasgow average \u2192",
             hjust = 1, vjust = 1.3, size = 2.7, colour = "#1B6B35") +
    scale_colour_manual(
      values = c("Better than Glasgow average" = "#238B45",
                 "Poorer than Glasgow average" = "#D94801"),
      guide = "none"
    ) +
    scale_y_discrete(name = NULL, limits = rev, expand = expansion(add = c(0.6, 1.4))) +
    scale_x_continuous(
      glue::glue("{ward_name} relative to wider Glasgow: difference from the Glasgow average,\n",
                 "scaled so that 1 = the ward furthest from the average"),
      breaks = c(-1, -0.5, 0, 0.5, 1),
      labels = c("1", "0.5", "0\n(Glasgow average)", "0.5", "1"),
      limits = c(-1.05, 1.05)
    ) +
    labs(caption = paste(
      "Distance from the Glasgow average \u00f7 the largest such distance among Glasgow's 23 wards.",
      "\u00b2NDVI: Normalised Difference Vegetation Index derived from satellite imagery.",
      "Higher NDVI values indicate greater vegetation density and greenness.",
      sep = "\n"
    )) +
    theme_minimal(base_size = 8.5) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.title.x = element_text(margin = margin(0.2, 0, 0, 0, "cm"), size = 8),
      plot.caption = element_text(hjust = 0, colour = "grey35", size = 7),
      plot.caption.position = "plot",
      plot.margin = margin(0.2, 0.2, 0.2, 0.2, "cm")
    )

}
