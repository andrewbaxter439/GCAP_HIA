health_life_expectancy_2011_stats <- function(life_expectancy_data,
                                              datazone11_population_data,
                                              data_zone11_lookup)
{
  pops_by_gender <- datazone11_population_data |>
    select(`Data zone code`, Sex, `Total population`) |>
    pivot_wider(names_from = Sex, values_from = `Total population`)
  
  life_expectancy_data |>
    mutate(
      `Data zone code` = glue::glue("S010{str_pad(`Datazone (numerical)`, width = 5, pad = '0')}")
    ) |>
    dplyr::left_join(pops_by_gender, by = join_by(`Data zone code`)) |>
    dplyr::left_join(data_zone11_lookup, by = join_by(`Data zone code` == DZ2011_Code)) |>
    select(MMWard_Name, `Data zone code`, `HLE(0) Females`, `HLE(0) Males`, Males, Females) |> 
    summarise(
      HLE_Female = weighted.mean(`HLE(0) Females`, w = Females),
      HLE_Male = weighted.mean(`HLE(0) Males`, w = Males),
      Females = sum(Females),
      Males = sum(Males),
      .by = c(MMWard_Name)
    )
}



ward_ahah_stats <- function(access_healthy_hazards_index_data,
                            data_zone_lookup,
                            dz_level_populations)
{
  data_zone_lookup |>
    select(DZ22_Code, MMWard_Name, MMWard_Code) |>
    left_join(access_healthy_hazards_index_data, by = join_by(DZ22_Code == lsoa21cd)) |>
    left_join(dz_level_populations, by = join_by(DZ22_Code == DZCode)) |>
    summarise(
      across(c(greenspace, NO2, SO2, PM10), \(x) weighted.mean(x, w = population)),
      population = sum(population),
      .by = c(MMWard_Name, MMWard_Code)
    ) |>
    select(MMWard_Name, MMWard_Code, population, greenspace, NO2, SO2, PM10)
}



collate_health_stats <- function(healthy_hazard_stats, life_expectancy_stats, health_bad_health, access_healthy_hazards_dictionary) {
  
  healthy_hazard_stats |> 
    left_join(
      health_bad_health |> 
        select(
          MMWard_Name,
          MMWard_Code,
          health_bad_health = `'Bad' or 'Very bad' health_p`
        ),
      by = join_by(MMWard_Name, MMWard_Code)
    ) |> 
    left_join(life_expectancy_stats, by = join_by(MMWard_Name)) |> 
    pivot_longer(c(greenspace:HLE_Male), names_to = "Variable", values_to = "value") |> 
    mutate(
      w_pop = case_when(
        stringr::str_detect(Variable, "Male") ~ Males,
        stringr::str_detect(Variable, "Female") ~ Females,
        .default = population
      ),
      Glasgow_mean = weighted.mean(value, w = w_pop),
      .by = c(Variable)
    ) |> 
    left_join(access_healthy_hazards_dictionary) |> 
    select(MMWard_Name, MMWard_Code, Variable, Description, value, Glasgow_mean) |> 
    mutate(Description = case_when(
      Variable == "HLE_Female" ~ "Healthy life expectancy at birth for females",
      Variable == "HLE_Male" ~ "Healthy life expectancy at birth for males",
      Variable == "health_bad_health" ~ "Report 'bad' or 'very bad' health (%)",
      Variable == "greenspace" ~ "Passive Green Space (NDVI)\u00B2",
      .default = Description
    ) |> 
      stringr::str_replace_all("ugm3", "\u03BCg/m\u00B3") |> 
      forcats::fct_inorder(),
    centred_value = (value - Glasgow_mean),
    std_value = centred_value / max(abs(centred_value)),
    .by = Variable
    ) 
  
}


graph_ward_health_stats <- function(collated_health_stats, ward_name) {
  
  effect_directions <- tibble::tribble(
    ~Variable, ~dir,
    "greenspace", 1,
    "NO2", -1,
    "SO2", -1,
    "PM10", -1,
    "health_bad_health", -1,
    "HLE_Female", 1,
    "HLE_Male", 1
  )
  
  collated_health_stats |> 
    left_join(effect_directions, by = join_by(Variable)) |> 
    mutate(std_value = std_value * dir) |> 
    filter(MMWard_Name == ward_name) |> 
    ggplot(aes(std_value, Description)) +
    geom_point(aes(x = 0, shape = "Glasgow average"), size = 3, colour = "violet") +
    geom_point() +
    scale_shape_manual(name = NULL, values = c(`Glasgow average` = 18)) +
    scale_y_discrete(name = NULL, limits = rev) +
    scale_x_continuous(
      glue::glue("{ward_name} relative to wider Glasgow"),
      breaks = c(-1, -0.5, 0.5, 1),
      limits = c(-1,1),
      minor_breaks = 0,
      labels = c("", "Poorer than\nGlasgow average", "Better than\nGlasgow average", "")
    ) +
    theme_minimal() +
    labs(caption = paste(
      "\u00B2NVDI: Normalised Difference Vegetation Index derived from satellite imagery.",
      "Higher NDVI values indicate greater vegetation density and greenness.")) +
    theme(
      legend.position = "top",
      axis.title.x = element_text(margin = margin(0.2,0,0.2,0, "cm")),
      plot.caption = element_text(hjust = 1, size = 6),
      legend.margin = margin(b = 0.1, unit = "cm"),
      plot.margin = margin(0.2, 0.2, 0.2, 0.2, "cm"),
      legend.box.spacing = unit(0, "cm"),
      panel.grid.minor.x = element_line(colour = "grey", linewidth = 1)
      )
  
}
