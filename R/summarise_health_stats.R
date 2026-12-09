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
      .by = c(MMWard_Name)
    )
}



ward_ahah_stats <- function(access_healthy_hazards_index_data,
                            data_zone_lookup,
                            dz_level_populations)
{
  data_zone_lookup |>
    select(DZ22_Code, MMWard_Name, MMWard_Code) |>
    left_join(access_healthy_hazards_index_data,
              by = join_by(DZ22_Code == lsoa21cd)) |>
    left_join(dz_level_populations, by = join_by(DZ22_Code == DZCode)) |>
    summarise(
      across(where(is.numeric), \(x) weighted.mean(x, w = population)),
      population = sum(population),
      .by = c(MMWard_Name, MMWard_Code)
    ) |>
    select(MMWard_Name,
           MMWard_Code,
           population,
           greenspace,
           NO2,
           SO2,
           PM10)
}

