# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) 

if (exists(".rs.Env")) {
  rm(.rs.Env)
}

# Set target options:
tar_option_set(
  packages = c("tidyverse", "ggmap", "sf", "vroom"), # Packages that your targets need for their tasks.
  format = "qs", # Optionally set the default storage format. qs is fast.
  error = "trim",
  controller = crew::crew_controller_local(workers = 4, seconds_idle = 60)
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source()

census_lookup <- fs::dir_ls("data_import/census_tables/amended", glob = "*.csv") |>
  tibble::tibble(path = _) |>
  dplyr::mutate(
    name = path |>
      fs::path_file() |>
      fs::path_ext_remove() |>
      janitor::make_clean_names()
  )


# Replace the target list below with your own:
list(

  # Read in data ------------------------------------------------------------
  ## Files ------------------------------------------------------------------
  tar_target(
    data_zone_boundaries_file,
    "data_import/SG_DataZoneBdry_2022/SG_DataZone_Bdry_2022.shp",
    format = "file"
    ),
  tar_target(
    intermediate_zone_boundaries_file,
    "data_import/SG_IntermediateZoneBdry_2022/SG_IntermediateZoneBdry_2022_EoR.shp",
    format = "file"
    ),
  tar_target(
    data_zone_lookup_file,
    "data_import/DataZone2022lookup_2026-05-07.csv",
    format = "file"
    ),
  
  # makes `census_[dataset name]` targets for all census files
  tarchetypes::tar_map(
    values = census_lookup,
    names = name,
    targets::tar_target(census_file, path, format = "file"),
    targets::tar_target(census, vroom::vroom(census_file, col_types = "ccci"))
  ),  
  ### Demographics ----------------------------------------------------------
  tar_target(
    population_file,
    "data_import/special-area-tables-mid-2022-to-mid-2024-11-dz.xlsx",
    format = "file"
  ),
  tar_target(
    census_age_file,
    "data_import/census_tables/amended/Age (20) by sex.csv",
    format = "file"
  ),
  tar_target(
    census_ethnicity_file,
    "data_import/census_tables/amended/Ethnic group.csv",
    format = "file"
  ),
  tar_target(
    child_poverty_file,
    "data_import/Priority Family Groups Dataset_Jan2026_Glasgow.xlsx",
    format = "file"
  ),
  
  
  ### Health ----------------------------------------------------------------
  
  ### Climate response ------------------------------------------------------
  tar_target(
    vacant_derelict_land_file,
    "data_import/Vacant_Derelict_Land/Vacant_Derelict_Land.shp",
    format = "file"
  ),
  
  ### Resilience ------------------------------------------------------------
  tar_target(
    access_healthy_hazards_index_file,
    "data_import/ahah_v5_1.csv",
    format = "file"
  ),
  
  ## Import data ------------------------------------------------------------
  tar_target(
    data_zone_boundaries_data,
    read_sf(data_zone_boundaries_file)
  ),
  tar_target(
    intermediate_zone_boundaries_data,
    read_sf(intermediate_zone_boundaries_file)
  ),
  tar_target(
    data_zone_lookup,
    vroom::vroom(data_zone_lookup_file)
  ),
  ### Demographics ----------------------------------------------------------
  tar_target(
    population_data,
    readxl::read_xlsx(population_file, sheet = "EW", skip = 2)
  ),
  
  tar_target(
    census_age_data,
    vroom::vroom(
      census_age_file,
      delim = ",", col_names = c("var", "dzcode", "age", "sex", "n"), skip = 1, col_types = c("cccci")
    ) |> 
      filter(!is.na(n))
  ),
  
  tar_target(
    census_ethnicity_data,
    vroom::vroom(
      census_ethnicity_file,
      delim = ",",
      col_names = c("dzcode", "ethn_group", "n"),
      col_types = "cci"
    ) |> 
      filter(!is.na(n))
  ),
  tar_target(
    child_poverty_data,
    readxl::read_xlsx(
      child_poverty_file,
      sheet = "Glasgow only"
    )
  ),
  
  ### Health ----------------------------------------------------------------
  
  
  ### Climate response ------------------------------------------------------
  tar_target(
    vacant_derelict_land_data,
    read_sf(vacant_derelict_land_file)
  ),
  
  ### Resilience ------------------------------------------------------------
  tar_target(
    access_healthy_hazards_index_data,
    vroom::vroom(access_healthy_hazards_index_file)
  )
)
