# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) 

if (exists(".rs.Env")) {
  rm(.rs.Env)
}

# for debugging
# tar_make(callr_function = NULL, use_crew = FALSE, as_job = FALSE)

# Set target options:
tar_option_set(
  packages = c("tidyverse", "dplyr", "ggmap", "sf", "vroom"), # Packages that your targets need for their tasks.
  format = "qs", # Optionally set the default storage format. qs is fast.
  error = "trim",
  # debug = "demographic_stats",
  # cue = tar_cue(mode = "never"),
  controller = crew::crew_controller_local(workers = 6, seconds_idle = 60)
)

# Run the R scripts in the R/ folder with your custom functions:
tar_source()

census_lookup <- fs::dir_ls("data_import/census_tables/amended", glob = "*.parquet") |>
  tibble::tibble(path = _) |>
  dplyr::mutate(
    name = path |>
      fs::path_file() |>
      fs::path_ext_remove() |>
      janitor::make_clean_names()
  )

glasgow_wards_and_codes <- tibble::tribble(
                  ~MMWard_Name, ~MMWard_Code,
              "Greater Pollok",  "S13002969",
           "Newlands/Auldburn",  "S13002968",
                   "Cardonald",  "S13002970",
                       "Govan",  "S13002971",
               "Pollokshields",  "S13002972",
           "Southside Central",  "S13002974",
                    "Langside",  "S13002973",
                        "Linn",  "S13002967",
                      "Calton",  "S13002975",
                 "Shettleston",  "S13002985",
                 "Baillieston",  "S13002986",
                  "North East",  "S13003133",
                 "East Centre",  "S13002984",
       "Springburn/Robroyston",  "S13002983",
                       "Canal",  "S13002982",
                  "Dennistoun",  "S13002988",
     "Anderston/City/Yorkhill",  "S13002976",
                    "Hillhead",  "S13002977",
                    "Maryhill",  "S13002981",
     "Partick East/Kelvindale",  "S13002989",
               "Victoria Park",  "S13002978",
    "Garscadden/Scotstounhill",  "S13002979",
       "Drumchapel/Anniesland",  "S13002980"
)
# Replace the target list below with your own:
list(
  
  tar_target(
    ward,
    glasgow_wards_and_codes$MMWard_Name,
    iteration = "vector"
  ),
  
  # Read in data ------------------------------------------------------------
  ## Files ------------------------------------------------------------------
  
  ### Boundaries and codes --------------------------------------------------
  # https://ckan.publishing.service.gov.uk/dataset/2022-data-zone-boundaries/resource/352429a1-8471-497a-b913-a5d0bdc9f3b4
  tar_target(
    data_zone_boundaries_file,
    "data_import/SG_DataZoneBdry_2022/SG_DataZone_Bdry_2022.shp",
    format = "file",
    deployment = "main"
    ),
  # https://ckan.publishing.service.gov.uk/dataset/intermediate-zone-boundaries-2022/resource/fb6bbefe-1ad8-473e-a86a-83bb30e977e1
  tar_target(
    intermediate_zone_boundaries_file,
    "data_import/SG_IntermediateZoneBdry_2022/SG_IntermediateZoneBdry_2022_EoR.shp",
    format = "file",
    deployment = "main"
    ),
  # https://osdatahub.os.uk/data/downloads/open/BoundaryLine
  tar_target(
    ward_boundaries_file,
    "data_import/regions/WD_DEC_2022_UK_BGC.shp",
    format = "file",
    deployment = "main"
  ),

  # https://opendata.scot/datasets/scottish+government-2022+data+zone+lookup/
  tar_target(
    data_zone_lookup_file,
    "data_import/DataZone2022lookup_2026-05-07.csv",
    format = "file",
    deployment = "main"
    ),
  
  # https://opendata.scot/datasets/scottish+government-2011+data+zone+lookup/
  tar_target(
    data_zone11_lookup_file,
    "data_import/dz11_ward_codes.csv",
    format = "file",
    deployment = "main"
    ),
  
  ### Area markers ----------------------------------------------------------
  # https://climatereadyclyde.org.uk/climate-vulnerability-map/
  tar_target(
    flood_areas_file,
    "data_import/ExportedData/sepa_and_simd_20.gpkg",
    format = "file",
    deployment = "main"
  ),
  
  tar_target(
    heat_areas_file,
    "data_import/ExportedData/simd_20_and_heat_45shp.gpkg",
    format = "file",
    deployment = "main"
  ),
  
  # https://osdatahub.os.uk/data/downloads/open/OpenGreenspace
  tar_target(
    greenspace_file,
    "data_import/OS Open Greenspace (ESRI Shape File) NS/data/NS_GreenspaceSite.shp",
    format = "file",
    deployment = "main"
  ),

  # https://data.glasgow.gov.uk/datasets/GlasgowGIS::vacant-derelict-land-1/explore
  tar_target(
    vacant_derelict_land_file,
    "data_import/Vacant_Derelict_Land/Vacant_Derelict_Land.shp",
    format = "file",
    deployment = "main"
  ),
    
  
  ### Demographics ----------------------------------------------------------
  # https://statistics.ukdataservice.ac.uk/dataset/scotland-s-census-2022-uv103-age-by-single-year/resource/cd2350b1-3624-41fa-8dea-05cc59fa011e
  # makes `census_[dataset name]` targets for all census files
  tarchetypes::tar_map(
    values = census_lookup,
    names = name,
    targets::tar_target(census_file, path, format = "file",
                        deployment = "main"),
    targets::tar_target(census, arrow::read_parquet(census_file) |> collect(),
    deployment = "main")
    # targets::tar_target(census, vroom::vroom(census_file, delim = ",") |> 
    #                       mutate(n = as.integer(n)))
  ),  
  # https://researchdata.gla.ac.uk/2151/
  tar_target(
    child_poverty_file,
    "data_import/Priority Family Groups Dataset_Jan2026_Glasgow.xlsx",
    format = "file",
    deployment = "main"
  ),
  
  ### Population ----------------------------------------------------------
  # https://www.nrscotland.gov.uk/publications/other-geographies-mid-2011-to-mid-2024-2022-data-zones/
  tar_target(
    ward_population_file,
    "data_import/special-area-tables-mid-2022-to-mid-2024-11-dz.xlsx",
    format = "file",
    deployment = "main"
  ),
  # https://www.nrscotland.gov.uk/publications/small-area-population-estimates-mid-2024-2022-data-zones/
  tar_target(
    datazone_population_file,
    "data_import/sape-2024-22dz-data.xlsx",
    format = "file",
    deployment = "main"
  ),
  # https://www.nrscotland.gov.uk/publications/small-area-population-estimates-mid-2022/
  tar_target(
    datazone11_population_file,
    "data_import/sape-2022-11dz-corrected.xlsx",
    format = "file",
    deployment = "main"
  ),
  
  
  ### Health ----------------------------------------------------------------
  # https://www.macs.hw.ac.uk/~andrewc/THISLE/
  tar_target(
    life_expectancy_file,
    "data_import/THISLEdataHLE2026-06-19.xlsx",
    format = "file",
    deployment = "main"
  ),
  
  ### Resilience ------------------------------------------------------------
  # https://data.geods.ac.uk/dataset/access-to-healthy-assets-hazards-ahah
  tar_target(
    access_healthy_hazards_index_file,
    "data_import/ahah_v5_1.csv",
    format = "file",
    deployment = "main"
  ),
  
  # https://data.geods.ac.uk/dataset/access-to-healthy-assets-hazards-ahah
  tar_target(
    access_healthy_hazards_dictionary_file,
    "data_import/dictionary_ahah_v5.csv",
    format = "file",
    deployment = "main"
  ),
  
  ## Import data ------------------------------------------------------------
  ### Boundaries and codes --------------------------------------------------
  tar_target(
    data_zone_boundaries_data,
    read_sf(data_zone_boundaries_file),
    deployment = "main"
  ),
  tar_target(
    intermediate_zone_boundaries_data,
    read_sf(intermediate_zone_boundaries_file),
    deployment = "main"
  ),
  tar_target(
    ward_boundaries_data,
    read_sf(ward_boundaries_file) |> 
      right_join(glasgow_wards_and_codes, by = join_by(WD22CD == MMWard_Code))
  ),
  tar_target(
    vacant_derelict_land_data,
    read_sf(vacant_derelict_land_file),
    deployment = "main"
  ),
  tar_target(
    heat_areas_data,
    sf::read_sf(heat_areas_file),
    deployment = "main"
  ),
  tar_target(
    flood_areas_data,
    sf::read_sf(flood_areas_file) |> 
      filter(Proper_O_L == "Glasgow City"),
    deployment = "main"
  ),
  tar_target(
    greenspace_areas_data,
    sf::read_sf(greenspace_file),
    deployment = "main"
  ),
  tar_target(
    data_zone_lookup,
    vroom::vroom(data_zone_lookup_file) |> 
      filter(MMWard_Code %in% glasgow_wards_and_codes$MMWard_Code)
  ),
  tar_target(
    data_zone11_lookup,
    vroom::vroom(data_zone11_lookup_file) |> 
      filter(MMWard_Code %in% glasgow_wards_and_codes$MMWard_Code)
  ),
  
  ### Population ------------------------------------------------------------
  tar_target(
    ward_population_data,
    readxl::read_xlsx(ward_population_file, sheet = "EW", skip = 3),
    deployment = "main"
  ),
  tar_target(
    datazone_population_data,
    readxl::read_xlsx(datazone_population_file, sheet = "2024", skip = 2),
    deployment = "main"
  ),
  tar_target(
    datazone11_population_data,
    readxl::read_xlsx(datazone11_population_file, sheet = "Table 1", skip = 3) |> 
      filter(`Council area name` == "Glasgow City"),
    deployment = "main"
  ),
  
  
  ### Demographics ----------------------------------------------------------
  tar_target(
    child_poverty_data,
    readxl::read_xlsx(
      child_poverty_file,
      sheet = "Glasgow only"
    ),
    deployment = "main"
  ),
  
  
  tar_target(
    ward_level_populations,
    ward_population_data |>
      filter(
        `Electoral Ward 2022 Code` %in% glasgow_wards_and_codes$MMWard_Code,
        Year == 2024,
        Sex == "Persons"
      ) |>
      select(
        ward = `Electoral Ward 2022 Name`,
        code = `Electoral Ward 2022 Code`,
        population = `All ages`
      ),
    deployment = "main"
  ), 
  tar_target(
    dz_level_populations,
    datazone_population_data |>
      filter(`Council area name` == "Glasgow City", Sex == "Persons") |>
      select(DZCode = `Data zone code`, population = `Total population`),
    deployment = "main"
  ), 
  tar_target(
    dem_perc_disabled,
    census_disability |>
      summarise_census_data_by_ward(
        data_zone_lookup,
        "Disabled",
        (
          `Day-to-day activities limited a lot` + `Day-to-day activities limited a little`
        ), 
        `All people`,
      ),
    deployment = "main"
  ), 
  tar_target(
    dem_perc_unemployed,
    census_economic_activity |>
      summarise_census_data_by_ward(
        data_zone_lookup,
        "Unemployed",
        (`Economically Active (excluding full-time students) - Unemployed - Available for work` +
           `Economically inactive - Long term sick or disabled` +
           `Economically inactive - Looking after home/ family` +
           `Economically inactive - Other`
        ), 
        `All people aged 16 and over`
      ),
    deployment = "main"
  ), 
  tar_target(
    dem_perc_non_white_ethn,
    census_ethnic_group |>
      summarise_census_data_by_ward(
        data_zone_lookup, 
        "Non-white ethnicity",
        (`All People` - `White: Total`), 
        `All People`
      ),
    deployment = "main"
  ), 
  tar_target(
    dem_perc_limited_english,
    census_english_language_skills  |>
      summarise_census_data_by_ward(
        data_zone_lookup,
        "Limited or no English language skills",
        (`Limited English skills` + `No skills in English`), 
        `All people aged 3 and over`
      ),
    deployment = "main"
  ), 
  
  tar_target(
    dem_perc_low_income,
    child_poverty_data |> 
      mutate(MMWard_Code = WD24CD, MMWard_Name = WardNameCENSUSData, 
             `Children living in low income households_N` = `Rel low income 2022` * all_16y,
             `Children living in low income households_p` = `Rel low income 2022`,
             `Children living in low income households_rank` = min_rank(`Children living in low income households_p`),
             `Children living in low income households_(%)` = sprintf("%.1f%%", `Rel low income 2022` * 100),
             .keep = "none"),
    deployment = "main"
  ),
  tar_target(
    dem_perc_u16lone_family,
    child_poverty_data |> 
      mutate(MMWard_Code = WD24CD, MMWard_Name = WardNameCENSUSData, 
             `Under 16s living in lone parent families_N` = Lone_child16_N,
             `Under 16s living in lone parent families_p` = Lone_child16_Per / 100,
             `Under 16s living in lone parent families_rank` = min_rank(Lone_child16_Per),
             `Under 16s living in lone parent families_(%)` = sprintf("%.1f%%", Lone_child16_Per),
             .keep = "none"),
    deployment = "main"
  ),
  ### Health ----------------------------------------------------------------
  tar_target(
    life_expectancy_data,
    readxl::read_xlsx(life_expectancy_file, sheet = 2) |> 
      filter(`LA Name` == "Glasgow City")
  ),
  
  
  
  tar_target(
    health_bad_health,
    census_general_health  |>
      summarise_census_data_by_ward(
        data_zone_lookup,
        "'Bad' or 'Very bad' health",
        (`Bad` + `Very bad`),
        `All people`
      )
  ), 
  
  
  tar_target(
    life_expectancy_stats,
    health_life_expectancy_2011_stats(life_expectancy_data, datazone11_population_data, data_zone11_lookup)
  ),
  
  tar_target(
    healthy_hazard_stats,
    ward_ahah_stats(access_healthy_hazards_index_data,
                    data_zone_lookup,
                    dz_level_populations)
  ),
  
  tar_target(
    collated_health_stats,
    collate_health_stats(
      healthy_hazard_stats,
      life_expectancy_stats,
      health_bad_health,
      access_healthy_hazards_dictionary
    )
  ), 

  
  ### Resilience ------------------------------------------------------------
  tar_target(
    access_healthy_hazards_index_data,
    vroom::vroom(access_healthy_hazards_index_file) |> 
      filter(lsoa21cd %in% data_zone_lookup$DZ22_Code)
  ),
  tar_target(
    access_healthy_hazards_dictionary,
    vroom::vroom(access_healthy_hazards_dictionary_file)
  ),
  
  ## Tables and graphs ---------------------------------------------------------
  tar_target(
    ward_demographic_table,
    dem_perc_unemployed |>
      filter(MMWard_Name == ward) |>
      left_join(dem_perc_disabled) |>
      left_join(dem_perc_non_white_ethn) |>
      left_join(dem_perc_limited_english) |>
      left_join(dem_perc_low_income) |>
      left_join(dem_perc_u16lone_family) |>
      select(-MMWard_Code, -ends_with("_p")) |>
      mutate(across(everything(), as.character)) |>
      pivot_longer(
        -MMWard_Name,
        names_to = c("var", "metric"),
        values_to = "val",
        names_sep = "_"
      ) |>
      pivot_wider(names_from = metric, values_from = val) |>
      select(` ` = var, `(%)`, `Rank (within Glasgow)` = rank) |>
      flextable::flextable() |>
      flextable::separate_header("_") |>
      flextable::style(
        pr_p = officer::fp_par(padding.bottom = 2, padding.top = 2),
        pr_c = officer::fp_cell(margin.left = 5, margin.right = 5)
      ) |>
      flextable::set_table_properties(layout = "autofit"),
    map(ward),
    iteration = "list"
  ), 
  tar_target(
    access_healthy_hazards_table,
    data_zone_lookup |> 
      select(DZ22_Code, MMWard_Name, MMWard_Code) |> 
      left_join(access_healthy_hazards_index_data, by = join_by(DZ22_Code == lsoa21cd)) |> 
      left_join(dz_level_populations, by = join_by(DZ22_Code == DZCode)) |> 
      summarise(across(where(is.numeric), \(x) weighted.mean(x, w = population)), .by = c(MMWard_Name, MMWard_Code)) |> 
      select(MMWard_Name, MMWard_Code, 
             bluespace,
             dentist,
             GP,
             hospital,
             pharmacy,
             greenspace,
             greenspace_active,
             NO2,
             SO2,
             PM10,
             fast_food,
             gambling,
             pub_bar,
             tobacco,
             leisure
      ) |> 
      pivot_longer(-c(MMWard_Name, MMWard_Code), names_to = "Variable", values_to = "Mean") |> 
      left_join(access_healthy_hazards_dictionary, by = join_by(Variable)) |> 
      mutate(`Rank (within Glasgow)` = case_when(
        Variable %in% c("NO2", "SO2", "PM10", "fast_food", "gambling", "pub_bar", "tobacco") ~
          min_rank(-Mean),
        .default = min_rank(Mean)), .by = c(Variable)) |> 
      filter(MMWard_Name == ward) |> 
      select(`Hazard or Health indicator` = Description, Mean, `Rank (within Glasgow)`) |> 
      flextable::flextable() |>
      flextable::separate_header("_") |>
      flextable::set_table_properties(layout = "autofit"),
    map(ward),
    iteration = "list"
  ),
  
  tar_target(
    health_outcomes_graph,
    graph_ward_health_stats(collated_health_stats, ward),
    map(ward),
    iteration = "list"
  ),

  
  ### Maps ---------------------------------------------------------------------
  
  tar_target(
    ward_base_graphs,
    map_ward_base(ward, ward_boundaries_data, zoom = 14),
    map(ward),
    iteration = "list"
  ),
  
  tar_target(
    vacant_derelict_land_graphs,
    map_vacant_derelict_land(ward,data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data),
    map(ward),
    iteration = "list"
  ),
  
  tar_target(
    area_use_graphs,
    ward_base_graphs |> 
      add_greenspace(greenspace_areas_data) |> 
      add_vacant_derelict_land(vacant_derelict_land_data) +
      scale_fill_manual("", values = SPHSUgraphs::sphsu_cols("Leaf", "Thistle", names = FALSE), aesthetics = c("fill", "colour")),
    map(ward_base_graphs),
    iteration = "list"
  ),

  
  tar_target(
    area_risk_graphs,
    ward_base_graphs |> 
      add_flood(flood_areas_data) |> 
      add_heat(heat_areas_data) +
      scale_fill_manual("", values = SPHSUgraphs::sphsu_cols("Cobalt", "Burgundy", names = FALSE), aesthetics = c("fill", "colour")),
    map(ward_base_graphs),
    iteration = "list"
  ),
  
    
  tar_target(
    save_area_use_plots_png,
    ggsave(
      paste0("graphs/png/", stringr::str_to_camel(ward), "_vdl_grn.png"),
      dpi = 600,
      height = 10,
      width = 17,
      units = "cm",
      plot = area_use_graphs
    ),
    pattern = map(ward, area_use_graphs),
    format = "file"
  ),
  
    
  tar_target(
    save_area_hazards_plots_png,
    ggsave(
      paste0("graphs/png/", stringr::str_to_camel(ward), "_heat_flood.png"),
      dpi = 600,
      height = 10,
      width = 17,
      units = "cm",
      plot = area_risk_graphs
    ),
    pattern = map(ward, area_risk_graphs),
    format = "file"
  ),
  
    
  tar_target(
    save_health_plots_png,
    ggsave(
      paste0("graphs/png/", stringr::str_to_camel(ward), "_health.png"),
      dpi = 600,
      height = 8.5,
      width = 17,
      units = "cm",
      plot = health_outcomes_graph
    ),
    pattern = map(ward, health_outcomes_graph),
    format = "file"
  ),
  ## Reports -------------------------------------------------------------------
  
  tar_target(
    report_params,
    tibble::tibble(
      ward_name = ward,
      output_file = paste0("qmd/ward_reports/", stringr::str_to_snake(ward), ".docx")
    ),
    pattern = map(ward)
  ),
  
  tar_quarto_rep(
    ward_report,
    "qmd/ward_template_static.qmd",
    quiet = FALSE,
    execute_params = report_params,
    # The ward_profiles target edits these files in place (floating logo), so
    # don't re-render just because the files changed after rendering
    cue = tar_cue(file = FALSE)
  ),
  tar_quarto(
    data_sources,
    "qmd/data_sources.qmd",
    quiet = FALSE,
    extra_files = "qmd/references.bib"
  ),
  
  # Ward profile tables, health plot and summary matrix: R/ward_profile_targets.R
  ward_profile_targets
  # tar_quarto(
  #   ward_report_calton,
  #   "qmd/ward_template_static.qmd",
  #   quiet = FALSE,
  #   output_file = "qmd/calton_test.docx",
  #   execute_params = list(ward_name = "Calton")
  # )
)
