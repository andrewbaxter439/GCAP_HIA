# Ward profile module: pipeline targets --------------------------------------------
#
# All targets added for the ward profile tables, health plot and summary
# matrix. Added to the pipeline by including `ward_profile_targets` in the
# list at the end of _targets.R; no existing targets are changed.

# Output folder that isn't in a fresh clone (git doesn't store empty
# folders): graphs/png/ for the plots and maps. tar_source() runs this when
# the pipeline starts, before any target.
dir.create("graphs/png", recursive = TRUE, showWarnings = FALSE)

ward_profile_targets <- list(

  ## Input files (broadband and services) ---------------------------------------
  # Output area (2022) to data zone (2022) lookup
  tar_target(oa_lookup_file, "data_import/OA22_DZ22_IZ22.csv",
             format = "file", deployment = "main"),
  # Ofcom Connected Nations fixed broadband coverage by output area
  tar_target(broadband_file, "data_import/202607_fixed_oa_coverage_r1.csv",
             format = "file", deployment = "main"),
  # OS Points of Interest counted per ward in QGIS
  tar_target(poi_counts_file, "data_import/POIsinWardRawCounts.csv",
             format = "file", deployment = "main"),

  # read.csv() so column names match BroadbandTablesHIA.Rmd / ServiceTablesHIA.Rmd
  tar_target(oa_lookup, read.csv(oa_lookup_file), deployment = "main"),
  tar_target(broadband_data, read.csv(broadband_file), deployment = "main"),
  tar_target(poi_counts_data, read.csv(poi_counts_file), deployment = "main"),

  ## All-ward data ----------------------------------------------------------------
  tar_target(
    demographic_stats,
    build_demographic_stats(
      dem_tables = list(
        dem_perc_unemployed, dem_perc_disabled, dem_perc_non_white_ethn,
        dem_perc_limited_english, dem_perc_low_income, dem_perc_u16lone_family
      ),
      denominators = list(
        "Unemployed" = census_ward_total(census_economic_activity, data_zone_lookup,
                                         "All people aged 16 and over"),
        "Disabled" = census_ward_total(census_disability, data_zone_lookup, "All people"),
        "Non-white ethnicity" = census_ward_total(census_ethnic_group, data_zone_lookup,
                                                  "All People"),
        "Limited or no English language skills" =
          census_ward_total(census_english_language_skills, data_zone_lookup,
                            "All people aged 3 and over")
      ),
      # Counts for the two child indicators: put the Priority Family Groups
      # spreadsheet's column names here (n = number of children, N = total)
      child_poverty_data = child_poverty_data,
      child_count_columns = list(
        # "Children living in low income households" = c(n = NA, N = NA)
        # "Under 16s living in lone parent families" = c(n = NA, N = NA)
      )
    ),
    deployment = "main"
  ),
  tar_target(
    broadband_stats,
    summarise_broadband_by_ward(broadband_data, oa_lookup, data_zone_lookup),
    deployment = "main"
  ),
  tar_target(
    service_stats,
    summarise_services_by_ward(poi_counts_data, ward_level_populations),
    deployment = "main"
  ),

  ## Per-ward tables and plot (used by qmd/ward_template_static.qmd) ---------------
  tar_target(
    ward_demographic_profile_table,
    demographic_stats |>
      filter(MMWard_Name == ward) |>
      make_demographics_table(population = ward_population(ward_level_populations, ward)),
    pattern = map(ward),
    iteration = "list",
    deployment = "main"
  ),
  tar_target(
    ward_services_table,
    service_stats |>
      filter(MMWard_Name == ward) |>
      make_services_table(),
    pattern = map(ward),
    iteration = "list"
  ),
  tar_target(
    ward_broadband_table,
    broadband_stats |>
      filter(MMWard_Name == ward) |>
      make_broadband_table(),
    pattern = map(ward),
    iteration = "list"
  ),
  tar_target(
    health_profile_graph,
    graph_ward_health_profile(collated_health_stats, ward),
    pattern = map(ward),
    iteration = "list"
  ),
  tar_target(
    save_health_profile_png,
    ggsave(
      paste0("graphs/png/", stringr::str_to_camel(ward), "_health_profile.png"),
      dpi = 600,
      height = 6.5,
      width = 17,
      units = "cm",
      create.dir = TRUE,
      plot = health_profile_graph,
      bg = "white"
    ),
    pattern = map(ward, health_profile_graph),
    format = "file"
  ),

  # Maps sized to each ward's shape: side by side for tall wards, stacked for
  # wide ones (R/ward_profile_maps.R)
  tar_target(
    ward_map_layout,
    profile_map_layout(area_use_graphs),
    pattern = map(area_use_graphs),
    iteration = "list"
  ),
  tar_target(
    save_profile_maps_png,
    save_profile_maps(ward, area_use_graphs, area_risk_graphs, ward_map_layout),
    pattern = map(ward, area_use_graphs, area_risk_graphs, ward_map_layout),
    format = "file",
    iteration = "list"
  ),

  ## Final ward reports: qmd/ward_reports/ -----------------------------------------
  # The rendered reports, with the logo made to float top right of page 1
  # (edited in place)
  tar_target(
    ward_profiles,
    {
      reports <- ward_report[grepl("ward_reports/.*\\.docx$", ward_report)]
      vapply(reports, \(f) float_logo_docx(f, f), character(1), USE.NAMES = FALSE)
    },
    format = "file"
  ),

  ## Reference list for all ward profiles (renders qmd/ward_profile_references.docx)
  tar_quarto(
    ward_profile_references,
    "qmd/ward_profile_references.qmd",
    quiet = FALSE,
    extra_files = "qmd/references.bib"
  ),

  ## Summary matrix (renders qmd/summary_matrix.docx) ------------------------------
  tar_target(
    summary_matrix,
    summary_matrix_data(demographic_stats, collated_health_stats,
                        service_stats, broadband_stats) |>
      (\(d) list(
        # Page 1: ranked indicators; page 2: health values (not ranked)
        ranked = make_summary_matrix(filter(d, ranked)),
        health = make_summary_matrix(filter(d, !ranked))
      ))()
  ),
  tar_quarto(
    summary_report,
    "qmd/summary_matrix.qmd",
    quiet = FALSE
  )
)
