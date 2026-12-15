#' Drawing map of vacant or derelict land
#'
#' @param ward Ward name
#' @ward_boundaries_data Data with ward boudaries shapes
#' @zoom ggmap zoom
#'
#' @returns A ggplot object of ward boundary
map_ward_base <- function(ward, ward_boundaries_data, zoom = 13) {

  ward_code <- glasgow_wards_and_codes$MMWard_Code[glasgow_wards_and_codes$MMWard_Name == ward]
  
  ward_boundary <- ward_boundaries_data |>
    filter(WD22CD  == ward_code) |>
    st_transform(crs = 4326)
  
  lat_lon_las <- ward_boundary |>
    mutate(coords = map(geometry, st_coordinates)) |>
    unnest_longer(coords) |> mutate(lon = coords[, 1],
                                    lat = coords[, 2],
                                    .keep = "unused")
  

  boundaries <- lat_lon_las |>
    summarise(across(c(lon, lat), list(min = min, max = max))) |>
    mutate(
      lat_min = lat_min - 0.2 * 180 / (3960 * pi),
      lat_max = lat_max + 0.2 * 180 / (3960 * pi),
      lon_min = lon_min - 0.2 / ((3960 * pi) / 180 * cos(mean(
        c(lat_min, lat_max)
      ) / 180)),
      lon_max = lon_max + 0.2 / ((3960 * pi) / 180 * cos(mean(
        c(lat_min, lat_max)
      ) / 180)),
    )
  
  base_map_ward <- with(boundaries, {
    get_stadiamap(c(lon_min, lat_min, lon_max, lat_max),
                  zoom = zoom,
                  maptype = "stamen_toner_lite") |>
      ggmap(maptype = "stamen_toner_lite", darken = c(0.5, "white"))
  })
  
  base_map_ward +
    geom_sf(
      dat = ward_boundary,
      fill = "#dddddd",
      linewidth = 1,
      inherit.aes = FALSE,
      alpha = 0.5
    ) +
    theme_void() +
    theme(legend.position = "bottom") +
    ggtitle(ward)
}

map_vacant_derelict_land <- function(ward, data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data, zoom = 13) {
  ward_dzs <- data_zone_lookup |>
    filter(MMWard_Name == ward, LA_Name == "Glasgow City")
  
  lat_lon_las <- data_zone_boundaries_data |>
    filter(dzcode %in% ward_dzs$DZ22_Code) |>
    st_transform(data_zone_boundaries_data, crs = 4326) |>
    mutate(coords = map(geometry, st_coordinates)) |>
    unnest_longer(coords) |> mutate(lon = coords[, 1],
                                    lat = coords[, 2],
                                    .keep = "unused")
  
  ward_vacant_land <- data_zone_boundaries_data |>
    filter(dzcode %in% ward_dzs$DZ22_Code) |>
    st_filter(x = vacant_derelict_land_data, .predicate = st_within) |> 
    st_transform(data_zone_boundaries_data, crs = 4326) 
  
  
  
  boundaries <- lat_lon_las |>
    summarise(across(c(lon, lat), list(min = min, max = max))) |>
    mutate(
      lat_min = lat_min - 0.2 * 180 / (3960 * pi),
      lat_max = lat_max + 0.2 * 180 / (3960 * pi),
      lon_min = lon_min - 0.2 / ((3960 * pi) / 180 * cos(mean(
        c(lat_min, lat_max)
      ) / 180)),
      lon_max = lon_max + 0.2 / ((3960 * pi) / 180 * cos(mean(
        c(lat_min, lat_max)
      ) / 180)),
    )
  
  base_map_ward <- with(boundaries, {
    get_stadiamap(c(lon_min, lat_min, lon_max, lat_max),
                  zoom = zoom,
                  maptype = "stamen_toner_lite") |>
      ggmap(maptype = "stamen_toner_lite")
  })
  
  base_map_ward +
    geom_polygon(
      dat = lat_lon_las,
      colour = "lightgrey",
      aes(group = dzcode),
      alpha = 0.5
    ) +
    geom_sf(data = ward_vacant_land,
            aes(fill = "Vacant or derelict land"),
            inherit.aes = FALSE) +
    scale_fill_manual(name = "",
                      values = SPHSUgraphs::sphsu_cols("Thistle", names = FALSE)) +
    theme_void() +
    theme(legend.position = "bottom")
}

add_vacant_derelict_land <- function(ward_base_graph, vacant_derelict_land_data) {
  
  ward_data <- ward_base_graph@layers$geom_sf$data
  
  ward_code <- unique(ward_data$LAD22CD)
  
  vacant_plots <- ward_data |>
    st_filter(x = st_transform(vacant_derelict_land_data, crs = 4326), .predicate = st_within) 
  
  ward_base_graph +
    geom_sf(data = vacant_plots, aes(fill = "Vacant or derelict land", colour = "Vacant or derelict land"),
            inherit.aes = FALSE)
  
}

add_greenspace <- function(ward_base_graph, greenspace_areas_data) {
  
  ward_data <- ward_base_graph@layers$geom_sf$data 
  
  ward_code <- unique(ward_data$WD22CD)
  
  greenspace <- ward_data |>
    st_filter(x = st_transform(greenspace_areas_data, crs = 4326), .predicate = st_within) 
  
  ward_base_graph +
    geom_sf(data = greenspace, aes(fill = "Greenspace", colour = "Greenspace"),
            inherit.aes = FALSE) 
  
}

add_flood <- function(ward_base_graph, flood_areas_data) {
  
  ward_data <- ward_base_graph@layers$geom_sf$data 
  
  ward_code <- unique(ward_data$WD22CD)
  
  flood <- flood_areas_data |> 
    filter(SCENARIO == "2070 RCP 8.5, 50th percentile") |>
    st_set_precision(1e6) |>
    st_make_valid() |> 
    st_transform(crs = 4326) |> 
    st_filter(ward_data) 
  
  ward_base_graph +
    geom_sf(data = flood, aes(fill = "Flood risk", colour = "Flood risk"),  linewidth = 1,
            inherit.aes = FALSE, alpha = 0.8) 
  
}

add_heat <- function(ward_base_graph, heat_areas_data) {
  
  ward_data <- ward_base_graph@layers$geom_sf$data 
  
  ward_code <- unique(ward_data$WD22CD)
  
  # heat <- ward_data |>
  #   st_filter(x = st_transform(heat_areas_data, crs = 4326), .predicate = st_within) 
  heat <- heat_areas_data |> 
    st_set_precision(1e6) |>
    st_make_valid() |> 
    st_transform(crs = 4326) |> 
    st_filter(ward_data) 
  
  ward_base_graph +
    geom_sf(data = heat, aes(fill = "Heat risk", colour = "Heat risk"),  linewidth = 1,
            inherit.aes = FALSE, alpha = 0.8) 
  
}