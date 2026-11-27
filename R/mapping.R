#' Drawing map of vacant or derelict land
#'
#' @param ward Ward name
#'
#' @returns A ggplot object of ward vacant and derelict land
map_ward_base <- function(ward, data_zone_lookup, data_zone_boundaries_data, zoom = 13) {
  ward_dzs <- data_zone_lookup |>
    filter(MMWard_Name == ward, LA_Name == "Glasgow City")
  
  lat_lon_las <- data_zone_boundaries_data |>
    filter(dzcode %in% ward_dzs$DZ22_Code) |>
    st_transform(data_zone_boundaries_data, crs = 4326) |>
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
      ggmap(maptype = "stamen_toner_lite")
  })
  
  base_map_ward +
    geom_polygon(
      dat = lat_lon_las,
      colour = "lightgrey",
      aes(group = dzcode),
      alpha = 0.5
    ) +
    theme_void() +
    theme(legend.position = "bottom")
}

#' Drawing map of vacant or derelict land
#'
#' @param ward Ward name
#'
#' @returns A ggplot object of ward vacant and derelict land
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