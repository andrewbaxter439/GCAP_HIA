library(sf)
library(tidyverse)
library(ggmap)

ward <- "Calton"

tar_load(data_zone_lookup)
tar_load(data_zone_boundaries_data)

dz_boundaries <- data_zone_boundaries_data |>
  filter(dzcode %in% ward_dzs$DZ22_Code) |>
  st_transform(crs = 4326)



heat_dat <- sf::read_sf("data_import/ExportedData/datazones__la_smid_lowest_10__sepa_and_heat_45.gpkg") |> 
  st_transform(crs = 4326) |> 
  st_filter(dz_boundaries)

flood_data <- read_sf("data_import/ExportedData/sepa_and_simd_20.gpkg") |> 
  st_transform(crs = 4326) |> 
  filter(Proper_O_L == "Glasgow City") # |>
  # st_filter(dz_boundaries)

rivers_dat <- read_sf("data_import/rivers/WatercourseLink.shp") |> 
  st_transform(crs = 4326) |> 
  st_filter(dz_boundaries)

roads_dat <- read_sf("data_import/roads/NS_RoadLink.shp")|> 
  st_transform(crs = 4326) |> 
  st_filter(dz_boundaries)

vacant_land_dat <- read_sf("data_import/Vacant_Derelict_Land/Vacant_Derelict_Land.shp") |> 
  st_transform(crs = 4326) |> 
  st_filter(dz_boundaries)


greenspace_dat <- read_sf("data_import/OS Open Greenspace (ESRI Shape File) NS/data/NS_GreenspaceSite.shp") |> 
  st_transform(crs = 4326) |> 
  st_filter(dz_boundaries)


zoom <- 13


flood_data 

ward_dzs <- data_zone_lookup |>
  filter(MMWard_Name == ward, LA_Name == "Glasgow City")

lat_lon_las <- data_zone_boundaries_data |>
  filter(dzcode %in% ward_dzs$DZ22_Code) |>
  st_transform(data_zone_boundaries_data, crs = 4326) |>
  mutate(coords = map(geometry, st_coordinates)) |>
  unnest_longer(coords) |> mutate(lon = coords[, 1],
                                  lat = coords[, 2],
                                  .keep = "unused")

heat_land <- data_zone_boundaries_data |>
  filter(dzcode %in% ward_dzs$DZ22_Code) |>
  st_transform(crs = 4326) |> 
  st_filter(x = heat_dat, .predicate = st_within) 


ward_vacant_land <- data_zone_boundaries_data |>
  filter(dzcode %in% ward_dzs$DZ22_Code) |>
  st_transform(crs = 4326) |> 
  st_filter(x = vacant_land_dat, .predicate = st_within) |> 
  select(OBJECTID, geometry)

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

base_map_ward <- with(boundaries, {
ggplot(data = NULL) +
  coord_sf(ylim = c(lat_min, lat_max), xlim = c(lon_min, lon_max))
})

(gg2 <- with(boundaries, {
base_map_ward +
  geom_polygon(
    dat = lat_lon_las,
    aes(x = lon, y = lat, group = dzcode),
    colour = "lightgrey",
    alpha = 0.5
  ) +
  theme_void() +
  theme(legend.position = "bottom") +
  # geom_sf(data = roads_dat, inherit.aes = FALSE, fill = "pink", colour = "lightgrey") +
  geom_sf(data = flood_data, inherit.aes = FALSE, fill = "lightblue", colour = "blue", alpha = 0.5) +
  geom_sf(data = greenspace_dat, inherit.aes = FALSE, fill = "lightgreen", colour = "lightgreen", alpha = 0.5) +
  geom_sf(data = heat_dat, inherit.aes = FALSE, fill = "red", colour = "black", alpha = 0.5) +
  geom_sf(data = ward_vacant_land, inherit.aes = FALSE, fill = "violet", colour = "black") +
  coord_sf(ylim = c(lat_min, lat_max), xlim = c(lon_min, lon_max))

}))

lobstr::obj_size(gg2)
lobstr::obj_size(base_map_ward)
lobstr::obj_size(ward_vacant_land)
