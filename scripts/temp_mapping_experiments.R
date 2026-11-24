library(tidyverse)

tar_load(everything())



dz_pops <- datazone_population_data |> 
  filter(Sex == "Persons", `Data zone code` %in% data_zone11_lookup$DZ2011_Code) |> 
  select(`Data zone code`, `Total population`) |> 
  right_join(data_zone11_lookup |> select(`Data zone code` = DZ2011_Code, MMWard_Code))

  
data_zone_lookup |> 
  select(DZ22_Code, MMWard_Name, MMWard_Code) |> 
  left_join(access_healthy_hazards_index_data, by = join_by(DZ22_Code == lsoa21cd)) |> 
  summarise(across(where(is.numeric), mean), .by = c(MMWard_Name, MMWard_Code)) |> 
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
  mutate(`Rank (within Glasgow)` = row_number(Mean), .by = c(MMWard_Name)) |> 
  select(MMWard_Name, `Hazard or Health indicator` = Description, Mean, `Rank (within Glasgow)`)


c("NO2",
"SO2",
"PM10",
"fast_food",
"gambling",
"pub_bar",
"tobacco")

ward <- "Greater Pollok"

ward_dzs <- data_zone_lookup |> 
  filter(MMWard_Name == ward)

lat_lon_las <- data_zone_boundaries_data |> 
  filter(dzcode %in% ward_dzs$DZ22_Code) |> 
  st_transform(data_zone_boundaries_data, crs = 4326) |> 
  mutate(coords = map(geometry, st_coordinates)) |> 
  unnest_longer(coords) |> mutate(lon = coords[,1], lat = coords[,2], .keep = "unused") 

ward_vacant_land <- data_zone_boundaries_data |> 
  filter(dzcode %in% ward_dzs$DZ22_Code) |> 
  st_filter(x = vacant_derelict_land_data, .predicate = st_within)|> 
  st_transform(data_zone_boundaries_data, crs = 4326) 
  

boundaries <- lat_lon_las |> 
  summarise(across(c(lon, lat), list(min = min, max = max))) |> 
  mutate(
    lat_min = lat_min - 0.2 * 180/(3960*pi),
    lat_max = lat_max + 0.2 * 180/(3960*pi),
    lon_min = lon_min - 0.2 / ((3960*pi)/180 * cos(mean(c(lat_min, lat_max)) / 180)),
    lon_max = lon_max + 0.2 / ((3960*pi)/180 * cos(mean(c(lat_min, lat_max)) / 180)),
  )

base_map_ward <- with(boundaries, {
  get_stadiamap(c(lon_min, lat_min, lon_max, lat_max),
                zoom = 14,
                maptype = "stamen_toner_lite") |>
    ggmap(maptype = "stamen_toner_lite")
}) 

base_map_ward +
  geom_polygon(dat = lat_lon_las, colour = "lightgrey", aes(group = dzcode), alpha = 0.5) +
  geom_sf(data = ward_vacant_land, aes(fill = "Vacant or derelict land"), inherit.aes = FALSE) +
  scale_fill_manual(name = "", values = SPHSUgraphs::sphsu_cols("Thistle", names = FALSE)) +
  theme_void() +
  theme(legend.position = "bottom") 



maps <- map(glasgow_wards_and_codes, purrr::safely(~map_vacant_derelict_land(.x, data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)))

map_vacant_derelict_land("Newlands/Auldburn", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data, zoom = 13)
map_vacant_derelict_land("Govan", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data, zoom = 13)
map_vacant_derelict_land("North East", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data, zoom = 13)
map_vacant_derelict_land("Maryhill", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data, zoom = 13)

map_vacant_derelict_land("Greater Pollok", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Cardonald", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Pollokshields", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Southside Central", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Langside", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Linn", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Calton", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Shettleston", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Baillieston", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("East Centre", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Springburn/Robroyston", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Canal", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Dennistoun", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Anderston/City/Yorkhill", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Hillhead", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Partick East/Kelvindale", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Victoria Park", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Garscadden/Scotstounhill", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
map_vacant_derelict_land("Drumchapel/Anniesland", data_zone_lookup, data_zone_boundaries_data, vacant_derelict_land_data)
