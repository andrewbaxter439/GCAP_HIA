library(tidyverse)
library(sf)
library(ggmap)

here::i_am("R/data_creation.R")

data_zone_boundaries <- read_sf("data_import/SG_DataZoneBdry_2022/SG_DataZone_Bdry_2022.shp")
intermediate_zone_boundaries <- read_sf("data_import/SG_IntermediateZoneBdry_2022/SG_IntermediateZoneBdry_2022_EoR.shp")
data_zone_lookup <- read_csv("data_import/DataZone2022lookup_2026-05-07.csv")


glasgow_data_zones <- data_zone_lookup |> 
  filter(LA_Name == "Glasgow City")

data_zone_boundaries |> 
  right_join(glasgow_data_zones, by = join_by(dzcode == DZ22_Code)) 



# census data -------------------------------------------------------------

## age
age_counts <- vroom::vroom(
  "data_import/census_tables/Table UV102b - Age (20) by sex.csv",
  skip = 4,
  col_names = c("dzcode", "age_group", "sex", "n")
) |> 
  mutate(n = as.integer(n)) |> 
  replace_na(list(n = 0))

## ethnicity
ethn_counts <- vroom::vroom(
  "data_import/census_tables/Table UV201 - Ethnic group.csv",
  skip = 5,
  col_names = c("dzcode", "ethn_group", "n")
) |> 
  mutate(n = as.integer(n)) |> 
  replace_na(list(n = 0))

fs::dir_ls(file.path("data_import", "census_tables"), glob = "*.csv") |> 
  str_subset("by (age|sex)", negate = TRUE) |>
    walk(\(filename) {
      
      
      var_name <- str_extract(filename, "(?<= - ).*(?=\\.csv)")
      new_filename <- paste0(var_name, ".parquet")
      
      
      
      existing_lines <- tryCatch({
        data.table::fread(cmd = glue::glue("grep ^\"S01 '{filename}'"))
      }, error = {
        \(e) data.table::fread(filename)
      })
      
      colnames(existing_lines) <- c("dzcode", "value", "n")
      
      existing_lines[,n := as.integer(n)]
      
      # existing_lines <- read_lines(filename) |>
      #   grep("^\"S01", x = _, value = TRUE)
      
      arrow::write_parquet(existing_lines, here::here("data_import", "census_tables", "amended", new_filename))
      
      
      new_filename
    })



fs::dir_ls(file.path("data_import", "census_tables"), glob = "*.csv") |> 
  str_subset("by (age|sex)", negate = FALSE) |>
    walk(\(filename) {
      
      existing_lines <- read_lines(filename) |>
        grep("^\"S01", x = _, value = TRUE)
      
      var_name <- str_extract(filename, "(?<= - ).*(?=\\.csv)")
      new_filename <- paste0(var_name, ".csv")
      subg_name <- str_extract_all(var_name, "(?<=by )(sex|age)")
      
      subgroups <- subg_name[[1]] |> paste(collapse = ",")
      
      existing_lines <- read_lines(filename) |>
        grep("^\"S01", x = _, value = TRUE)
      
      c(glue::glue("dzcode, {subgroups}, value, n"), paste(existing_lines, sep = ",")) |>
        write_lines(here::here("data_import", "census_tables", "amended", new_filename))
      
      new_filename
      
    })


census_con <- function(parquet_dir = "data_import/census_tables/amended") {
  con <- DBI::dbConnect(duckdb::duckdb())
  fs::dir_ls(parquet_dir, glob = "*.parquet") |>
    rlang::set_names(\(p) fs::path_ext_remove(fs::path_file(p))) |>
    purrr::iwalk(\(path, name) {
      DBI::dbExecute(
        con,
        glue::glue_sql("CREATE VIEW {`name`} AS SELECT * FROM read_parquet({path})", .con = con)
      )
    })
  con
}

con <- census_con()

tables_read_in <- DBI::dbListTables(con) |> 
  map(
    \(table) {
      tbl(con, table)
    }
  )

tbl(con, "Highest level of qualification")




imported_tables <- dir(here::here("data_import", "census_tables", "amended"), full.names = TRUE) |> 
  str_subset("by sex", negate = TRUE) |> 
  vroom::vroom(delim = ",", col_types = "ccci")

age_table <- here::here("data_import", "census_tables", "amended", "Age (20) by sex.csv") |> 
  vroom::vroom(delim = ",", col_names = c("var", "dzcode", "age", "sex", "n"), skip = 1, col_types = c("cccci")) |> 
  filter(!is.na(n), dzcode %in% glasgow_data_zones$DZ22_Code)

glasgow_data <- imported_tables |> 
  filter(!is.na(n), dzcode %in% glasgow_data_zones$DZ22_Code)

# simulate data -----------------------------------------------------------

dzs_to_simulate <- glasgow_data_zones |> 
  pull(DZ22_Code)

set.seed(101)

flood_risk_areas <- sample(dzs_to_simulate, size = length(dzs_to_simulate) / 10)
fire_risk_areas <- sample(dzs_to_simulate, size = length(dzs_to_simulate) / 8)

calton_data <- glasgow_data_zones |> 
  mutate(
    fire_risk = DZ22_Code %in% fire_risk_areas,
    flood_risk = DZ22_Code %in% flood_risk_areas
    ) |> 
  filter(MMWard_Name == "Calton") |> 
  select(DZ22_Code, MMWard_Name, fire_risk, flood_risk) |> 
  left_join(data_zone_boundaries, by = join_by(DZ22_Code == dzcode))

lat_lon_las <- data_zone_boundaries |> 
  filter(dzcode %in% calton_data$DZ22_Code) |> 
  st_transform(data_zone_boundaries, crs = 4326) |> 
  mutate(coords = map(geometry, st_coordinates)) |> 
  unnest_longer(coords) |> mutate(lon = coords[,1], lat = coords[,2], .keep = "unused") |> 
  left_join(calton_data, by = join_by(dzcode == DZ22_Code))

boundaries <- lat_lon_las |> 
  summarise(across(c(lon, lat), list(min = min, max = max))) |> 
  mutate(
    lat_min = lat_min - 0.1 * 180/(3960*pi),
    lat_max = lat_max + 0.1 * 180/(3960*pi),
    lon_min = lon_min - 0.1 / ((3960*pi)/180 * cos(mean(c(lat_min, lat_max)) / 180)),
    lon_max = lon_max + 0.1 / ((3960*pi)/180 * cos(mean(c(lat_min, lat_max)) / 180)),
  )

base_map_calton <- with(boundaries, {
  get_stadiamap(c(lon_min, lat_min, lon_max, lat_max),
                zoom = 14,
                maptype = "stamen_toner_lite") |>
    ggmap(maptype = "stamen_toner_lite")
}) 

base_map_calton +
  geom_polygon(dat = lat_lon_las, aes(fill = fire_risk, group = dzcode), colour = "darkgrey", alpha = 0.5) +
  SPHSUgraphs::scale_fill_sphsu() +
  theme_void() +
  theme(legend.position = "none") 

ggsave("graphs/calton_practice.png")
