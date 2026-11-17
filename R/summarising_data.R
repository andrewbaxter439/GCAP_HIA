summarise_census_data_by_ward <- function(census_table, variable_label, data_zone_lookup, sum_function = mean, ...) {
  

  census_table |> 
    left_join(data_zone_lookup, by = join_by(dzcode == DZ22_Code)) |> 
    filter(...) |> 
    summarise(across(n, sum_function), .by = c(value, MMWard_Code, MMWard_Name))
    
    
  
}
