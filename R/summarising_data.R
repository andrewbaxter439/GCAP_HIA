summarise_census_data_by_ward <- function(census_table, data_zone_lookup, variable_label, variable_sum, .sum_function = \(x) sum(x, na.rm = TRUE)) {
  
  census_table |> 
    inner_join(data_zone_lookup |> select(DZ22_Code, MMWard_Code, MMWard_Name), by = join_by(dzcode == DZ22_Code)) |>
    pivot_wider(names_from = value, values_from = n, values_fill = 0) |> 
    summarise(across(where(is.numeric), .sum_function), .by = c(MMWard_Code, MMWard_Name)) |> 
    mutate(
      MMWard_Code = MMWard_Code, MMWard_Name = MMWard_Name,
      "{variable_label}_p" := {{variable_sum}},
      "{variable_label}_rank" := row_number(print_perc(.data[[glue::glue("{variable_label}_p")]])),
      "{variable_label} (%)" := print_perc(.data[[glue::glue("{variable_label}_p")]]),
      .keep = "none")
  
  
}


print_perc <- function(p) {
  sprintf("%.1f%%", p * 100)
}
