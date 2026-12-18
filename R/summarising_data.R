#' Summarise census data by ward
#'
#' @param census_table A table from the census data with datazone code, value and n counts
#' @param data_zone_lookup Lookup table of datazone by ward
#' @param variable_label Label to include in title of output
#' @param variable_numerator Equation for calculating N (summed numerators)
#' @param variable_denominator Equation for calculating denominator
#' @param .sum_function Function to combine aggregations by ward
#' @param dz_level_populations If not null will add populations (for weighting)
#'
#' @returns A table with `_p`, `_rank` and `_(%)` for a variable
#'
#' @examples
#' dz_lookup <- tribble(
#'   ~DZ22_Code, ~MMWard_Code, ~MMWard_Name,
#'   "S021", "S011", "Bigtown",
#'   "S022", "S011", "Bigtown",
#'   "S023", "S012", "Weetown",
#'   "S024", "S012", "Weetown"
#' )
#' 
#' tribble(
#'   ~dzcode, ~value, ~n,
#'   "S021", "Wears shoes", 14,
#'   "S021", "Wears trainers", 16,
#'   "S021", "All people", 100,
#'   "S022", "Wears shoes", 5,
#'   "S022", "Wears trainers", 12,
#'   "S022", "All people", 52,
#'   "S023", "Wears shoes", 14,
#'   "S023", "Wears trainers", 16,
#'   "S023", "All people", 100,
#'   "S024", "Wears shoes", 14,
#'   "S024", "Wears trainers", 56,
#'   "S024", "All people", 56,
#' ) |> 
#'   summarise_census_data_by_ward(
#'     dz_lookup,
#'     "Wears footwear",
#'     (`Wears shoes` + `Wears trainers`),
#'     `All people`
#'   )
#' 
summarise_census_data_by_ward <- function(census_table,
                                          data_zone_lookup,
                                          variable_label,
                                          variable_numerator,
                                          variable_denominator,
                                          .sum_function = \(x) sum(x, na.rm = TRUE),
                                          dz_level_populations = NULL) {
  
  census_table |>
    inner_join(
      data_zone_lookup |> select(DZ22_Code, MMWard_Code, MMWard_Name),
      by = join_by(dzcode == DZ22_Code)
    ) |>
    pivot_wider(
      names_from = value,
      values_from = n,
      values_fill = 0
    ) |>
    summarise(across(where(is.numeric), .sum_function),
              .by = c(MMWard_Code, MMWard_Name)) |>
    mutate(
      MMWard_Code = MMWard_Code,
      MMWard_Name = MMWard_Name,
      "{variable_label}_N" := {{variable_numerator}},
      "{variable_label}_p" := .data[[glue::glue("{variable_label}_N")]] / {{variable_denominator}},
      "{variable_label}_rank" := min_rank(.data[[glue::glue("{variable_label}_p")]]),
      "{variable_label}_(%)" := print_perc(.data[[glue::glue("{variable_label}_p")]]),
      .keep = "none"
    )
  
  
}


print_perc <- function(p) {
  sprintf("%.1f%%", p * 100)
}
