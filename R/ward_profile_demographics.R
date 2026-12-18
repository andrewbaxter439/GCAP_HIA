# Ward profile module: demographics ---------------------------------------------
#
# Builds the demographic data for the ward profile tables and summary matrix
# from the existing dem_perc_* targets, without changing them. Adds:
# - counts (n) and population group totals (N) for the census indicators, so
#   tables can show "Number (% of population)"
# - min_rank() ranks on the numeric proportion, with flags for tied ranks and
#   the highest rank given, so the tables can mark ties


#' Total of one census category (e.g. "All people") per ward
census_ward_total <- function(census_table, data_zone_lookup, category) {
  census_table |>
    filter(value == category) |>
    inner_join(
      data_zone_lookup |> select(DZ22_Code, MMWard_Code),
      by = join_by(dzcode == DZ22_Code)
    ) |>
    summarise(N = sum(n, na.rm = TRUE), .by = MMWard_Code)
}


#' Demographic indicators for all wards, one row per ward per indicator
#'
#' @param dem_tables List of the dem_perc_* targets, in table order
#' @param denominators Named list: indicator label -> output of
#'   census_ward_total() for that indicator's population group.
#' @param child_poverty_data The child_poverty_data target (Priority Family
#'   Groups spreadsheet)
#' @param child_count_columns Named list: indicator label -> c(n = "<column
#'   with the number>", N = "<column with the total>") in child_poverty_data.
#'   Leave a column as NA if the spreadsheet doesn't have it.
#'
#' @returns Columns MMWard_Name, indicator, p (as stored by the dem_perc_*
#'   target), pct_text (its printed %), n, N, rank (1 = lowest, 23 = highest),
#'   tied (shares its rank with another ward) and max_rank (highest rank given)
build_demographic_stats <- function(dem_tables, denominators,
                                    child_poverty_data = NULL,
                                    child_count_columns = list()) {
  out <- purrr::map(dem_tables, \(d) {
    N_col <- grep("_N$", names(d), value = TRUE)
    p_col <- grep("_p$", names(d), value = TRUE)
    label <- sub("_p$", "", p_col)
    tibble::tibble(
      MMWard_Code = d$MMWard_Code,
      indicator = label,
      p = d[[p_col]],
      n = d[[N_col]],
      pct_text = d[[paste0(label, "_(%)")]]
    )
  }) |>
    purrr::list_rbind() |>
    # Ward names differ between sources (the child poverty spreadsheet has its
    # own spellings), so match on ward code and use the official names
    inner_join(glasgow_wards_and_codes, by = "MMWard_Code") |>
    left_join(
      purrr::imap(denominators, \(tot, label) mutate(tot, indicator = label)) |>
        purrr::list_rbind(),
      by = c("MMWard_Code", "indicator")
    ) |>
    mutate(
      # p is a proportion for the census indicators
      n = case_when(
        !is.na(n) ~ n,
        is.na(N) ~ NA_real_, 
        .default = round(p * N)),
      # dplyr::min_rank(): tied wards share the lowest rank of their group and
      # the next rank(s) are skipped (1, 2, 2, 4), as for services and
      # broadband; `tied` flags them and `max_rank` is the highest rank given
      rank = min_rank(p),
      tied = rank %in% rank[duplicated(rank)],
      max_rank = max(rank, na.rm = TRUE),
      indicator = forcats::fct_inorder(indicator),
      .by = indicator
    )

  # Counts for the child poverty indicators, straight from the spreadsheet
  for (label in names(child_count_columns)) {
    cols <- child_count_columns[[label]]
    if (is.null(child_poverty_data) || is.na(cols[["n"]])) next
    counts <- tibble::tibble(
      MMWard_Code = child_poverty_data$WD24CD,
      n_new = as.numeric(child_poverty_data[[cols[["n"]]]]),
      N_new = if (is.na(cols[["N"]])) NA_real_ else as.numeric(child_poverty_data[[cols[["N"]]]])
    )
    out <- out |>
      left_join(counts |> mutate(indicator = label), by = c("MMWard_Code", "indicator")) |>
      mutate(n = coalesce(n_new, n), N = coalesce(N_new, N)) |>
      select(-n_new, -N_new)
  }

  out
}
