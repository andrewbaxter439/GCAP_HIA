# Broadband and services ----------------------------------------------------------
#
# Pipeline versions of BroadbandTablesHIA.Rmd and ServiceTablesHIA.Rmd.
# Each function returns data for ALL wards; the per-ward tables are made by
# the `ward_broadband_table` and `ward_services_table` targets in _targets.R.
# Ranks follow the original scripts: 1 = least vulnerable, 23 = most.


#' Attach canonical ward names (from `glasgow_wards_and_codes`) by ward code
#'
#' Avoids the text-encoding problems with ward names in the data zone lookup,
#' and stops if any of the 23 wards are missing.
with_ward_names <- function(df) {
  out <- df |>
    select(-any_of("MMWard_Name")) |>
    inner_join(glasgow_wards_and_codes, by = "MMWard_Code")

  missing <- setdiff(glasgow_wards_and_codes$MMWard_Name, out$MMWard_Name)
  if (length(missing) > 0) {
    stop("Wards missing after matching on ward code: ", paste(missing, collapse = ", "))
  }
  out
}


#' Premises unable to receive 30 Mbit/s broadband, by ward
#'
#' From BroadbandTablesHIA.Rmd: output areas -> data zones -> wards, then
#' sum premises and premises unable to receive 30 Mbit/s.
#'
#' @param broadband_data Ofcom fixed coverage by output area, read with
#'   `read.csv()` (so column names are e.g. `All.Premises`)
#' @param oa_lookup Output area to data zone lookup (`OA22`, `DZ22`)
#' @param data_zone_lookup Data zone to ward lookup
#'
#' @returns One row per ward: `all_premises`, `unable_30mb`,
#'   `broadband_vulnerability` (%), `broadband_rank` (1 = lowest %; tied wards
#'   share the lowest rank), `broadband_tied` and `broadband_max_rank`
summarise_broadband_by_ward <- function(broadband_data, oa_lookup, data_zone_lookup) {
  broadband_data |>
    rename(OA22 = output_area) |>
    inner_join(oa_lookup |> select(OA22, DZ22), by = "OA22") |>
    inner_join(data_zone_lookup |> select(DZ22_Code, MMWard_Code),
               by = join_by(DZ22 == DZ22_Code)) |>
    summarise(
      all_premises = sum(All.Premises, na.rm = TRUE),
      unable_30mb = sum(Number.of.premises.unable.to.receive.30Mbit.s, na.rm = TRUE),
      .by = MMWard_Code
    ) |>
    with_ward_names() |>
    mutate(
      broadband_vulnerability = (unable_30mb / all_premises) * 100,
      broadband_rank = min_rank(broadband_vulnerability),
      broadband_tied = broadband_rank %in% broadband_rank[duplicated(broadband_rank)],
      broadband_max_rank = max(broadband_rank)
    )
}


# POI column in POIsinWardRawCounts.csv -> service label shown in the tables
service_columns <- c(
  "X06330414" = "Fire stations",
  "X06340458" = "Libraries",
  "X06340459" = "Places of worship",
  "X06340456" = "Halls and community centres",
  "Health"    = "Health",
  "Transport" = "Transport"
)


#' Services per 10,000 residents, by ward
#'
#' From ServiceTablesHIA.Rmd: counts of points of interest per ward (made in
#' QGIS), divided by ward population.
#'
#' @param poi_data POIsinWardRawCounts.csv read with `read.csv()`: one row
#'   per ward, a `WARD` name column and one count column per service
#' @param ward_level_populations Ward populations from the pipeline
#'   (`code`, `population`)
#'
#' @returns One row per ward per service: `count`, `population`,
#'   `per_10000`, `rank` (1 = most services per resident; tied wards share
#'   the lowest rank), `tied` and `max_rank`
summarise_services_by_ward <- function(poi_data, ward_level_populations) {
  poi <- poi_data |>
    mutate(WARD = trimws(iconv(WARD, from = "", to = "UTF-8", sub = "")))

  unmatched <- setdiff(poi$WARD, glasgow_wards_and_codes$MMWard_Name)
  if (length(unmatched) > 0) {
    stop("Ward names in the POI file not found in the ward list: ",
         paste(unmatched, collapse = ", "))
  }

  poi |>
    inner_join(glasgow_wards_and_codes, by = join_by(WARD == MMWard_Name)) |>
    select(MMWard_Code, all_of(names(service_columns))) |>
    pivot_longer(-MMWard_Code, names_to = "column", values_to = "count") |>
    left_join(
      ward_level_populations |> select(MMWard_Code = code, population),
      by = "MMWard_Code"
    ) |>
    with_ward_names() |>
    mutate(
      Service = factor(service_columns[column], levels = service_columns),
      per_10000 = (count / population) * 10000,
      rank = if_else(per_10000 == 0, 23, min_rank(desc(per_10000))),
      tied = rank %in% rank[duplicated(rank)],
      max_rank = max(rank),
      .by = column
    ) |>
    select(MMWard_Name, MMWard_Code, Service, count, population, per_10000, rank, tied, max_rank) |>
    arrange(MMWard_Name, Service)
}
