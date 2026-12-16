# Table formatting for the ward profiles ------------------------------------------
#
# House style (GALLANT green headers, rank shading) and one function per ward
# table. Used by the ward_*_table targets in _targets.R.

# GALLANT green. Swap for the exact brand hex code if you have it; should match
# the heading colour in qmd/templates.docx.
gallant_green <- "#3A7D44"
gallant_green_light <- "#EAF3EB"

# Rank shading: 1 (least vulnerable) = white -> 23 (most vulnerable) = red
rank_palette_colours <- c("#FFFFFF", "#FFF2CC", "#FDD49E", "#FC8D59", "#D7301F")
rank_header <- "Rank\n(1 = least, 23 = most vulnerable)"
n_wards <- 23

# Reference numbers for the superscripts in the ward tables. They must match
# the order in which the citations first appear in the section headings of
# qmd/ward_template_static.qmd (that order sets the reference list numbers).
ward_profile_refs <- c(
  census = 1, priority_families = 2, nrs_ward_pop = 3, os_poi = 4,
  ofcom = 5, nrs_oa_lookup = 6
)

#' Add superscript reference numbers after the text in some cells
add_sup <- function(ft, i, j, text, sup, part = "body") {
  flextable::compose(
    ft, i = i, j = j, part = part,
    value = flextable::as_paragraph(flextable::as_chunk(text), flextable::as_sup(as.character(sup)))
  )
}

rank_fill <- function(rank, n_ranks = 23) {
  rank <- suppressWarnings(as.integer(rank))
  pal <- grDevices::colorRampPalette(rank_palette_colours)(n_ranks)
  out <- pal[pmin(pmax(rank, 1), n_ranks)]
  out[is.na(rank)] <- "transparent"
  out
}

rank_text_colour <- function(rank, n_ranks = 23) {
  rank <- suppressWarnings(as.integer(rank))
  ifelse(!is.na(rank) & rank / n_ranks > 0.8, "#FFFFFF", "#303030")
}

fmt_count <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "\u2013", formatC(round(x), format = "d", big.mark = ","))
}

#' Rank as shown in tables: a star marks a rank shared with another ward
rank_label <- function(rank, tied) {
  ifelse(is.na(rank), "\u2013", paste0(rank, ifelse(tied, "*", "")))
}

#' Footnote lines explaining tied ranks
#'
#' @param indicator,max_rank,tied One value per indicator row (max_rank is
#'   the highest rank any ward got for that indicator)
#' @returns NULL if there are no ties, otherwise one sentence
tie_footnote <- function(indicator, max_rank, tied) {
  info <- unique(data.frame(indicator = as.character(indicator), max_rank = max_rank))
  short <- info[info$max_rank < n_wards, ]
  if (!any(tied) && nrow(short) == 0) return(NULL)
  paste0(
    "* Tied with another ward (tied wards share the lowest rank of their group)",
    if (nrow(short) > 0)
      paste0("; because of ties, the highest rank given is ",
             paste0(short$max_rank, " for ", tolower(short$indicator), collapse = ", "))
    else "",
    "."
  )
}

#' Ward population from `ward_level_populations` (matched on ward code)
ward_population <- function(ward_level_populations, ward_name) {
  code <- glasgow_wards_and_codes$MMWard_Code[glasgow_wards_and_codes$MMWard_Name == ward_name]
  ward_level_populations$population[ward_level_populations$code == code]
}

#' Shared look for every ward table
#'
#' @param footnote Character vector, one footer line per element
style_ward_table <- function(ft, footnote = NULL, rank_col = NULL, rank_values = NULL) {
  ft <- ft |>
    flextable::theme_vanilla() |>
    flextable::bg(bg = gallant_green, part = "header") |>
    flextable::color(color = "#FFFFFF", part = "header") |>
    flextable::bold(part = "header") |>
    flextable::fontsize(size = 9, part = "all") |>
    flextable::valign(valign = "center", part = "all") |>
    flextable::valign(valign = "bottom", part = "header") |>
    flextable::align(align = "center", part = "all") |>
    flextable::align(j = 1, align = "left", part = "all") |>
    flextable::padding(padding.top = 2, padding.bottom = 2, padding.left = 4,
                       padding.right = 4, part = "all") |>
    flextable::border_outer(border = officer::fp_border(color = gallant_green, width = 1)) |>
    flextable::border_inner_h(border = officer::fp_border(color = "#D9D9D9", width = 0.5),
                              part = "body")

  if (!is.null(rank_col)) {
    ft <- ft |>
      flextable::bg(j = rank_col, bg = rank_fill(rank_values), part = "body") |>
      flextable::color(j = rank_col, color = rank_text_colour(rank_values), part = "body") |>
      flextable::bold(j = rank_col, part = "body")
  }

  if (!is.null(footnote)) {
    ft <- ft |>
      flextable::add_footer_lines(paste(footnote, collapse = " ")) |>
      flextable::fontsize(size = 7.5, part = "footer") |>
      flextable::color(color = "#595959", part = "footer") |>
      flextable::align(align = "left", part = "footer") |>
      flextable::padding(padding.top = 1, padding.bottom = 1, part = "footer")
  }

  ft |>
    flextable::set_table_properties(layout = "fixed", opts_word = list(split = FALSE))
}


#' Demographics: Indicator | Number (% of population) | Rank
#'
#' @param dem_ward One ward's rows from the `demographic_stats` target
#' @param population Ward population, shown in the footer
make_demographics_table <- function(dem_ward, population) {
  dem_ward <- dem_ward |> arrange(indicator)
  labels <- as.character(dem_ward$indicator)

  tab <- data.frame(
    Indicator = labels,
    value = ifelse(is.na(dem_ward$n),
                   dem_ward$pct_text,
                   paste0(fmt_count(dem_ward$n), " (", dem_ward$pct_text, ")")),
    rank = rank_label(dem_ward$rank, dem_ward$tied),
    check.names = FALSE
  )
  names(tab) <- c("Indicator", "Number (% of population)", rank_header)

  footnote <- c(
    paste0("Ward population: n = ", fmt_count(population), "."),
    tie_footnote(dem_ward$indicator, dem_ward$max_rank, dem_ward$tied)
  )

  row_refs <- ifelse(grepl("^Children|^Under 16s", labels),
                     ward_profile_refs[["priority_families"]], ward_profile_refs[["census"]])

  flextable::flextable(tab) |>
    style_ward_table(footnote, rank_col = 3, rank_values = dem_ward$rank) |>
    add_sup(i = seq_len(nrow(tab)), j = 1, text = labels, sup = row_refs) |>
    flextable::compose(
      i = 1, j = 1, part = "footer",
      value = flextable::as_paragraph(
        flextable::as_chunk(paste0("Ward population: n = ", fmt_count(population), ".")),
        flextable::as_sup(as.character(ward_profile_refs[["nrs_ward_pop"]])),
        flextable::as_chunk(paste0(" ", paste(footnote[-1], collapse = " ")))
      )
    ) |>
    flextable::width(width = c(3.4, 1.9, 1.4))
}


#' Services: Service | Number of services | Per 10,000 residents | Rank
#'
#' @param services_ward One ward's rows from `service_stats`
make_services_table <- function(services_ward) {
  tab <- data.frame(
    Service = as.character(services_ward$Service),
    count = fmt_count(services_ward$count),
    rate = formatC(services_ward$per_10000, format = "f", digits = 1),
    rank = rank_label(services_ward$rank, services_ward$tied),
    check.names = FALSE
  )
  names(tab) <- c("Service", "Number of services", "Services per 10,000 residents", rank_header)

  footnote <- c(
    paste0(
      "Rates use the ward population (n = ", fmt_count(services_ward$population[1]), "). ",
      "Fewer services per resident = more vulnerable."
    ),
    paste(
      "Health and Transport are grouped categories. Health = clinics and health centres, hospitals,",
      "accident and emergency hospitals, and walk-in centres. Transport = railway stations, junctions and halts;",
      "bus and coach stations, depots and companies; tram, metro and light railway stations and stops;",
      "and underground network stations."
    ),
    tie_footnote(services_ward$Service, services_ward$max_rank, services_ward$tied)
  )

  flextable::flextable(tab) |>
    style_ward_table(footnote, rank_col = 4, rank_values = services_ward$rank) |>
    add_sup(i = seq_len(nrow(tab)), j = 1, text = tab$Service, sup = ward_profile_refs[["os_poi"]]) |>
    flextable::width(width = c(2.8, 1.1, 1.4, 1.4))
}


#' Digital access: Indicator | Number of premises | % of all premises | Rank
#'
#' @param broadband_ward One ward's row from `broadband_stats`
make_broadband_table <- function(broadband_ward) {
  tab <- data.frame(
    Indicator = "Premises unable to receive 30 Mbit/s broadband",
    count = fmt_count(broadband_ward$unable_30mb),
    pct = sprintf("%.1f%%", broadband_ward$broadband_vulnerability),
    rank = rank_label(broadband_ward$broadband_rank, broadband_ward$broadband_tied),
    check.names = FALSE
  )
  names(tab) <- c("Indicator", "Number of premises", "% of all premises", rank_header)

  footnote <- c(
    paste0("Out of n = ", fmt_count(broadband_ward$all_premises), " premises in the ward."),
    tie_footnote("premises unable to receive 30 Mbit/s broadband",
                 broadband_ward$broadband_max_rank, broadband_ward$broadband_tied)
  )

  flextable::flextable(tab) |>
    style_ward_table(footnote, rank_col = 4, rank_values = broadband_ward$broadband_rank) |>
    add_sup(i = 1, j = 1, text = tab$Indicator,
            sup = paste(ward_profile_refs[["ofcom"]], ward_profile_refs[["nrs_oa_lookup"]], sep = ",")) |>
    flextable::width(width = c(3.3, 1.0, 1.0, 1.4))
}
