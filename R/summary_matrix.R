# Summary matrix: all wards compared across indicators ---------------------------
#
# Wards in columns, indicators grouped by theme in rows.
# - Demographics, services and digital access: rank 1 (least vulnerable) to
#   23 (most vulnerable), shaded white to red.
# - Health risks and vulnerabilities: NOT ranked. Cells show the ward's
#   actual value (collated_health_stats$value); shading uses the standardised
#   value (std_value, flipped so positive = better): green = better than the
#   Glasgow average, orange = worse.
# Rendered to its own document by qmd/summary_matrix.qmd.

health_section <- "Health risks and vulnerabilities"

#' Collect every ward's ranks and health scores in one long table
#'
#' @param demographic_tables List of the dem_perc_* targets (each has a
#'   `<label>_rank` column)
#' @param collated_health_stats The `collated_health_stats` target
#' @param service_stats,broadband_stats The `service_stats` and
#'   `broadband_stats` targets
summary_matrix_data <- function(demographic_stats, collated_health_stats,
                                service_stats, broadband_stats) {
  demographics <- demographic_stats |>
    transmute(MMWard_Name, indicator = as.character(indicator), rank = as.integer(rank),
              tied, max_rank,
              section = "Demographics", ranked = TRUE, score = NA_real_, text = NA_character_)

  # Health: the cell shows the ward's actual value; the shading uses the
  # standardised value, flipped so that positive = better for every indicator
  health <- collated_health_stats |>
    canonical_ward_names() |>
    left_join(health_profile_directions, by = "Variable") |>
    transmute(
      MMWard_Name,
      indicator = stringr::str_remove(as.character(Description), "\u00B2"),
      section = health_section, ranked = FALSE, rank = NA_integer_,
      score = std_value * dir,
      text = format_health_value(Variable, value),
      glasgow_text = format_health_value(Variable, Glasgow_mean)
    ) |>
    mutate(indicator = paste0(indicator, " [Glasgow: ", glasgow_text, "]")) |>
    select(-glasgow_text)

  services <- service_stats |>
    transmute(MMWard_Name, indicator = as.character(Service), rank = as.integer(rank),
              tied, max_rank,
              section = "Services important in a climate emergency", ranked = TRUE,
              score = NA_real_, text = NA_character_)

  broadband <- broadband_stats |>
    transmute(MMWard_Name, indicator = "Premises unable to receive 30 Mbit/s broadband",
              rank = as.integer(broadband_rank), tied = broadband_tied,
              max_rank = broadband_max_rank, section = "Digital access",
              ranked = TRUE, score = NA_real_, text = NA_character_)

  bind_rows(demographics, services, broadband, health) |>
    mutate(section = forcats::fct_inorder(section),
           indicator = forcats::fct_inorder(indicator))
}

#' Use the official ward name for every row, matched on ward code
canonical_ward_names <- function(df) {
  df |>
    select(-MMWard_Name) |>
    inner_join(glasgow_wards_and_codes, by = "MMWard_Code")
}


#' Format health values for the matrix cells
#'
#' Bad health is stored as a proportion and shown as a percentage (no % sign,
#' the label already says %); NDVI to 2 decimal
#' places; everything else (air quality, healthy life expectancy) to 1.
format_health_value <- function(Variable, value) {
  dplyr::case_when(
    is.na(value) ~ "\u2013",
    Variable == "health_bad_health" ~ sprintf("%.1f", value * 100), # label says (%)
    Variable == "greenspace" ~ sprintf("%.2f", value),
    .default = sprintf("%.1f", value)
  )
}


#' Colour for a health score: -1 (worse, orange) .. +1 (better, green)
score_fill <- function(score) {
  ramp <- grDevices::colorRamp(c("#D94801", "#FDAE6B", "#FFFFFF", "#A1D99B", "#238B45"))
  s <- pmin(pmax(score, -1), 1)
  out <- rep("transparent", length(s))
  ok <- !is.na(s)
  if (any(ok)) {
    rgb <- ramp((s[ok] + 1) / 2)
    out[ok] <- grDevices::rgb(rgb[, 1], rgb[, 2], rgb[, 3], maxColorValue = 255)
  }
  out
}

#' Signed score with a true minus sign, e.g. "+0.45", "-0.72"
fmt_score <- function(x, digits = 2) {
  out <- formatC(abs(x), format = "f", digits = digits)
  dplyr::case_when(
    is.na(x) ~ "\u2013",
    round(x, digits) == 0 ~ out,
    x > 0 ~ paste0("+", out),
    .default = paste0("\u2212", out)
  )
}


# Reference numbers for the superscripts in the matrix. They must match the
# order of the citations in the "Sources" line of qmd/summary_matrix.qmd,
# which is what sets the numbers in its reference list.
summary_matrix_refs <- c(
  census = 1, priority_families = 2, nrs_ward_pop = 3, nrs_dz_pop = 4,
  ahah = 5, thistle = 6, os_poi = 7, ofcom = 8, nrs_oa_lookup = 9
)

#' Superscript reference numbers for each matrix row
matrix_row_refs <- function(section, indicator, refs = summary_matrix_refs) {
  section <- as.character(section); indicator <- as.character(indicator)
  dplyr::case_when(
    grepl("^Children|^Under 16s", indicator) ~ as.character(refs[["priority_families"]]),
    section == "Demographics" ~ as.character(refs[["census"]]),
    section == "Services important in a climate emergency" ~ as.character(refs[["os_poi"]]),
    section == "Digital access" ~ paste(refs[["ofcom"]], refs[["nrs_oa_lookup"]], sep = ","),
    grepl("life expectancy", indicator, ignore.case = TRUE) ~ as.character(refs[["thistle"]]),
    grepl("health", indicator, ignore.case = TRUE) ~ as.character(refs[["census"]]),
    .default = as.character(refs[["ahah"]])
  )
}

#' The matrix as a flextable (landscape page width)
#'
#' Called once for the ranked indicators and once for the health indicators
#' (see the `summary_matrix` target), so each goes on its own page.
make_summary_matrix <- function(matrix_data, width = 9.9) {
  # Always exactly the 23 official wards, so every row has one cell per ward
  wards <- sort(glasgow_wards_and_codes$MMWard_Name)
  matrix_data <- matrix_data |>
    filter(MMWard_Name %in% wards) |>
    tidyr::complete(tidyr::nesting(section, indicator, ranked), MMWard_Name = wards)

  footnotes <- c(
    if (any(matrix_data$ranked)) c(
      paste("Each cell is the ward's rank among Glasgow's 23 wards,",
            "from 1 (least vulnerable, white) to 23 (most vulnerable, dark red). Superscripts refer to the references."),
      {
        r <- matrix_data |> filter(ranked) |> distinct(indicator, max_rank) |>
          filter(!is.na(max_rank))
        tie_footnote(r$indicator, r$max_rank, any(matrix_data$tied %in% TRUE))
      },
      if (any(matrix_data$section == "Services important in a climate emergency"))
        paste("\u00a9 Crown copyright and database rights OS Points of Interest 2026 OS AC0000818447.",
              "\u24bd Hawlfraint y Goron a hawliau cronfa ddata OS Points of Interest 2026 OS AC0000818447.")
    ),
    if (any(!matrix_data$ranked))
      paste("Health indicators are not ranked. Each cell shows the ward's actual value; the Glasgow average is in brackets after each indicator.",
            "Shading shows how far the ward is from the Glasgow average (as in the ward profile health plot):",
            "green = better than average, orange = worse, darker = further from the average. Superscripts refer to the references.")
  )

  cells <- matrix_data |>
    mutate(
      MMWard_Name = factor(MMWard_Name, levels = wards),
      text = coalesce(if_else(ranked, rank_label(rank, tied), text), "\u2013"),
      fill = if_else(ranked, rank_fill(rank), score_fill(score)),
      ink = if_else(ranked, rank_text_colour(rank),
                    if_else(!is.na(score) & abs(score) > 0.6, "#FFFFFF", "#303030"))
    ) |>
    arrange(section, indicator, MMWard_Name)

  section_label <- function(sec) {
    if (sec == health_section) {
      paste0(sec, ": ward values, shaded by difference from the Glasgow average (not ranked; green = better, orange = worse)")
    } else {
      paste0(sec, ": ranked 1 (least vulnerable) to 23 (most vulnerable)")
    }
  }

  # One heading row per section, then its indicators
  rows <- list(); fills <- list(); inks <- list()
  is_heading <- logical(); grp <- integer(); is_score <- logical(); row_sec <- character()
  for (sec in levels(droplevels(cells$section))) {
    rows[[length(rows) + 1]] <- c(section_label(sec), rep("", length(wards)))
    fills[[length(fills) + 1]] <- rep(gallant_green_light, length(wards) + 1)
    inks[[length(inks) + 1]] <- rep(gallant_green, length(wards) + 1)
    is_heading <- c(is_heading, TRUE); is_score <- c(is_score, FALSE); row_sec <- c(row_sec, sec)
    grp <- c(grp, length(unique(grp)) + 1L)
    sec_cells <- filter(cells, section == sec)
    for (ind in levels(droplevels(sec_cells$indicator))) {
      x <- filter(sec_cells, indicator == ind)
      rows[[length(rows) + 1]] <- c(ind, x$text)
      fills[[length(fills) + 1]] <- c("transparent", x$fill)
      inks[[length(inks) + 1]] <- c("#303030", x$ink)
      is_heading <- c(is_heading, FALSE); is_score <- c(is_score, !x$ranked[1]); row_sec <- c(row_sec, sec)
      grp <- c(grp, grp[length(grp)])
    }
  }

  col_keys <- c("indicator", paste0("w", seq_along(wards)))
  tab <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(tab) <- col_keys
  tab$section_group <- grp # hidden; keeps each section together on a page
  fill_m <- do.call(rbind, fills)
  ink_m <- do.call(rbind, inks)
  ward_cols <- col_keys[-1]
  indicator_width <- 2.9

  ft <- flextable::flextable(tab, col_keys = col_keys) |>
    flextable::set_header_labels(values = stats::setNames(
      as.list(c("Indicator", wards)), col_keys)) |>
    flextable::theme_vanilla() |>
    flextable::bg(bg = "#FFFFFF", part = "header") |>
    flextable::color(color = "#303030", part = "header") |>
    flextable::bold(part = "header") |>
    flextable::hline_bottom(border = officer::fp_border(color = "#303030", width = 1), part = "header") |>
    flextable::rotate(j = ward_cols, rotation = "btlr", part = "header") |>
    flextable::valign(valign = "bottom", part = "header") |>
    flextable::align(j = ward_cols, align = "center", part = "all") |>
    flextable::align(j = "indicator", align = "left", part = "all") |>
    flextable::fontsize(size = 8, part = "all") |>
    flextable::padding(padding = 2, part = "all") |>
    flextable::fontsize(j = ward_cols, size = 7, part = "header") |>
    flextable::padding(j = ward_cols, padding.left = 0.5, padding.right = 0.5, part = "header") |>
    flextable::height(height = 1.5, part = "header") |>
    flextable::hrule(rule = "exact", part = "header")

  for (k in seq_along(col_keys)) {
    ft <- ft |>
      flextable::bg(j = col_keys[k], bg = fill_m[, k], part = "body") |>
      flextable::color(j = col_keys[k], color = ink_m[, k], part = "body")
  }

  # Smaller text and padding so scores like "+0.45" fit the narrow columns
  if (any(is_score)) {
    ft <- ft |>
      flextable::fontsize(i = which(is_score), j = ward_cols, size = 7, part = "body") |>
      flextable::padding(i = which(is_score), j = ward_cols, padding.left = 0.5,
                         padding.right = 0.5, part = "body")
  }

  for (i in which(is_heading)) {
    ft <- flextable::merge_at(ft, i = i, j = seq_along(col_keys), part = "body")
  }

  # Superscript source numbers after each indicator name
  ind_rows <- which(!is_heading)
  ft <- flextable::compose(
    ft, i = ind_rows, j = "indicator", part = "body",
    value = flextable::as_paragraph(
      flextable::as_chunk(tab$indicator[ind_rows]),
      flextable::as_sup(matrix_row_refs(row_sec[ind_rows], tab$indicator[ind_rows]))
    )
  )

  # Ranked table: every row the same height (labels fit on one line at this
  # column width). Health labels are longer, so those rows can grow.
  if (all(matrix_data$ranked)) {
    ft <- ft |>
      flextable::height(i = seq_len(nrow(tab)), height = 0.21, part = "body") |>
      flextable::hrule(i = seq_len(nrow(tab)), rule = "exact", part = "body")
  }

  ft |>
    flextable::bold(i = which(is_heading), part = "body") |>
    flextable::border_inner_v(border = officer::fp_border(color = "#FFFFFF", width = 0.5), part = "body") |>
    flextable::width(j = "indicator", width = indicator_width) |>
    flextable::width(j = ward_cols, width = (width - indicator_width) / length(wards)) |>
    flextable::add_footer_lines(footnotes) |>
    flextable::fontsize(size = 8, part = "footer") |>
    flextable::color(color = "#595959", part = "footer") |>
    flextable::set_table_properties(layout = "fixed", opts_word = list(split = FALSE)) |>
    flextable::paginate(init = TRUE, hdr_ftr = TRUE, group = "section_group", group_def = "rle")
}
