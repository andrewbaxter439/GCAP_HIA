# Ward profile module: map sizing ----------------------------------------------
#
# Andy's save_area_*_plots_png targets save every map at 17 x 10 cm, so a tall,
# narrow ward is drawn small with empty space either side. For the profiles we
# save extra copies of the same ggplot objects (area_use_graphs,
# area_risk_graphs) sized to each ward's shape, and choose whichever layout
# gives the bigger map on page 2:
# - "stacked": full page width, one map above the other (wide wards)
# - "side_by_side": half page width each (tall or roughly square wards)
# Andy's own PNGs and targets are unchanged.

# Space on page 2 (cm), A4 with the margins in templates_gallant.docx, after
# the health plot, headings and OS attribution lines
profile_map_space <- list(
  page_width = 17,
  half_width = 8.6,
  stacked_height = 7.6,       # each of the two stacked maps
  side_by_side_height = 16,   # the single row of two maps
  extra_height = 1.6          # map title and legend, around the map panel
)

#' Height / width of a ward map (in km, so on-screen shape)
#'
#' Uses the corners of the ggmap background (the plot's data); falls back to
#' the bounding box of the ward boundary layer.
map_aspect <- function(map_plot) {
  d <- tryCatch(map_plot$data, error = function(e) NULL)
  if (is.data.frame(d) && all(c("lon", "lat") %in% names(d))) {
    lon <- range(d$lon); lat <- range(d$lat)
  } else {
    bb <- sf::st_bbox(map_plot$layers[[which(vapply(
      map_plot$layers, \(l) inherits(l$geom, "GeomSf"), logical(1)))[1]]]$data)
    lon <- bb[c("xmin", "xmax")]; lat <- bb[c("ymin", "ymax")]
  }
  diff(lat) / (diff(lon) * cos(mean(lat) * pi / 180))
}

#' Layout and PNG size for a ward's two maps
#'
#' Compares the map panel width each layout allows and picks the larger.
profile_map_layout <- function(map_plot, space = profile_map_space) {
  a <- map_aspect(map_plot)
  panel_h <- function(h) h - space$extra_height
  stacked_w <- min(space$page_width, panel_h(space$stacked_height) / a)
  side_w <- min(space$half_width, panel_h(space$side_by_side_height) / a)
  side_by_side <- side_w > stacked_w
  width <- if (side_by_side) space$half_width else space$page_width
  max_h <- if (side_by_side) space$side_by_side_height else space$stacked_height
  list(
    aspect = a,
    side_by_side = side_by_side,
    width_cm = width,
    height_cm = min(max_h, width * a + space$extra_height)
  )
}

#' Save a ward's land use and hazards maps at the profile size
#'
#' Side by side: both maps drawn into one image, so they line up exactly.
#' Stacked: two images.
#'
#' @returns The file path(s): one combined image, or land use then hazards
save_profile_maps <- function(ward, area_use_graph, area_risk_graph, layout) {
  stem <- paste0("graphs/png/", stringr::str_to_camel(ward))
  if (layout$side_by_side) {
    narrow <- ggplot2::theme(legend.text = ggplot2::element_text(size = 8),
                             plot.title = ggplot2::element_text(size = 10))
    pair <- gtable::gtable_matrix(
      "maps",
      matrix(list(ggplot2::ggplotGrob(area_use_graph + narrow),
                  ggplot2::ggplotGrob(area_risk_graph + narrow)), nrow = 1),
      widths = grid::unit(c(1, 1), "null"),
      heights = grid::unit(1, "null")
    )
    path <- paste0(stem, "_maps_profile.png")
    ggplot2::ggsave(path, pair, dpi = 600, units = "cm",
                    width = 2 * layout$width_cm, height = layout$height_cm,
                    bg = "white")
    return(path)
  }
  paths <- paste0(stem, c("_vdl_grn_profile.png", "_heat_flood_profile.png"))
  ggplot2::ggsave(paths[1], area_use_graph, dpi = 600, units = "cm",
                  width = layout$width_cm, height = layout$height_cm,
                  bg = "white")
  ggplot2::ggsave(paths[2], area_risk_graph, dpi = 600, units = "cm",
                  width = layout$width_cm, height = layout$height_cm,
                  bg = "white")
  paths
}
