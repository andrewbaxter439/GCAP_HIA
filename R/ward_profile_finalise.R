# Ward profile module: final documents -------------------------------------------
#
# Quarto can't float an image, so the ward template puts the GALLANT logo in
# the title line. float_logo_docx() turns that logo into a floating image at
# the top right of page 1 (text wraps around it). The ward_profiles target
# runs it on each rendered report in place; ward_report has
# cue = tar_cue(file = FALSE) so that edit doesn't trigger a re-render.
# It also widens two-column layout tables (the side-by-side map headings) to
# half the page each: Quarto always makes their columns 7 cm wide.

#' Copy a .docx, making the image with this alt text float top right
#'
#' @param in_path Rendered report
#' @param out_path Where to save the final document
#' @param alt Alt text of the image to float (as written in the qmd)
float_logo_docx <- function(in_path, out_path, alt = "GALLANT logo") {
  tmp <- tempfile("docx_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(in_path, exdir = tmp)

  doc_path <- file.path(tmp, "word", "document.xml")
  xml <- readChar(doc_path, file.size(doc_path), useBytes = TRUE)

  # The logo's <wp:inline> drawing (identified by its alt text)
  pattern <- paste0("<wp:inline[^>]*>(?:(?!</wp:inline>).)*?descr=\"", alt,
                    "\"(?:(?!</wp:inline>).)*?</wp:inline>")
  m <- regmatches(xml, regexpr(pattern, xml, perl = TRUE, useBytes = TRUE))

  already_floating <- grepl(paste0("<wp:anchor[^>]*>(?:(?!</wp:anchor>).)*?descr=\"", alt, "\""),
                            xml, perl = TRUE, useBytes = TRUE)

  if (length(m) == 1) {
    inner <- sub("^<wp:inline[^>]*>", "", sub("</wp:inline>$", "", m, useBytes = TRUE), useBytes = TRUE)
    extent <- regmatches(inner, regexpr("<wp:extent[^>]*/>", inner, useBytes = TRUE))
    rest <- sub("^.*?<wp:extent[^>]*/>(<wp:effectExtent[^>]*/>)?", "", inner,
                perl = TRUE, useBytes = TRUE)
    anchor <- paste0(
      '<wp:anchor distT="0" distB="72000" distL="144000" distR="0" simplePos="0" ',
      'relativeHeight="251659264" behindDoc="0" locked="0" layoutInCell="1" allowOverlap="0">',
      '<wp:simplePos x="0" y="0"/>',
      '<wp:positionH relativeFrom="margin"><wp:align>right</wp:align></wp:positionH>',
      '<wp:positionV relativeFrom="margin"><wp:posOffset>0</wp:posOffset></wp:positionV>',
      extent,
      '<wp:effectExtent l="0" t="0" r="0" b="0"/>',
      '<wp:wrapSquare wrapText="left"/>',
      rest,
      '</wp:anchor>'
    )
    xml <- sub(m, anchor, xml, fixed = TRUE, useBytes = TRUE)
  } else if (!already_floating) {
    warning("Logo not found in ", in_path, "; logo left in place")
  }

  # Quarto layout columns: 2 x 3960 twips -> half the A4 text width each
  xml <- gsub('<w:gridCol w:w="3960" /><w:gridCol w:w="3960" />',
              '<w:gridCol w:w="4873" /><w:gridCol w:w="4873" />',
              xml, fixed = TRUE, useBytes = TRUE)
  writeBin(charToRaw(xml), doc_path)

  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(out_path)) file.remove(out_path)
  # zip() works from inside `root`, so give it the full output path
  out_full <- file.path(normalizePath(dirname(out_path)), basename(out_path))
  zip::zip(
    zipfile = out_full,
    files = list.files(tmp, recursive = TRUE, all.files = TRUE),
    root = tmp
  )
  out_path
}
