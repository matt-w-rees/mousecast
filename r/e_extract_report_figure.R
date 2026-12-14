# Copies one figure out of a rendered, self-contained Quarto report (an .html with every image embedded as
# base64) into its own PNG file, so another report can show the same figure without rebuilding it. Used by
# the annual report (quarto_reports/annual_report.qmd) for figures whose code needs large rasters or the
# fitted model, e.g. the GPP report's bias-correction maps -- re-running that code there would duplicate it
# and take minutes; reusing the rendered image keeps the two reports showing the identical figure.
#
# The figure is found by its caption, not its chunk label, since not every figure chunk has a "fig-" label
# (and so an html id) of its own. Its image is the last PNG embedded before that caption, which is how
# Quarto lays out a figure: the image, then its <figcaption>.
#
# Arguments:
#   html_path     path to the rendered, self-contained .html report
#   caption_text  a fragment of the figure's caption, as it appears in the html (exact match; avoid
#                 apostrophes and dashes, which Quarto may typeset differently from the qmd source)
#   out_path      where to write the PNG
#
# Returns out_path, for knitr::include_graphics().
extract_report_figure <- function(html_path, caption_text, out_path) {

  # The whole report as one string (self-contained reports are large, but well within memory).
  html <- paste(readLines(html_path, warn = FALSE), collapse = "\n")

  # Where the caption sits; a fragment that matches nothing (or a caption edited in the source report) is an error, not a wrong figure.
  caption_at <- regexpr(caption_text, html, fixed = TRUE)
  if (caption_at < 0) stop("No figure caption containing \"", caption_text, "\" in ", html_path)

  # The last embedded PNG before the caption is that figure's image.
  image_starts <- gregexpr("data:image/png;base64,", html, fixed = TRUE)[[1]]
  image_start <- max(image_starts[image_starts < caption_at])
  if (!is.finite(image_start)) stop("No embedded PNG before the caption \"", caption_text, "\" in ", html_path)

  # The base64 data runs from the prefix to the closing quote of the src attribute.
  data_start <- image_start + nchar("data:image/png;base64,")
  data_end <- regexpr("\"", substring(html, data_start), fixed = TRUE) - 1
  image_base64 <- substring(html, data_start, data_start + data_end - 1)

  # Decode and write the PNG.
  writeBin(base64enc::base64decode(image_base64), out_path)
  out_path
}
