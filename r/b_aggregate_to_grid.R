# Aggregate a fine raster onto a coarser raster's grid by averaging every
# non-NA fine cell that falls inside each coarse cell -- a fast, matrix-based
# replacement for resample_to_grid() (r/b_resample_to_grid.R) for the special
# case where the fine grid NESTS exactly inside the coarse one (the coarse
# resolution is a whole multiple of the fine one and both grids share cell
# edges). In that case every fine cell lies wholly inside one coarse cell, so
# terra::resample(method = "average")'s coverage-weighted mean reduces to a
# plain mean of the contributing non-NA fine cells -- which is exactly what
# this computes.
#
# Built for monthly_gpp_rast_coarse (_targets.R, GPP section ix.): GPP's
# 1/240 degree (~500 m) grid nests 24 x 24 inside the 0.1 degree covariate
# grid, and terra::resample() took ~6 hours for its ~320 monthly layers. This
# instead reads the source in blocks of whole rows (the natural access order
# for the pipeline's row-strip GeoTIFFs, which store every layer of a row
# together), maps each fine cell to its coarse cell once, and sums each
# block with base R's rowsum() -- a grouped column sum over the whole
# cell x layer matrix at once, in compiled code, rather than per layer.
#
# Grids that don't nest (resolution not a whole multiple, or edges offset by
# part of a cell) would need genuine partial-coverage weights, so they stop
# with an error rather than silently returning a centre-assigned
# approximation -- use resample_to_grid() for those.
#
# Arguments:
#   source          SpatRaster to aggregate (the finer raster)
#   template        SpatRaster whose grid (extent, resolution, CRS) source is
#                   aggregated onto -- only its geometry is used (first layer)
#   margin_deg      degrees of margin added around source's own extent before
#                   cropping template (default 0.5) -- matches resample_to_grid()
#                   so both return the same output extent
#   values_per_block  approximate number of cell x layer values read per block
#                   (default 1e8, ~0.8 GB as doubles) -- trades memory for
#                   fewer reads
#   tolerance       allowed departure from exact nesting, as a fraction of one
#                   fine cell (default 0.01) -- absorbs floating-point noise in
#                   grid definitions (e.g. an extent stored as -38.80001)
#
# Returns a SpatRaster on template's (cropped) grid, one layer per source
# layer, with source's layer names (and time, if set) preserved. A coarse cell
# with no non-NA fine cell inside it is NA.

aggregate_to_grid <- function(source, template, margin_deg = 0.5, values_per_block = 1e8, tolerance = 0.01) {

  # A CRS mismatch would silently misalign every cell, as in resample_to_grid().
  if (!terra::same.crs(source, template)) {
    stop("aggregate_to_grid(): source and template have different CRS -- reproject one of them first.")
  }

  # Crop template to source's extent plus margin, identically to resample_to_grid(), so the output extent matches it.
  source_ext <- terra::ext(source)
  template_cropped <- terra::crop(template[[1]], terra::ext(
    source_ext$xmin - margin_deg, source_ext$xmax + margin_deg,
    source_ext$ymin - margin_deg, source_ext$ymax + margin_deg
  ))

  # How many fine cells span one coarse cell, in x and y -- must be (near) whole numbers for the grids to nest.
  cells_per_coarse <- terra::res(template_cropped) / terra::res(source)
  # Offset between the two grids' left/bottom edges, in fine cells -- must also be (near) whole numbers.
  edge_offset <- c(
    (terra::xmin(source) - terra::xmin(template_cropped)) / terra::res(source)[1],
    (terra::ymin(source) - terra::ymin(template_cropped)) / terra::res(source)[2]
  )
  # Departure of each from the nearest whole number.
  misfit <- abs(c(cells_per_coarse, edge_offset) - round(c(cells_per_coarse, edge_offset)))
  if (any(misfit > tolerance)) {
    stop(
      "aggregate_to_grid(): source grid does not nest inside template's grid (cells per coarse cell: ",
      paste(signif(cells_per_coarse, 6), collapse = " x "), "; edge offset in fine cells: ",
      paste(signif(edge_offset, 6), collapse = ", "), ") -- use resample_to_grid() instead."
    )
  }

  # Coarse column of each fine column, from the fine cell's centre (NA if outside template_cropped).
  coarse_col <- terra::colFromX(template_cropped, terra::xFromCol(source, seq_len(terra::ncol(source))))
  # Coarse row of each fine row, likewise.
  coarse_row <- terra::rowFromY(template_cropped, terra::yFromRow(source, seq_len(terra::nrow(source))))

  n_layers <- terra::nlyr(source)
  n_coarse <- terra::ncell(template_cropped)

  # Running per-coarse-cell totals across all blocks: sum of non-NA fine values, and how many there were.
  coarse_sum   <- matrix(0, nrow = n_coarse, ncol = n_layers)
  coarse_count <- matrix(0, nrow = n_coarse, ncol = n_layers)

  # Rows per block sized to roughly values_per_block values (whole rows only, at least one).
  rows_per_block <- max(1, floor(values_per_block / (terra::ncol(source) * n_layers)))
  block_starts   <- seq(1, terra::nrow(source), by = rows_per_block)

  # Keep the source open across all blocks rather than reopening it per read.
  terra::readStart(source)
  on.exit(terra::readStop(source), add = TRUE)

  for (row_start in block_starts) {
    n_rows <- min(rows_per_block, terra::nrow(source) - row_start + 1)
    block_rows <- row_start:(row_start + n_rows - 1)

    # Cell x layer matrix for this block, cells in row-major order (all columns of the first row, then the next).
    block_values <- terra::readValues(source, row = row_start, nrows = n_rows, mat = TRUE)

    # Coarse cell of each fine cell in the block, in the same row-major order.
    block_coarse_cell <- terra::cellFromRowCol(
      template_cropped,
      rep(coarse_row[block_rows], each = terra::ncol(source)),
      rep(coarse_col, times = n_rows)
    )

    # Drop fine cells that fall outside template_cropped (none expected, given the margin).
    inside <- !is.na(block_coarse_cell)
    block_values      <- block_values[inside, , drop = FALSE]
    block_coarse_cell <- block_coarse_cell[inside]

    # Indicator of which values are real data, then zero the NAs so they add nothing to the sums.
    is_valid <- !is.na(block_values)
    block_values[!is_valid] <- 0

    # Grouped column sums by coarse cell -- one compiled pass over the whole block, every layer at once.
    block_sum   <- rowsum(block_values, block_coarse_cell)
    block_count <- rowsum(is_valid * 1, block_coarse_cell)

    # rowsum() names its rows by the group (coarse cell) -- add each block's totals into those cells.
    touched <- as.integer(rownames(block_sum))
    coarse_sum[touched, ]   <- coarse_sum[touched, ] + block_sum
    coarse_count[touched, ] <- coarse_count[touched, ] + block_count
  }

  # Mean of the non-NA fine cells; NA where a coarse cell had none.
  coarse_mean <- coarse_sum / coarse_count
  coarse_mean[coarse_count == 0] <- NA

  # Write the result onto template_cropped's grid, one layer per source layer.
  out <- terra::rast(template_cropped, nlyrs = n_layers)
  terra::values(out) <- coarse_mean
  names(out) <- names(source)
  # Carry time stamps across too, where the source has them.
  if (terra::has.time(source)) terra::time(out) <- terra::time(source)
  out
}
