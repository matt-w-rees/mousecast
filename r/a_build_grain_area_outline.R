# Outline of Australia's grain-growing area, for drawing on survey maps.
#
# Built from the SA2 cropping-region layer (every grain-growing SA2, clipped to its cropping land --
# see r/a_attach_cropping_system.R), dissolved into its external border only: holes left between
# neighbouring regions are dropped, then the border is lightly smoothed so it reads as an outline
# rather than jagged land-use edges. GRDC subregions were tried first but run out to the coast and far
# inland, so their outline mostly traced the coastline.
#
# Arguments:
#   cropping_regions  the SA2 cropping-region layer (sf)
#   simplify_m        smoothing tolerance in metres (default ~1 km)
#
# Returns an sfc of the outline polygon(s), in EPSG:4326.
build_grain_area_outline <- function(cropping_regions, simplify_m = 1000) {
  cropping_regions |>
    sf::st_transform(4326) |>
    sf::st_make_valid() |>
    # Dissolve all regions into one (multi)polygon.
    sf::st_union() |>
    # Keep each polygon's outer ring only, dropping the holes between neighbouring regions.
    sf::st_cast("POLYGON") |>
    lapply(function(poly) sf::st_polygon(poly[1])) |>
    sf::st_sfc(crs = 4326) |>
    # Re-dissolve, since filling holes can make polygons overlap.
    sf::st_union() |>
    # Light smoothing of the border.
    sf::st_simplify(dTolerance = simplify_m)
}
