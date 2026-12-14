# Build the DAS gap-fill paddock file: DAS Grain Intel paddock polygons that fill gaps in ePaddock
# within one AE zone (the SA Vic Mallee by default). Run once by hand, NOT by the pipeline:
#
#   source("r/a_build_das_gapfill_paddocks.R")
#   build_das_gapfill_paddocks(targets::tar_read(aez))
#
# Why: ePaddock leaves out many cropped paddocks among Mallee sandhills, so surveys, MouseAlert and
# farmer reports there were snapped to a neighbouring paddock or dropped. DAS maps most of them. An
# impact check (2026-12-10) found 14% of the Mallee's regularly cropped DAS area had no ePaddock,
# against 0.7-3% in every other zone, so only the Mallee is filled; elsewhere a missing paddock is
# hand-drawn (paddocks_by_hand.gpkg), with the survey-data-intake skill suggesting DAS outlines.
#
# ePaddock stays the paddock definition wherever it has a polygon (the user's rule); DAS geometry is
# used only where ePaddock has (almost) nothing. A DAS polygon is kept when:
#   1. a point on its surface lies in the AE zone;
#   2. DAS recorded a crop (anything but pasture or fallow) in at least min_years_cropped of its
#      winter seasons -- DAS also maps pasture well outside the cropping land;
#   3. ePaddock covers less than max_epaddock_cover of it (ePaddock rasterised at cell_m metres and
#      averaged over the polygon, which is fast enough for the ~200,000 DAS polygons per state);
#   4. after clipping away any ePaddock or hand-drawn paddock it overlaps (so a point can only ever
#      fall in one paddock, and ePaddock/hand-drawn keep priority), at least min_kept_share of it is
#      left.
# A DAS polygon near the SA/Vic border can appear in both state files; the second copy is dropped.
#
# The file is frozen: each polygon carries its own paddock_id (8000001 onwards), which the pipeline
# reads as is, so survey histories keep their paddock when DAS delivers a new version. The function
# refuses to overwrite an existing file. To add paddocks later, append new rows with new ids rather
# than rebuilding.
#
# DAS data is confidential: the file goes under raw_data/ (git-ignored), and paddock outlines must
# never appear in anything committed or published.
#
# Arguments:
#   aez                  AE zone polygons (the pipeline's aez target), with an ae_zone column
#   zone                 the AE zone to fill
#   das_dir              folder of DAS state GeoPackages (latest version is used)
#   das_states           state files to read (the Mallee spans SA and VIC)
#   epaddocks_dir        folder of the per-state ePaddock shapefiles
#   hand_drawn_path      hand-drawn paddock file
#   out_path             output GeoPackage
#   min_years_cropped    minimum winter seasons cropped (of DAS's eight, 2018-25)
#   max_epaddock_cover   largest share of a DAS polygon ePaddock may cover
#   min_kept_share       smallest share of a DAS polygon that must remain after clipping
#   cell_m               raster cell size (m) for ePaddock cover
#   first_id             paddock_id of the first polygon
#
# Writes out_path (WGS84) with paddock_id, das_id, das_state, das_version, years_cropped,
# epaddock_cover, das_ha and kept_ha, and returns it invisibly.

build_das_gapfill_paddocks <- function(aez,
                                       zone               = "SA Vic Mallee",
                                       das_dir            = "raw_data/predictor_variables/das_grain_data",
                                       das_states         = c("SA", "VIC"),
                                       epaddocks_dir      = "raw_data/predictor_variables/epaddocks/data/DAP",
                                       hand_drawn_path    = "raw_data/predictor_variables/paddocks_by_hand/paddocks_by_hand.gpkg",
                                       out_path           = "raw_data/predictor_variables/paddocks_by_hand/paddocks_das_gapfill.gpkg",
                                       min_years_cropped  = 3,
                                       max_epaddock_cover = 0.2,
                                       min_kept_share     = 0.5,
                                       cell_m             = 50,
                                       first_id           = 8000001) {

  # The file is frozen once built (see header): never overwrite it.
  if (file.exists(out_path)) stop(out_path, " already exists: append to it instead of rebuilding (paddock ids must not change).")

  # Planar geometry: some ePaddock and DAS polygons fail s2's validity checks; restored on exit.
  s2_was_on <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_was_on)), add = TRUE)

  # The zone, in Australian Albers (metres).
  zone_sf <- aez |>
    dplyr::filter(ae_zone == zone) |>
    sf::st_make_valid() |>
    sf::st_union() |>
    sf::st_transform(3577)
  # The zone's bounding box as a WGS84 read filter, so only nearby polygons are read from each file.
  zone_wkt <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(sf::st_transform(zone_sf, 4326))))

  # Latest DAS delivery: the highest v<YYYYMMDD> in the file names.
  das_files <- list.files(das_dir, pattern = "DAS_Grain_Intel_v\\d{8}_[A-Z]+\\.gpkg$", full.names = TRUE, recursive = TRUE)
  versions <- sub(".*_v(\\d{8})_.*", "\\1", das_files)
  das_version <- max(versions)
  das_files <- das_files[versions == das_version]

  # Hand-drawn paddocks, for clipping.
  hand_drawn <- sf::read_sf(hand_drawn_path) |>
    sf::st_make_valid() |>
    sf::st_transform(3577)

  candidates <- lapply(das_states, function(st) {
    message(st, ": reading DAS and ePaddock polygons")
    das <- sf::read_sf(das_files[grepl(paste0("_", st, "\\.gpkg$"), das_files)], wkt_filter = zone_wkt) |>
      sf::st_make_valid() |>
      sf::st_transform(3577)

    # Rule 1: a point on the polygon's surface inside the zone.
    in_zone <- lengths(sf::st_intersects(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(das))), zone_sf)) > 0
    das <- das[in_zone, ]

    # Rule 2: winter seasons cropped (any crop other than pasture or fallow).
    crops <- as.matrix(sf::st_drop_geometry(das)[grep("^crop_winter_", names(das))])
    das$years_cropped <- rowSums(!is.na(crops) & !(crops %in% c("PASTURE", "FALLOW")))
    das <- das[das$years_cropped >= min_years_cropped, ]
    das <- dplyr::transmute(das, das_id = id, das_state = st, years_cropped)
    das$das_ha <- as.numeric(sf::st_area(das)) / 1e4

    # Rule 3: ePaddock cover, from ePaddock rasterised on a grid with each DAS polygon's cells
    # labelled by its row, so the mean per polygon is one zonal pass.
    epaddocks <- sf::read_sf(file.path(epaddocks_dir, paste0("ePaddocks_v3_", st, ".shp")), wkt_filter = zone_wkt) |>
      sf::st_make_valid() |>
      sf::st_transform(3577)
    template <- terra::rast(terra::ext(terra::vect(das)), resolution = cell_m, crs = "EPSG:3577")
    cover <- terra::rasterize(terra::vect(epaddocks), template, field = 1, background = 0)
    das_zones <- terra::rasterize(terra::vect(dplyr::mutate(das, row = dplyr::row_number())), template, field = "row")
    zone_cover <- terra::zonal(cover, das_zones, fun = "mean", na.rm = TRUE)
    das$epaddock_cover <- zone_cover[[2]][match(seq_len(nrow(das)), zone_cover[[1]])]
    # Polygons too small to own a cell centre take the cover at a point on their surface.
    missing <- is.na(das$epaddock_cover)
    if (any(missing)) {
      das$epaddock_cover[missing] <- terra::extract(cover, terra::vect(suppressWarnings(sf::st_point_on_surface(das[missing, ]))), ID = FALSE)[[1]]
    }
    das <- das[das$epaddock_cover < max_epaddock_cover, ]

    # Rule 4: clip away any overlapping ePaddock or hand-drawn paddock.
    message(st, ": clipping ", nrow(das), " candidates")
    others <- c(sf::st_geometry(epaddocks), sf::st_geometry(hand_drawn))
    hits <- sf::st_intersects(das, others)
    clipped <- lapply(seq_len(nrow(das)), function(i) {
      if (length(hits[[i]]) == 0) return(sf::st_geometry(das)[i])
      suppressWarnings(sf::st_difference(sf::st_geometry(das)[i], sf::st_union(others[hits[[i]]])))
    })
    sf::st_geometry(das) <- do.call(c, clipped)
    das$kept_ha <- as.numeric(sf::st_area(das)) / 1e4
    das[das$kept_ha >= min_kept_share * das$das_ha, ]
  })
  candidates <- dplyr::bind_rows(candidates)

  # Border duplicates: a later candidate mostly (over half) inside an earlier one is dropped.
  overlaps <- sf::st_intersects(candidates)
  drop <- logical(nrow(candidates))
  for (i in seq_len(nrow(candidates))) {
    earlier <- setdiff(overlaps[[i]][overlaps[[i]] < i], which(drop))
    if (length(earlier) == 0) next
    shared <- as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(sf::st_geometry(candidates)[i], sf::st_union(sf::st_geometry(candidates)[earlier]))))) / 1e4
    if (length(shared) > 0 && sum(shared) > 0.5 * candidates$kept_ha[i]) drop[i] <- TRUE
  }
  candidates <- candidates[!drop, ]

  # Frozen ids, provenance, rounded areas, WGS84 like the hand-drawn file.
  out <- candidates |>
    dplyr::mutate(paddock_id = first_id + dplyr::row_number() - 1,
                  das_version = das_version,
                  epaddock_cover = round(epaddock_cover, 3),
                  das_ha = round(das_ha, 1),
                  kept_ha = round(kept_ha, 1)) |>
    dplyr::select(paddock_id, das_id, das_state, das_version, years_cropped, epaddock_cover, das_ha, kept_ha) |>
    sf::st_transform(4326)
  sf::st_write(out, out_path, quiet = TRUE)
  message("Wrote ", nrow(out), " gap-fill paddocks (", round(sum(out$kept_ha)), " ha; ", sum(drop), " border duplicates dropped) to ", out_path)
  invisible(out)
}
