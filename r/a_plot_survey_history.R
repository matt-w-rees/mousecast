# Map panel for plot_survey_history(): trapped paddocks as triangles coloured by study.
# `current` = paddocks to highlight; `earlier` = paddocks trapped in earlier GIF frames, drawn as grey context.
history_map_panel <- function(current, earlier, aus, grain_area, xlim, ylim,
                              study_colours, base_theme, title = NULL) {
  p <- ggplot() +
    geom_sf(data = aus, fill = "grey94", colour = "grey60", linewidth = 0.3) +
    # Grain-growing area outline, faint so it sits behind the surveys.
    geom_sf(data = grain_area, fill = NA, colour = scales::alpha("grey25", 0.3), linewidth = 0.5)
  # Earlier paddocks as grey triangles, so the GIF builds up the coverage.
  if (!is.null(earlier) && nrow(earlier) > 0) {
    p <- p + geom_point(data = earlier, aes(longitude_paddock, latitude_paddock), colour = "grey55", shape = 17, size = 2)
  }
  p +
    # Live-trap triangles, as in plot_survey_coverage().
    geom_point(data = current, aes(longitude_paddock, latitude_paddock, colour = study),
               shape = 17, size = 3.5, alpha = 0.9) +
    # No colour legend: the trap-success panel's row labels are coloured by study.
    scale_colour_manual(values = study_colours, drop = FALSE, guide = "none") +
    coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(title = title, x = NULL, y = NULL) +
    base_theme +
    theme(axis.text = element_blank(), panel.grid = element_blank(),
          plot.title = element_text(face = "bold", size = 16))
}


# Trap-success panel for plot_survey_history(): one row per study, a line of each year's peak seasonal trap success.
# `show_to` hides later years (GIF frames); `highlight` shades the current year.
history_trap_success_panel <- function(yearly_index, years, study_colours, base_theme,
                                       show_to = max(years), highlight = NULL) {
  d <- yearly_index |>
    # NA rows for years a study skipped (e.g. Walpeup 1991), so its line breaks rather than bridging the gap.
    dplyr::group_by(study) |>
    tidyr::complete(year = tidyr::full_seq(year, 1)) |>
    dplyr::ungroup() |>
    dplyr::filter(year <= show_to)
  # Study names written inside each row in its colour, acting as the colour legend for both panels.
  row_labels <- data.frame(study = factor(names(study_colours), levels = names(study_colours)))
  p <- ggplot(d, aes(year, peak_trap_success, colour = study)) +
    geom_line(linewidth = 0.9, na.rm = TRUE) +
    geom_point(size = 1.4, na.rm = TRUE) +
    geom_text(data = row_labels, aes(x = min(years) - 0.5, y = 138, label = study),
              hjust = 0, vjust = 1, fontface = "bold", size = 4.2, inherit.aes = FALSE,
              colour = unname(study_colours)) +
    # One row per study, all on the same 0-100% scale so they compare directly.
    facet_wrap(~ study, ncol = 1, drop = FALSE) +
    scale_colour_manual(values = study_colours, drop = FALSE, guide = "none") +
    # Fixed axes so the plot doesn't rescale between GIF frames.
    scale_x_continuous(limits = range(years) + c(-1, 1), breaks = seq(1980, 2010, by = 5), expand = c(0, 0)) +
    # Headroom above 100% holds the study label clear of the line.
    scale_y_continuous(limits = c(0, 140), breaks = c(0, 50, 100), expand = c(0, 0)) +
    labs(x = NULL, y = "Peak seasonal trap success (%)") +
    base_theme +
    theme(panel.grid.minor = element_blank(),
          strip.text = element_blank(),
          panel.spacing.y = unit(0.4, "lines"))
  # Shade the current year.
  if (!is.null(highlight)) {
    p <- p + annotate("rect", xmin = highlight - 0.5, xmax = highlight + 0.5,
                      ymin = -Inf, ymax = Inf, fill = "grey50", alpha = 0.15)
  }
  p
}


# Figures of the historical live-trap data collated from long-term studies before CSIRO monitoring began (pre-2012).
#
# Two panels: a map of every trapped paddock coloured by study, and one row per study showing an
# abundance index through time. The map uses the same extent as plot_survey_coverage()'s modern
# (2012+) map, so the two read as a pair.
#
# Abundance index: trap success (mice caught per 100 functional trap-nights), per trapping session,
# capped at 100% (some long-term studies' traps held several mice, so raw values reached ~160%);
# averaged over sessions within each study x season; then the year's peak season. An annual mean
# would average seasonal highs and lows and flatten the plague years. Years run December to November
# (year_adj): December surveys count towards the following year.
#
# Pre-2012 data are all live-trapping, so only trap records are used. Studies are labelled from
# study_labels by project name; a project not listed there is shown under its raw name, in grey.
#
# Writes a static PNG (all years) and a GIF stepping through the years. Frames are drawn in a
# temporary folder; only the PNG and GIF are kept.
#
# Arguments:
#   surveys           surveys_all (one row per survey record, all data types)
#   aus               Australian state boundaries (sf)
#   grain_area        grain-growing area outline, from build_grain_area_outline()
#   end_year          last (December-November) year shown
#   extent_from_year  the map extent covers structured surveys from this year on (matching plot_survey_coverage())
#   output_dir        folder the PNG and GIF are written to
#
# Returns the paths of the files written (for tar_file tracking).
plot_survey_history <- function(surveys, aus, grain_area, end_year = 2011, extent_from_year = 2012,
                                output_dir = "derived_data/data_vis/survey_coverage") {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  # Readable study labels and colour-blind-safe (Okabe-Ito) colours, in order of when each study started.
  study_labels  <- c(roseworthy_longterm  = "Roseworthy (SA)",
                     walpeup_longterm     = "Walpeup (VIC)",
                     coleambally_longterm = "Coleambally (NSW)",
                     qld_longterm         = "Darling Downs (QLD)")
  study_colours <- c("#D55E00", "#E69F00", "#CC79A7", "#009E73")

  # Map extent: structured surveys (no MouseAlert) from extent_from_year on, as in plot_survey_coverage().
  modern <- dplyr::filter(surveys, data_type %in% c("traps", "rapid"), year_adj >= extent_from_year)
  xlim   <- range(modern$longitude_paddock) + c(-1.5, 1.5)
  ylim   <- range(modern$latitude_paddock) + c(-1, 1)

  # Historical live-trap records up to end_year.
  surveys <- dplyr::filter(surveys, data_type == "traps", year_adj <= end_year)

  # Any project missing from study_labels keeps its raw name and is coloured grey, after the listed studies.
  extra_projects <- setdiff(sort(unique(surveys$project)), names(study_labels))
  study_labels   <- c(study_labels, stats::setNames(extra_projects, extra_projects))
  study_colours  <- stats::setNames(c(study_colours, rep("grey40", length(extra_projects))), study_labels)
  # Keep only studies that actually have records.
  present        <- study_labels[names(study_labels) %in% surveys$project]
  study_colours  <- study_colours[present]

  surveys <- dplyr::mutate(surveys,
                           study = factor(study_labels[project], levels = present),
                           year  = as.integer(year_adj))

  # One row per paddock x study x year (trap rows are per night, so collapse them).
  paddock_years <- dplyr::distinct(surveys, paddock_id, study, year, longitude_paddock, latitude_paddock)

  # One row per paddock x study across all years, for the static map.
  paddocks_all <- dplyr::distinct(paddock_years, paddock_id, study, longitude_paddock, latitude_paddock)

  # Trap success per trapping session (nightly rows summed over the session), capped at 100%.
  session_success <- surveys |>
    dplyr::group_by(study, paddock_id, session_start_date, year, season) |>
    dplyr::summarise(trap_success = 100 * sum(number_mice_caught, na.rm = TRUE) / sum(number_functional_traps, na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::filter(is.finite(trap_success)) |>
    dplyr::mutate(trap_success = pmin(trap_success, 100))

  # Mean across sessions in each study x season, then the year's peak season.
  yearly_index <- session_success |>
    dplyr::group_by(study, year, season) |>
    dplyr::summarise(trap_success = mean(trap_success), .groups = "drop") |>
    dplyr::group_by(study, year) |>
    dplyr::summarise(peak_trap_success = max(trap_success), .groups = "drop")

  years <- min(surveys$year):end_year

  # Basemap in lon/lat.
  aus <- sf::st_transform(aus, 4326)

  # Shared theme for both panels.
  base_theme <- theme_minimal(base_size = 12) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          legend.position = "bottom",
          legend.text = element_text(size = 13),
          legend.title = element_text(size = 13))

  # Static figure: all historical paddocks, plus the trap-success rows.
  static <- (history_map_panel(paddocks_all, NULL, aus, grain_area, xlim, ylim, study_colours, base_theme) +
               history_trap_success_panel(yearly_index, years, study_colours, base_theme)) +
    plot_layout(widths = c(1.8, 1), guides = "collect") &
    theme(legend.position = "bottom")
  png_file <- file.path(output_dir, paste0("survey_history_", min(years), "_", end_year, ".png"))
  ggsave(png_file, static, width = 14, height = 5.4, dpi = 200)

  # GIF frames, one per year, in a temporary folder.
  frame_dir <- file.path(tempdir(), "survey_history_frames")
  unlink(frame_dir, recursive = TRUE)
  dir.create(frame_dir)
  frames <- character(0)
  for (i in seq_along(years)) {
    y <- years[i]
    # This year's paddocks, and every paddock trapped in an earlier year.
    current <- dplyr::filter(paddock_years, year == y)
    earlier <- paddock_years |>
      dplyr::filter(year < y) |>
      dplyr::distinct(paddock_id, longitude_paddock, latitude_paddock)
    frame <- (history_map_panel(current, earlier, aus, grain_area, xlim, ylim, study_colours, base_theme, title = y) +
                history_trap_success_panel(yearly_index, years, study_colours, base_theme, show_to = y, highlight = y)) +
      plot_layout(widths = c(1.8, 1), guides = "collect") &
      theme(legend.position = "bottom")
    frames[i] <- file.path(frame_dir, sprintf("frame_%02d.png", i))
    ggsave(frames[i], frame, width = 14, height = 5.4, dpi = 100)
  }

  # Stitch the frames: 0.6 s per year, with a 3 s pause on the final year.
  gif_file <- stitch_gif(frames, file.path(output_dir, paste0("survey_history_", min(years), "_", end_year, ".gif")),
                         delay = 60, final_delay = 300)

  c(png_file, gif_file)
}
