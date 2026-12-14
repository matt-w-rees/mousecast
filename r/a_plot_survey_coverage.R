# Map panel for plot_survey_coverage(): surveyed paddocks coloured and shaped by method.
# `current` = paddocks to highlight; `earlier` = paddocks surveyed in earlier GIF frames, drawn as grey context.
coverage_map_panel <- function(current, earlier, aus, grain_area, xlim, ylim,
                               method_colours, method_shapes, base_theme, title = NULL) {
  p <- ggplot() +
    geom_sf(data = aus, fill = "grey94", colour = "grey60", linewidth = 0.3) +
    # Grain-growing area outline, faint so it sits behind the surveys, with its own legend entry.
    geom_sf(data = sf::st_sf(geometry = grain_area, area = "Grain-growing area"), aes(linetype = area),
            fill = NA, colour = scales::alpha("grey25", 0.3), linewidth = 0.5) +
    scale_linetype_manual(values = c("Grain-growing area" = "solid"), name = NULL)
  # Earlier paddocks as small grey dots, so the GIF builds up the coverage.
  if (!is.null(earlier) && nrow(earlier) > 0) {
    p <- p + geom_point(data = earlier, aes(longitude_paddock, latitude_paddock), colour = "grey70", size = 0.8)
  }
  p +
    # Rapid first, then live-trap on top, so trap sites stay visible where both were used.
    geom_point(data = dplyr::arrange(current, dplyr::desc(method)),
               aes(longitude_paddock, latitude_paddock, colour = method, shape = method),
               size = 1.9, alpha = 0.85) +
    scale_colour_manual(values = method_colours, drop = FALSE) +
    scale_shape_manual(values = method_shapes, drop = FALSE) +
    # Larger symbols in the legend than on the map (set once: colour and shape merge into one legend).
    guides(colour = guide_legend(override.aes = list(size = 5))) +
    coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(title = title, x = NULL, y = NULL) +
    base_theme +
    theme(axis.text = element_blank(), panel.grid = element_blank(),
          plot.title = element_text(face = "bold", size = 16))
}


# Bar panel for plot_survey_coverage(): paddocks surveyed per year by method.
# `show_to` hides later years (GIF frames); `highlight` shades the current year.
coverage_bar_panel <- function(yearly_counts, years, method_colours, base_theme,
                               show_to = max(years), highlight = NULL) {
  d <- dplyr::filter(yearly_counts, year <= show_to)
  p <- ggplot(d, aes(factor(year, levels = years), n_paddocks, fill = method)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    # No separate legend: the map's legend uses the same colours.
    scale_fill_manual(values = method_colours, drop = FALSE, guide = "none") +
    # Fixed axes so bars don't rescale between GIF frames.
    scale_x_discrete(drop = FALSE) +
    scale_y_continuous(limits = c(0, max(yearly_counts$n_paddocks) * 1.05), expand = c(0, 0)) +
    labs(x = NULL, y = "Paddocks surveyed") +
    base_theme +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          axis.text.x = element_text(angle = 90, vjust = 0.5))
  # Shade the current year.
  if (!is.null(highlight)) {
    p <- p + annotate("rect", xmin = match(highlight, years) - 0.5, xmax = match(highlight, years) + 0.5,
                      ymin = -Inf, ymax = Inf, fill = "grey50", alpha = 0.12)
  }
  p
}


# Figures of the spatial breadth of modern structured monitoring (CSIRO monitoring and ecology, GRDC; 2012 onwards).
#
# Two panels: a map of every surveyed paddock (live-trap = orange triangles, rapid assessment = blue
# circles; burrow counts and chew cards aren't distinguished), and a bar chart of the number of
# paddocks surveyed each year by method. Paddocks are counted (and mapped at their ePaddock centroid)
# rather than survey visits, so the bars show spatial breadth, not effort. Years run December to
# November (year_adj): December surveys count towards the following year. The final year is usually
# partial; the figure doesn't label it, so mention it when presenting.
#
# Writes a static PNG (all years) and a GIF stepping through the years: each frame shows that year's
# paddocks in colour over earlier years' paddocks in grey, with the bars filling in. Frames are drawn
# in a temporary folder; only the PNG and GIF are kept. The historical counterpart (pre-2012 long-term
# studies) is plot_survey_history(), which uses the same map extent so the two read as a pair.
#
# Arguments:
#   surveys     surveys_all (one row per survey record, all data types)
#   aus         Australian state boundaries (sf)
#   grain_area  grain-growing area outline, from build_grain_area_outline()
#   start_year  first (December-November) year shown
#   output_dir  folder the PNG and GIF are written to
#
# Returns the paths of the files written (for tar_file tracking).
plot_survey_coverage <- function(surveys, aus, grain_area, start_year = 2012,
                                 output_dir = "derived_data/data_vis/survey_coverage") {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  # Structured surveys only (no MouseAlert), from start_year onwards.
  surveys <- surveys |>
    dplyr::filter(data_type %in% c("traps", "rapid"), year_adj >= start_year) |>
    dplyr::mutate(
      # Readable method labels, with live-trap listed first.
      method = factor(ifelse(data_type == "traps", "Live-trap", "Rapid assessment"),
                      levels = c("Live-trap", "Rapid assessment")),
      year   = as.integer(year_adj)
    )

  # One row per paddock x method x year (trap rows are per night, so collapse them).
  paddock_years <- dplyr::distinct(surveys, paddock_id, method, year, longitude_paddock, latitude_paddock)

  # One row per paddock x method across all years, for the static map.
  paddocks_all <- dplyr::distinct(paddock_years, paddock_id, method, longitude_paddock, latitude_paddock)

  # Paddocks surveyed per year by method, for the bar chart.
  yearly_counts <- paddock_years |>
    dplyr::count(year, method, name = "n_paddocks") |>
    # Zero rows for years without one method (e.g. no live-trapping in 2012), so dodged bars keep a constant width.
    tidyr::complete(year, method, fill = list(n_paddocks = 0))

  years <- start_year:max(surveys$year)

  # Basemap in lon/lat, and a map extent padded around the surveyed paddocks.
  aus  <- sf::st_transform(aus, 4326)
  xlim <- range(paddocks_all$longitude_paddock) + c(-1.5, 1.5)
  ylim <- range(paddocks_all$latitude_paddock) + c(-1, 1)

  # Colour and shape distinguish the methods.
  method_colours <- c("Live-trap" = "#D1661F", "Rapid assessment" = "#2A6FA8")
  method_shapes  <- c("Live-trap" = 17, "Rapid assessment" = 16)

  # Shared theme for both panels, with large legend text so the survey types read clearly.
  base_theme <- theme_minimal(base_size = 12) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          legend.position = "bottom",
          legend.title = element_blank(),
          legend.text = element_text(size = 16),
          legend.key.size = unit(1, "cm"))

  # Static figure: all paddocks, plus the yearly counts.
  static <- (coverage_map_panel(paddocks_all, NULL, aus, grain_area, xlim, ylim, method_colours, method_shapes, base_theme) +
               coverage_bar_panel(yearly_counts, years, method_colours, base_theme)) +
    plot_layout(widths = c(2, 1), guides = "collect") &
    theme(legend.position = "bottom", legend.text = element_text(size = 16))
  png_file <- file.path(output_dir, paste0("survey_coverage_", start_year, "_onwards.png"))
  ggsave(png_file, static, width = 13, height = 5.2, dpi = 200)

  # GIF frames, one per year, in a temporary folder.
  frame_dir <- file.path(tempdir(), "survey_coverage_frames")
  unlink(frame_dir, recursive = TRUE)
  dir.create(frame_dir)
  frames <- character(0)
  for (i in seq_along(years)) {
    y <- years[i]
    # This year's paddocks, and every paddock surveyed in an earlier year.
    current <- dplyr::filter(paddock_years, year == y)
    earlier <- paddock_years |>
      dplyr::filter(year < y) |>
      dplyr::distinct(paddock_id, longitude_paddock, latitude_paddock)
    frame <- (coverage_map_panel(current, earlier, aus, grain_area, xlim, ylim, method_colours, method_shapes, base_theme, title = y) +
                coverage_bar_panel(yearly_counts, years, method_colours, base_theme, show_to = y, highlight = y)) +
      plot_layout(widths = c(2, 1), guides = "collect") &
      theme(legend.position = "bottom", legend.text = element_text(size = 16))
    frames[i] <- file.path(frame_dir, sprintf("frame_%02d.png", i))
    ggsave(frames[i], frame, width = 13, height = 5.2, dpi = 100)
  }

  # Stitch the frames: 1.2 s per year, with a 3 s pause on the final year.
  gif_file <- stitch_gif(frames, file.path(output_dir, paste0("survey_coverage_", start_year, "_onwards.gif")),
                         delay = 120, final_delay = 300)

  c(png_file, gif_file)
}
