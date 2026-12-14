# Stitch PNG frames into a looping GIF with the ImageMagick command-line tool ("magick").
#
# ImageMagick is a system tool, not an R package (the magick/gifski R packages aren't installed),
# so this checks it's on the PATH first. Without it the GIF is skipped with a warning rather than
# failing the pipeline, since the GIFs are presentation extras.
#
# Arguments:
#   frames       paths of the PNG frames, in display order
#   out_file     path of the GIF to write
#   delay        display time of each frame, in hundredths of a second
#   final_delay  display time of the last frame, so the animation pauses before looping
#
# Returns out_file if the GIF was written, otherwise character(0).
stitch_gif <- function(frames, out_file, delay = 100, final_delay = 300) {
  # Skip (with a warning) when ImageMagick isn't installed.
  if (!nzchar(Sys.which("magick"))) {
    warning("ImageMagick ('magick') not found on the PATH -- skipping ", out_file)
    return(character(0))
  }
  # Remove any old GIF first, so a failed run can't leave a stale file looking current.
  if (file.exists(out_file)) file.remove(out_file)
  system2("magick", c("-delay", delay, "-loop", "0", utils::head(frames, -1),
                      "-delay", final_delay, utils::tail(frames, 1),
                      # Store only the pixels that change between frames, to keep the file small.
                      "-layers", "Optimize", out_file))
  if (file.exists(out_file)) out_file else character(0)
}
