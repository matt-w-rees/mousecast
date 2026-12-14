# Download AWRA-L v7 (Australian Water Resources Assessment Landscape model,
# BOM/CSIRO) monthly variables from NCI's public THREDDS server -- no login
# needed, unlike AppEEARS/GPP (r/b_download_gpp.R). Adapted from
# tmp_workflow_part_2/r/cov_download_awra_files.R (an earlier, un-integrated
# draft of this pipeline's covariate section) -- see that file's own header
# comment for the full table of available AWRA variables/units; this pipeline
# currently only requests "sm_pct" (rootzone soil moisture, 0-1m depth, %
# full), the pipeline's soil moisture covariate.
#
# Unlike SILO (r/b_download_silo_monthly_data.R, r/b_download_silo_daily_data.R),
# AWRA serves each variable as a SINGLE file covering its entire history
# (confirmed live: sm_pct.nc is ~1.3 GB, not split by year), and that one
# file is itself updated periodically as new months are appended (confirmed
# live: last-modified was the day before this was written) -- so "already
# downloaded" can't just mean "the file exists locally" the way it can for
# SILO's immutable past-year files. Instead, a cheap HEAD request compares
# the remote Last-Modified header against the local file's own mtime, and
# only re-downloads the full file if the remote copy is actually newer (or
# the local file doesn't exist yet) -- avoiding re-fetching ~1.3 GB on every
# tar_make() call just to pick up a new month.
#
# The actual transfer shells out to the system curl binary (not base R's
# download.file(), the original implementation here) -- same reasoning, and
# largely the same pattern, as download_pml_data.R's own curl-based rewrite
# (r/b_download_pml_data.R): confirmed live 2026-09 that this ~1.24GB file
# transfers at a genuinely variable rate (0.6-6 MB/s measured across several
# attempts the same evening), so a single non-resumable attempt either wastes
# a long timeout's worth of transfer on a bad night, or isn't long enough at
# all -- one real attempt got to 87% (1131/1302 MB) before download.file()'s
# own timeout cut it off, and another, slower attempt only reached 43%
# (557/1302 MB) in a full 900s. curl's own --continue-at resumes a partial
# transfer from exactly where a previous attempt left off, downloaded to a
# ".part" sibling. The previous local file is never touched until the new one
# has fully downloaded and its size matches the server's Content-Length; only
# then does it replace the old file, in a single rename. So a slow night
# (interrupted transfers happen often on this connection) never leaves the
# pipeline without soil moisture: it keeps using the previous version while
# successive tar_make() calls each resume the ".part" file a bit further. A
# ".part.version" sidecar records which remote version (Last-Modified) the
# partial file belongs to, so if NCI publishes yet another update mid-way, the
# stale partial is discarded instead of resumed into a mix of two files. A
# failed/incomplete variable is reported via warning(), not stop() --
# deliberately non-fatal, matching download_pml_data.R's own per-file loop.
#
# Arguments:
#   variables   AWRA variable short-names to download (validated against
#               awra_urls below)
#   out_dir     folder the downloaded files are written into
#   time_out    seconds curl may spend on a single variable's transfer
#               attempt (default 1800 -- generous given the observed transfer
#               rate above; --continue-at means a timeout here just picks up
#               where it left off on the next tar_make(), so this doesn't
#               need to cover the whole 1.24GB in one go on a slow night)
#
# Returns every usable file path under out_dir (for tar_file() tracking):
# freshly downloaded, already up to date, or the previous version kept while
# a newer one is still downloading. A variable with no complete local copy at
# all isn't included.

download_awra_data <- function(variables = c("sm_pct"),
                                out_dir = "raw_data/predictor_variables/awralv7",
                                time_out = 1800) {

  awra_urls <- list(
    dd       = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/dd.nc",
    e0       = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/e0.nc",
    etot     = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/etot.nc",
    qtot     = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/qtot.nc",
    rain_day = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/rain_day.nc",
    s0       = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/s0.nc",
    s0_pct   = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/s0_pct.nc",
    sd       = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/sd.nc",
    sd_pct   = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/sd_pct.nc",
    sm       = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/sm.nc",
    sm_pct   = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/sm_pct.nc",
    ss       = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/ss.nc",
    ss_pct   = "https://dapds00.nci.org.au/thredds/fileServer/iu04/australian-water-outlook/historical/v1/AWRALv7/processed/values/month/ss_pct.nc"
  )

  invalid_vars <- setdiff(variables, names(awra_urls))
  if (length(invalid_vars) > 0) {
    stop("Invalid AWRA variables: ", paste(invalid_vars, collapse = ", "))
  }

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  downloaded_files <- character()

  for (var in variables) {
    url       <- awra_urls[[var]]
    dest_path <- file.path(out_dir, paste0(var, ".nc"))
    # In-progress download, only swapped in over dest_path once complete and verified.
    tmp_path  <- paste0(dest_path, ".part")
    # Records which remote version (its Last-Modified header) tmp_path is a partial copy of.
    version_path <- paste0(tmp_path, ".version")

    # One cheap HEAD request for the remote file's version and size; NULL if the server can't be reached.
    remote_headers <- tryCatch(httr::headers(httr::HEAD(url)), error = function(e) NULL)
    # Remote version as a timestamp (NA if unknown), compared against the local file's mtime below.
    remote_modified <- if (is.null(remote_headers$`last-modified`)) NA_character_ else remote_headers$`last-modified`
    remote_time <- as.POSIXct(remote_modified, format = "%a, %d %b %Y %H:%M:%S", tz = "GMT")
    # Remote size in bytes (NA if unknown), used to verify a finished download.
    remote_size <- suppressWarnings(as.numeric(remote_headers$`content-length`))

    # Server unreachable but a local copy exists: keep using it rather than attempting a doomed transfer.
    if (is.na(remote_time) && file.exists(dest_path)) {
      warning("AWRA variable '", var, "': couldn't check NCI for a newer version -- keeping the existing ", dest_path, ".")
      downloaded_files <- c(downloaded_files, dest_path)
      next
    }

    # Download only if there's no local copy yet, or the remote copy is newer than it.
    needs_download <- !file.exists(dest_path) || remote_time > file.info(dest_path)$mtime
    if (!needs_download) {
      downloaded_files <- c(downloaded_files, dest_path)
      next
    }

    # A partial download of an OLDER remote version can't be resumed onto the new one (the bytes would mix two files), so start it again.
    part_version <- if (file.exists(version_path)) readLines(version_path, warn = FALSE)[1] else NA_character_
    if (file.exists(tmp_path) && !identical(part_version, remote_modified)) {
      message("AWRA variable '", var, "': discarding a partial download of an older remote version.")
      file.remove(tmp_path)
    }
    # Note which remote version this partial download belongs to, for the check above on the next call.
    writeLines(remote_modified, version_path)

    # Resumable transfer into tmp_path -- dest_path (the previous version, if any) is left untouched throughout.
    result <- system2("curl", c(
      "--fail", "--silent", "--show-error", "--location",
      "--continue-at", "-",
      "--retry", "3", "--retry-delay", "10",
      "--max-time", time_out,
      "-o", shQuote(tmp_path),
      shQuote(url)
    ), stdout = TRUE, stderr = TRUE)

    # Interrupted or timed out: keep the partial download for next time, and keep using the previous version meanwhile.
    status <- attr(result, "status")
    if (!is.null(status) && status != 0) {
      warning(
        "AWRA variable '", var, "' didn't finish downloading this call (curl exit ", status, "): ",
        paste(result, collapse = " "), " -- partial progress kept in ", tmp_path, " to resume on the next tar_make() call",
        if (file.exists(dest_path)) paste0("; the previous ", dest_path, " is still in place and used meanwhile.") else "."
      )
      if (file.exists(dest_path)) downloaded_files <- c(downloaded_files, dest_path)
      next
    }

    # curl reported success but the size doesn't match the server's: discard it rather than swap in a corrupt file.
    if (!is.na(remote_size) && file.size(tmp_path) != remote_size) {
      warning(
        "AWRA variable '", var, "': finished download is ", file.size(tmp_path), " bytes, expected ", remote_size,
        " -- discarded; will download again on the next tar_make() call",
        if (file.exists(dest_path)) paste0("; the previous ", dest_path, " is still in place and used meanwhile.") else "."
      )
      file.remove(tmp_path, version_path)
      if (file.exists(dest_path)) downloaded_files <- c(downloaded_files, dest_path)
      next
    }

    # Complete and verified: replace the previous version in one step (file.rename() overwrites dest_path).
    file.rename(tmp_path, dest_path)
    file.remove(version_path)
    downloaded_files <- c(downloaded_files, dest_path)
  }

  downloaded_files
}
