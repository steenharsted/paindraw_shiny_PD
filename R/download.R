# Building the downloadable files

pd_download_kinds <- c("json", "png", "png_transparent", "zip")

#' Why the current drawing can't be downloaded (or NULL if it can)
#'
#' @param state From `pd_canvas_state()`.
#' @param id_check From `pd_check_id()`.
pd_download_problem <- function(state, id_check) {
  if (!is.null(state$error)) {
    return(pd_tr("invalid_drawing", state$error))
  }
  if (state$n == 0) {
    return(pd_tr("no_strokes"))
  }
  if (!id_check$ok) {
    return(id_check$message)
  }
  NULL
}

#' Build one download
#'
#' @param kind "json", "png" (template + drawing), "png_transparent"
#'   (drawing only, transparent background) or "zip" (all three).
#' @param id Checked drawing ID.
#' @param background Entry from `pd_backgrounds()`.
#' @param state From `pd_canvas_state()`; must include `png` for "png"/"zip"
#'   and `png_transparent` for "png_transparent"/"zip".
#' @param version App version.
#' @param assessment Optional assessment metadata, see `pd_build_payload()`.
#' @return list(filename, bytes)
pd_make_download <- function(
  kind,
  id,
  background,
  state,
  version,
  time = Sys.time(),
  assessment = NULL
) {
  kind <- match.arg(kind, pd_download_kinds)
  stem <- pd_file_stem(id)

  json <- function() {
    payload <- pd_build_payload(
      id,
      background,
      state$strokes,
      version,
      time,
      assessment
    )
    charToRaw(enc2utf8(pd_payload_json(payload)))
  }
  png <- function() {
    pd_png_from_data_url(
      state[["png"]],
      background$w,
      background$h,
      pd_png_text(version, id)
    )
  }

  png_transparent <- function() {
    pd_png_from_data_url(
      state[["png_transparent"]],
      background$w,
      background$h,
      pd_png_text(version, id)
    )
  }

  bytes <- switch(
    kind,
    json = json(),
    png = png(),
    png_transparent = png_transparent(),
    zip = {
    dir <- tempfile("pd_zip_")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    files <- paste0(stem, c(".json", ".png", "_transparent.png"))
    writeBin(json(), file.path(dir, files[1]))
    writeBin(png(), file.path(dir, files[2]))
    writeBin(png_transparent(), file.path(dir, files[3]))
    zipfile <- file.path(dir, "out.zip")
    zip::zip(zipfile, files = files, root = dir)
    readBin(zipfile, "raw", file.size(zipfile))
  })
  filename <- switch(
    kind,
    png_transparent = paste0(stem, "_transparent.png"),
    paste0(stem, ".", kind)
  )
  list(filename = filename, bytes = bytes)
}
