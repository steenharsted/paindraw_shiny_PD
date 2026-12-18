# Validation of stroke data sent by the browser.
# Checks the stroke rules of PainDraw schema 1.0 ($defs/stroke), plus limits
# and a bounds check of our own. The browser is untrusted: validate everything.

# Allowed values of the optional stroke key pointer_type: the physical input
# device of the stroke (Pointer Events pointerType), not the drawing tool
pd_pointer_types <- c("mouse", "touch", "pen", "unknown")

pd_abort <- function(...) {
  stop(structure(
    class = c("pd_validation_error", "error", "condition"),
    list(message = paste0(...), call = NULL)
  ))
}

pd_is_count <- function(x) {
  is.numeric(x) &&
    length(x) == 1 &&
    is.finite(x) &&
    x >= 0 &&
    x == floor(x) &&
    x <= .Machine$integer.max
}

pd_is_int <- function(x) {
  is.numeric(x) &&
    length(x) == 1 &&
    is.finite(x) &&
    x == floor(x) &&
    abs(x) <= .Machine$integer.max
}

pd_is_number <- function(x) {
  is.numeric(x) && length(x) == 1 && is.finite(x)
}

pd_is_positive_number <- function(x) {
  pd_is_number(x) && x > 0
}

pd_is_alpha <- function(x) {
  pd_is_number(x) && x >= 0 && x <= 1
}

pd_is_string <- function(x) {
  is.character(x) && length(x) == 1 && !is.na(x)
}

#' Parse the strokes JSON string from the browser
pd_parse_strokes <- function(
  json,
  max_chars = pd_config$max_strokes_json_chars
) {
  if (!pd_is_string(json)) {
    pd_abort("Stroke data is not a string.")
  }
  if (nchar(json, type = "bytes") > max_chars) {
    pd_abort("Stroke data is too large.")
  }
  tryCatch(
    jsonlite::fromJSON(json, simplifyVector = FALSE),
    error = function(e) pd_abort("Stroke data is not valid JSON.")
  )
}

#' Validate strokes
#'
#' @param strokes List of strokes as parsed by `pd_parse_strokes()`.
#' @param w,h Canvas size; points must lie inside the canvas.
#' @return A cleaned list of strokes with keys in schema order and proper
#'   types (`spray_density`/`spray_radius` are `NULL` for the pen).
#'   Signals a `pd_validation_error` on invalid input.
pd_validate_strokes <- function(
  strokes,
  w,
  h,
  max_strokes = pd_config$max_strokes,
  max_points = pd_config$max_points
) {
  if (!is.list(strokes) || (length(strokes) > 0 && !is.null(names(strokes)))) {
    pd_abort("Strokes must be an array.")
  }
  if (length(strokes) > max_strokes) {
    pd_abort("Too many strokes.")
  }

  total_points <- 0
  out <- vector("list", length(strokes))
  for (i in seq_along(strokes)) {
    d <- strokes[[i]]
    bad <- function(what) {
      pd_abort("stroke ", i, ": invalid or missing '", what, "'.")
    }
    if (!is.list(d) || is.null(names(d))) {
      pd_abort("stroke ", i, ": not an object.")
    }

    if (!pd_is_count(d[["stroke_id"]]) || d[["stroke_id"]] < 1) {
      bad("stroke_id")
    }
    if (
      !pd_is_string(d[["draw_input_type"]]) ||
        !d[["draw_input_type"]] %in% c("mouse", "touch")
    ) {
      bad("draw_input_type")
    }
    # Optional; absent (or null) in older files and other writers
    pointer <- d[["pointer_type"]]
    if (!is.null(pointer)) {
      if (!pd_is_string(pointer) || !pointer %in% pd_pointer_types) {
        bad("pointer_type")
      }
      # Must agree with draw_input_type: a mouse is "mouse", a finger or
      # stylus "touch"; "unknown" may go with either
      if (
        (pointer == "mouse" && d[["draw_input_type"]] != "mouse") ||
          (pointer %in% c("touch", "pen") && d[["draw_input_type"]] != "touch")
      ) {
        bad("pointer_type")
      }
    }
    if (!pd_is_string(d[["tool"]]) || !d[["tool"]] %in% c("spray", "pen")) {
      bad("tool")
    }
    if (
      !pd_is_string(d[["color"]]) || !grepl("^#[A-Fa-f0-9]{6}$", d[["color"]])
    ) {
      bad("color")
    }
    if (!pd_is_count(d[["line_width"]])) {
      bad("line_width")
    }

    spray <- d[["tool"]] == "spray"
    if (spray) {
      if (!pd_is_count(d[["spray_density"]])) {
        bad("spray_density")
      }
      if (!pd_is_count(d[["spray_radius"]])) bad("spray_radius")
    }
    if (!pd_is_alpha(d[["alpha"]])) {
      bad("alpha")
    }
    if (!pd_is_positive_number(d[["scale_factor"]])) {
      bad("scale_factor")
    }
    if (!pd_is_positive_number(d[["device_pixel_ratio"]])) {
      bad("device_pixel_ratio")
    }

    p <- d[["points"]]
    if (!is.list(p) || length(p) == 0) {
      bad("points")
    }
    total_points <- total_points + length(p)
    if (total_points > max_points) {
      pd_abort("Too many points.")
    }
    p <- lapply(p, function(pair) {
      xy <- if (is.list(pair)) pair else as.list(pair)
      if (length(xy) != 2 || !pd_is_int(xy[[1]]) || !pd_is_int(xy[[2]])) {
        bad("points")
      }
      xy <- as.integer(c(xy[[1]], xy[[2]]))
      # Schema 1.0: 0 <= x <= width, 0 <= y <= height (upper bound inclusive;
      # JSON Schema can't express it, so the writer checks it)
      if (xy[1] < 0 || xy[2] < 0 || xy[1] > w || xy[2] > h) {
        pd_abort("stroke ", i, ": point outside the canvas.")
      }
      xy
    })

    stroke <- list(
      stroke_id = as.integer(d[["stroke_id"]]),
      draw_input_type = d[["draw_input_type"]],
      pointer_type = pointer, # dropped below when absent
      tool = d[["tool"]],
      color = d[["color"]],
      line_width = as.integer(d[["line_width"]]),
      spray_density = if (spray) as.integer(d[["spray_density"]]) else NULL,
      spray_radius = if (spray) as.integer(d[["spray_radius"]]) else NULL,
      alpha = as.numeric(d[["alpha"]]),
      scale_factor = as.numeric(d[["scale_factor"]]),
      device_pixel_ratio = as.numeric(d[["device_pixel_ratio"]]),
      points = p
    )
    # Keep an absent pointer_type absent (not null): older files are
    # passed on unchanged
    if (is.null(pointer)) {
      stroke$pointer_type <- NULL
    }
    out[[i]] <- stroke
  }
  out
}

#' Turn the raw canvas state from the browser into validated data
#'
#' @param raw `input$canvas_state` or `input$canvas_request`: list with
#'   `token`, `strokes` (JSON string) and, for requests, `png` (data URL).
#' @param token The token the server expects. A state with another token
#'   belongs to an earlier background/drawing and is ignored.
#' @param background Entry from `pd_backgrounds()`.
#' @param need_png Must `raw` contain the PNG data URL `png` (template and
#'   drawing)?
#' @param need_transparent Must `raw` contain `png_transparent` (drawing
#'   only, transparent background)?
#' @return list(n, strokes, strokes_json, png, png_transparent, error)
pd_canvas_state <- function(
  raw,
  token,
  background,
  need_png = FALSE,
  need_transparent = FALSE
) {
  state <- function(
    n = 0L,
    strokes = list(),
    strokes_json = NULL,
    png = NULL,
    png_transparent = NULL,
    error = NULL
  ) {
    list(
      n = n,
      strokes = strokes,
      strokes_json = strokes_json,
      png = png,
      png_transparent = png_transparent,
      error = error
    )
  }
  if (!is.list(raw)) {
    return(state())
  }
  raw_token <- suppressWarnings(as.integer(raw[["token"]]))
  if (length(raw_token) != 1 || !identical(raw_token, as.integer(token))) {
    return(state())
  }

  res <- tryCatch(
    pd_validate_strokes(
      pd_parse_strokes(raw[["strokes"]]),
      background$w,
      background$h
    ),
    pd_validation_error = function(e) e
  )
  if (inherits(res, "error")) {
    return(state(error = conditionMessage(res)))
  }
  if (length(res) == 0) {
    return(state())
  }

  is_png_url <- function(png) {
    pd_is_string(png) &&
      nchar(png, type = "bytes") <= pd_config$max_png_chars &&
      startsWith(png, "data:image/png;base64,")
  }
  png <- NULL
  if (need_png) {
    png <- raw[["png"]]
    if (!is_png_url(png)) {
      return(state(error = "the image data is missing or invalid."))
    }
  }
  png_transparent <- NULL
  if (need_transparent) {
    png_transparent <- raw[["png_transparent"]]
    if (!is_png_url(png_transparent)) {
      return(state(error = "the image data is missing or invalid."))
    }
  }
  state(
    n = length(res),
    strokes = res,
    strokes_json = raw[["strokes"]],
    png = png,
    png_transparent = png_transparent
  )
}

