# Optional stroke key pointer_type: the physical input device (mouse, finger,
# stylus), kept next to the unchanged draw_input_type ("mouse"/"touch").

keys_with_pointer <- append(schema_stroke_keys, "pointer_type", after = 2)

test_that("the schema documents pointer_type as optional", {
  props <- schema$`$defs`$stroke$properties
  expect_setequal(unlist(props$pointer_type$enum), pd_pointer_types)
  expect_false("pointer_type" %in% schema_stroke_keys)
  expect_identical(schema_stroke_keys[2], "draw_input_type")
})

test_that("mouse, touch, stylus and unknown devices survive validation", {
  cases <- list(
    c(pointer = "mouse", input = "mouse"),
    c(pointer = "touch", input = "touch"),
    c(pointer = "pen", input = "touch"), # stylus counts as touch, as before
    c(pointer = "unknown", input = "touch"),
    c(pointer = "unknown", input = "mouse")
  )
  for (cs in cases) {
    out <- pd_validate_strokes(
      list(raw_stroke(
        draw_input_type = cs[["input"]],
        pointer_type = cs[["pointer"]]
      )),
      100,
      200
    )[[1]]
    expect_identical(out$pointer_type, cs[["pointer"]])
    expect_identical(out$draw_input_type, cs[["input"]])
    # Placed right after draw_input_type
    expect_named(out, keys_with_pointer)
  }
})

test_that("a missing or null pointer_type stays absent", {
  out <- pd_validate_strokes(list(raw_stroke()), 100, 200)[[1]]
  expect_false("pointer_type" %in% names(out))
  expect_named(out, schema_stroke_keys)
  out <- pd_validate_strokes(list(raw_stroke(pointer_type = NULL)), 100, 200)[[
    1
  ]]
  expect_false("pointer_type" %in% names(out))
})

test_that("invalid or inconsistent pointer types are rejected", {
  expect_invalid <- function(stroke) {
    expect_error(
      pd_validate_strokes(list(stroke), 100, 200),
      "pointer_type",
      class = "pd_validation_error"
    )
  }
  expect_invalid(raw_stroke(pointer_type = "stylus"))
  expect_invalid(raw_stroke(pointer_type = ""))
  expect_invalid(raw_stroke(pointer_type = 1L))
  expect_invalid(raw_stroke(pointer_type = list("pen")))
  expect_invalid(raw_stroke(draw_input_type = "mouse", pointer_type = "pen"))
  expect_invalid(raw_stroke(draw_input_type = "mouse", pointer_type = "touch"))
  expect_invalid(raw_stroke(draw_input_type = "touch", pointer_type = "mouse"))
})

test_that("pointer_type is exported in the JSON, after draw_input_type", {
  strokes <- list(
    raw_stroke(draw_input_type = "mouse", pointer_type = "mouse"),
    raw_stroke(stroke_id = 2L, draw_input_type = "touch", pointer_type = "pen"),
    raw_stroke(
      stroke_id = 3L,
      draw_input_type = "touch",
      pointer_type = "touch"
    ),
    raw_stroke(
      stroke_id = 4L,
      draw_input_type = "touch",
      pointer_type = "unknown"
    )
  )
  valid <- pd_validate_strokes(strokes, 100, 200)
  json <- pd_payload_json(pd_build_payload(
    "P1",
    test_background(),
    valid,
    "0.1.0"
  ))
  x <- expect_schema_1_0(json)
  expect_identical(names(x$strokes[[2]]), keys_with_pointer)
  expect_match(
    json,
    '"draw_input_type":"touch","pointer_type":"pen","tool"',
    fixed = TRUE
  )
  # Readers simplifying to a data frame get an extra column
  s <- jsonlite::fromJSON(json)$strokes
  expect_identical(s$pointer_type, c("mouse", "pen", "touch", "unknown"))
  expect_identical(s$draw_input_type, c("mouse", "touch", "touch", "touch"))
})

test_that("pointer_type survives the browser -> download round trip", {
  bg <- test_background()
  json <- as.character(jsonlite::toJSON(
    list(raw_stroke(draw_input_type = "touch", pointer_type = "pen")),
    auto_unbox = TRUE,
    null = "null"
  ))
  st <- pd_canvas_state(list(token = 1L, strokes = json), 1L, bg)
  expect_null(st$error)
  out <- pd_make_download("json", "P1", bg, st, "0.1.0")
  x <- jsonlite::fromJSON(rawToChar(out$bytes), simplifyVector = FALSE)
  expect_identical(x$strokes[[1]]$pointer_type, "pen")
})

test_that("older JSON files without pointer_type remain valid and readable", {
  file <- test_path("fixtures", "paindraw_shiny_0.1.0.json")
  json <- paste(readLines(file, warn = FALSE), collapse = "\n")
  x <- expect_schema_1_0(json)
  expect_identical(x$app, "paindraw_shiny")
  expect_false(any(vapply(
    x$strokes,
    function(s) "pointer_type" %in% names(s),
    NA
  )))

  # Through the app's own validation, unchanged and without pointer_type
  strokes <- pd_validate_strokes(x$strokes, x$width, x$height)
  expect_named(strokes[[1]], schema_stroke_keys)
  rewritten <- pd_payload_json(pd_build_payload(
    x$drawing_id,
    list(
      file = x$template_file,
      md5 = x$template_md5,
      w = x$width,
      h = x$height
    ),
    strokes,
    x$module_version,
    time = as.POSIXct(x$timestamp, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  ))
  expect_identical(
    sub('"app":"paindraw_shiny_PD"', '"app":"paindraw_shiny"', rewritten),
    paste0(json, "\r\n")
  )
})

test_that("paindrawR reads files with and without pointer_type", {
  skip_if_not_installed("paindrawR")
  new <- tempfile(fileext = ".json")
  on.exit(unlink(new))
  valid <- pd_validate_strokes(
    list(raw_stroke(draw_input_type = "touch", pointer_type = "pen")),
    100,
    200
  )
  writeLines(
    pd_payload_json(pd_build_payload("P1", test_background(), valid, "0.1.0")),
    new
  )
  old <- test_path("fixtures", "paindraw_shiny_0.1.0.json")
  res <- paindrawR::pdr_import_json(c(new, old))
  expect_equal(nrow(res), 2)
})
