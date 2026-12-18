# Drawing-only image as the canvas would give it: transparent everywhere
# except a semi-transparent red square
transparent_img <- function() {
  img <- array(0, c(200, 100, 4))
  img[50:60, 20:30, 1] <- 1
  img[50:60, 20:30, 4] <- 0.5
  img
}

download_state <- function() {
  png <- png::writePNG(array(0.5, c(200, 100, 4)))
  tpng <- png::writePNG(transparent_img())
  list(
    n = 1L,
    strokes = pd_validate_strokes(list(raw_stroke()), 100, 200),
    strokes_json = "[]",
    png = paste0("data:image/png;base64,", base64enc::base64encode(png)),
    png_transparent = paste0(
      "data:image/png;base64,",
      base64enc::base64encode(tpng)
    ),
    error = NULL
  )
}

test_that("download problems are reported in order", {
  ok_id <- pd_check_id("1")
  expect_null(pd_download_problem(download_state(), ok_id))
  expect_match(
    pd_download_problem(list(n = 0L, error = NULL), ok_id),
    "Draw something"
  )
  expect_match(pd_download_problem(list(n = 1L, error = "boom"), ok_id), "boom")
  expect_match(pd_download_problem(download_state(), pd_check_id("")), "Enter")
})

test_that("json, png and zip downloads are built", {
  bg <- test_background()
  json <- pd_make_download("json", "a b", bg, download_state(), "0.1.0")
  expect_equal(json$filename, "a_b.json")
  expect_equal(jsonlite::fromJSON(rawToChar(json$bytes))$drawing_id, "a b")

  png <- pd_make_download("png", "a b", bg, download_state(), "0.1.0")
  expect_equal(png$filename, "a_b.png")
  expect_equal(
    attr(png::readPNG(png$bytes, info = TRUE), "info")$text[["drawing_id"]],
    "a b"
  )

  zip <- pd_make_download("zip", "a b", bg, download_state(), "0.1.0")
  expect_equal(zip$filename, "a_b.zip")
  f <- tempfile(fileext = ".zip")
  on.exit(unlink(f))
  writeBin(zip$bytes, f)
  expect_setequal(
    zip::zip_list(f)$filename,
    c("a_b.json", "a_b.png", "a_b_transparent.png")
  )
})

test_that("transparent png keeps size, alpha channel and colours", {
  bg <- test_background()
  out <- pd_make_download("png_transparent", "a b", bg, download_state(), "0.1.0")
  expect_equal(out$filename, "a_b_transparent.png")
  img <- png::readPNG(out$bytes, info = TRUE)
  expect_equal(dim(img), c(200, 100, 4))
  expect_equal(attr(img, "info")$text[["drawing_id"]], "a b")
  # No background: fully transparent outside the drawn square
  expect_true(all(img[-(50:60), , 4] == 0))
  expect_equal(range(img[50:60, 20:30, 4]), c(128, 128) / 255)
  expect_true(all(img[50:60, 20:30, 1] == 1))
})

test_that("combined and transparent png are distinct files in the zip", {
  zip <- pd_make_download("zip", "P001", test_background(), download_state(), "0.1.0")
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE))
  f <- tempfile(fileext = ".zip")
  writeBin(zip$bytes, f)
  zip::unzip(f, exdir = dir)
  comb <- png::readPNG(file.path(dir, "P001.png"))
  tran <- png::readPNG(file.path(dir, "P001_transparent.png"))
  expect_true(all(comb[, , 4] > 0))
  expect_true(any(tran[, , 4] == 0))
})

test_that("transparent png download fails without its image data", {
  st <- download_state()
  st$png_transparent <- NULL
  expect_error(
    pd_make_download("png_transparent", "1", test_background(), st, "0.1.0"),
    "Invalid image"
  )
  # zip needs both images
  expect_error(
    pd_make_download("zip", "1", test_background(), st, "0.1.0"),
    "Invalid image"
  )
})

test_that("png download fails without valid image data", {
  st <- download_state()
  st$png <- NULL
  expect_error(
    pd_make_download("png", "1", test_background(), st, "0.1.0"),
    "Invalid image"
  )
})
