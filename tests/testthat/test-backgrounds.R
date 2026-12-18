test_that("labels are derived from file names", {
  expect_equal(
    pd_background_label(c(
      "bg_lower_arm_palmar.png",
      "bg_full_body.png",
      "bg_spiral_grey.png",
      "bg_zealand.png"
    )),
    c("Lower arm (palmar)", "Full body", "Spiral (grey)", "Zealand")
  )
})

test_that("canvas width is clamped to 796 px as in paindrawEM", {
  expect_equal(pd_canvas_size(705, 1102), c(w = 705L, h = 1102L))
  expect_equal(pd_canvas_size(992, 1586), c(w = 796L, h = 1273L)) # 1272.66
  expect_equal(pd_canvas_size(1592, 1001), c(w = 796L, h = 501L)) # 500.5 rounds up, like PHP
})

test_that("the registry has dims and md5 of the served files", {
  bgs <- pd_backgrounds(file.path(app_dir, "www", "backgrounds"))
  expect_setequal(
    names(bgs),
    c("bg_circle", "bg_spiral", "bg_spiral_5", "bg_star")
  )
  sp <- bgs$bg_spiral
  expect_equal(sp$file, "bg_spiral.png")
  expect_equal(c(sp$w, sp$h), c(500L, 500L))
  expect_equal(sp$md5, "ec6e7e3614b44a9119516a73291721a1")
  expect_equal(sp$url, "backgrounds/bg_spiral.png")
  expect_true(pd_config$default_background %in% names(bgs))
  for (bg in bgs) {
    expect_lte(bg$w, 796L)
  }
})

test_that("pd_png_dims rejects non-PNG bytes", {
  expect_error(
    pd_png_dims(charToRaw("GIF89a not a png at all......")),
    "Not a PNG"
  )
})

test_that("tool settings are clamped and converted", {
  s <- pd_tool_settings("spray", "#FC3D03", 3, 5, 15, 90)
  expect_equal(
    s,
    list(
      tool = "spray",
      color = "#fc3d03",
      line_width = 3L,
      spray_density = 15L,
      spray_radius = 5L,
      alpha = 0.1
    )
  )
  s <- pd_tool_settings("eraser", "#abc", 999, -1, NULL, 33)
  expect_equal(s$tool, "spray")
  expect_equal(s$color, "#aabbcc")
  expect_equal(s$line_width, 20L)
  expect_equal(s$spray_radius, 1L)
  expect_equal(s$spray_density, 15L)
  expect_equal(s$alpha, 0.67)
  expect_equal(pd_tool_settings("pen", "red", 3, 5, 15, 0)$color, "#fc3d03")
})

test_that("an invalid transparency falls back to the tool's default", {
  expect_equal(pd_default_transparency("spray"), 90L)
  expect_equal(pd_default_transparency("pen"), 0L)
  expect_equal(pd_tool_settings("spray", "#fc3d03", 3, 5, 15, NULL)$alpha, 0.1)
  expect_equal(pd_tool_settings("pen", "#fc3d03", 3, 5, 15, NULL)$alpha, 1)
  expect_equal(pd_tool_settings("pen", "#fc3d03", 3, 5, 15, 50)$alpha, 0.5)
})
