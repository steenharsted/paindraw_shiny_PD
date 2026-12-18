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

bg_dir <- file.path(app_dir, "www", "backgrounds")

test_that("all four templates are detected, in registry order", {
  bgs <- pd_backgrounds(bg_dir)
  expect_identical(
    names(bgs),
    c("bg_spiral_3", "bg_spiral_5", "bg_circle", "bg_star")
  )
  expect_identical(names(bgs), names(pd_templates))
  expect_identical(
    unname(vapply(bgs, `[[`, "", "label")),
    c("Spiral (3 turns)", "Spiral (5 turns)", "Circle", "Star")
  )
})

test_that("the default background is a valid file", {
  bgs <- pd_backgrounds(bg_dir)
  expect_true(pd_config$default_background %in% names(bgs))
  expect_true(file.exists(file.path(
    bg_dir,
    bgs[[pd_config$default_background]]$file
  )))
})

test_that("the registry has dims and md5 of the served files", {
  bgs <- pd_backgrounds(bg_dir)
  sp <- bgs$bg_spiral_3
  expect_equal(sp$file, "bg_spiral_3.png")
  expect_equal(c(sp$w, sp$h), c(700L, 700L))
  expect_equal(sp$md5, "df9fd763244d5dc0325856d0232d32d2")
  expect_equal(sp$url, "backgrounds/bg_spiral_3.png")
  expected_md5 <- c(
    bg_spiral_3 = "df9fd763244d5dc0325856d0232d32d2",
    bg_spiral_5 = "2ae332b625ca553a6313ed3eaa124413",
    bg_circle = "c21f5afb6483aed3df695ed11e26262b",
    bg_star = "7e5a7bfc025645feec4700e308807014"
  )
  for (key in names(expected_md5)) {
    bg <- bgs[[key]]
    expect_equal(bg$md5, expected_md5[[key]])
    expect_equal(bg$md5, unname(tools::md5sum(file.path(bg_dir, bg$file))))
    # 796 px is paindrawEM's maximum canvas width; no clamping needed
    expect_lte(bg$native_w, 796)
    expect_equal(c(bg$w, bg$h), c(700L, 700L))
    expect_equal(c(bg$native_w, bg$native_h), c(700, 700))
  }
})

test_that("unknown backgrounds still work, after the known templates", {
  dir <- tempfile("bgs_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  file.copy(file.path(bg_dir, "bg_star.png"), file.path(dir, "bg_star.png"))
  file.copy(
    file.path(bg_dir, "bg_star.png"),
    file.path(dir, "bg_lower_arm_palmar.png")
  )
  bgs <- pd_backgrounds(dir)
  expect_identical(names(bgs), c("bg_star", "bg_lower_arm_palmar"))
  expect_equal(bgs$bg_lower_arm_palmar$label, "Lower arm (palmar)")
  expect_null(bgs$bg_lower_arm_palmar$template)
})

test_that("template codes are unique and safe for file names", {
  codes <- vapply(pd_templates, `[[`, "", "code")
  expect_false(anyDuplicated(codes) > 0)
  expect_true(all(grepl("^[A-Za-z0-9]+$", codes)))
})

# ---- Reference geometry ----------------------------------------------------
# The images are checked against pd_templates at the intended 5 px/mm. Pixel
# centres are at (i - 0.5); the geometric centre is (350, 350).

dark_pixels <- function(key) {
  img <- png::readPNG(file.path(bg_dir, paste0(key, ".png")))
  grey <- if (length(dim(img)) == 3) img[,, 1] else img
  idx <- which(grey < 0.5, arr.ind = TRUE)
  data.frame(x = idx[, 2] - 0.5 - 350, y = idx[, 1] - 0.5 - 350)
}

# Runs of dark pixels along the image row just below the centre, to the right
ray_runs <- function(key) {
  img <- png::readPNG(file.path(bg_dir, paste0(key, ".png")))
  dark <- img[351, 351:700, 1] < 0.5
  r <- rle(dark)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  data.frame(start = starts[r$values], len = r$lengths[r$values])
}

test_that("images are 140 x 140 mm at 5 px/mm (127 dpi)", {
  expect_equal(
    pd_template_scale$canvas_px / pd_template_scale$px_per_mm,
    pd_template_scale$canvas_mm
  )
  for (key in names(pd_templates)) {
    img <- png::readPNG(file.path(bg_dir, paste0(key, ".png")), info = TRUE)
    expect_equal(dim(img)[1:2], c(700, 700))
    expect_equal(round(attr(img, "info")$dpi / 25.4, 2), c(5, 5))
  }
})

test_that("spirals have the intended spacing between turns", {
  for (key in c("bg_spiral_3", "bg_spiral_5")) {
    tpl <- pd_templates[[key]]
    runs <- ray_runs(key)
    expect_equal(nrow(runs), tpl$turns + 1) # crossings incl. the outer end
    spacing <- diff(runs$start)
    expect_true(all(abs(spacing - pd_mm_to_px(tpl$spacing_mm)) <= 1))
    # Reference line about 0.5 mm (2.5 px) thick
    expect_true(all(runs$len >= 2 & runs$len <= 3))
  }
})

test_that("the circle has the intended diameter and is centred", {
  r_px <- pd_mm_to_px(pd_templates$bg_circle$diameter_mm / 2)
  runs <- ray_runs("bg_circle")
  expect_equal(nrow(runs), 1)
  expect_lte(abs(runs$start + runs$len / 2 - r_px), 1.5)
  # The start marker sits above the circle at 12 o'clock
  d <- dark_pixels("bg_circle")
  expect_lte(abs(mean(range(d$x))), 1)
  expect_lt(min(d$y), -r_px - 5)
  expect_lte(abs(max(d$y) - r_px), 2)
})

test_that("the star has eight lines of the intended radius", {
  d <- dark_pixels("bg_star")
  r <- sqrt(d$x^2 + d$y^2)
  expect_lte(abs(max(r) - pd_mm_to_px(pd_templates$bg_star$radius_mm)), 2)
  far <- d[r > 100, ]
  angle <- (atan2(far$y, far$x) * 180 / pi) %% 360
  sector <- round(angle / 45) %% 8
  expect_setequal(unique(sector), 0:7)
  expect_true(all(
    abs(angle - round(angle / 45) * 45) < 2 |
      abs(angle - round(angle / 45) * 45) > 358
  ))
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
