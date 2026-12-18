# Geometric drawing-test templates (paindraw_shiny_PD)
#
# Reference geometry of the built-in templates in www/backgrounds. Used for
# display labels, test codes in drawing IDs, ordering of the test list, and
# by the unit tests that check the images against the intended geometry.
# Backgrounds not listed here still work (general paindraw_shiny behaviour):
# they get a label derived from their file name and are listed last.

#' Intended physical scale shared by all templates
#'
#' The images are 700 x 700 px at 127 dpi (= 5 px/mm), i.e. 140 x 140 mm,
#' with the geometric origin at the centre of the canvas. The physical size on
#' screen depends on the device; `px_per_mm` is the scale of the image.
pd_template_scale <- list(
  px_per_mm = 5,
  canvas_mm = c(width = 140, height = 140),
  canvas_px = c(width = 700L, height = 700L),
  line_mm = 0.5
)

#' Template registry, in the order the tests are offered
#'
#' `code` is the short test code used in drawing IDs and file names; it must
#' be unique and contain only letters and digits.
pd_templates <- list(
  bg_spiral_3 = list(
    label = "Spiral (3 turns)",
    code = "spiral3",
    task = "spiral",
    shape = "archimedean_spiral",
    turns = 3,
    spacing_mm = 15
  ),
  bg_spiral_5 = list(
    label = "Spiral (5 turns)",
    code = "spiral5",
    task = "spiral",
    shape = "archimedean_spiral",
    turns = 5,
    spacing_mm = 12
  ),
  bg_circle = list(
    label = "Circle",
    code = "circle",
    task = "circle",
    shape = "circle",
    diameter_mm = 120,
    start_marker = "12 o'clock"
  ),
  bg_star = list(
    label = "Star",
    code = "star",
    task = "star",
    shape = "star",
    lines = 8,
    radius_mm = 50
  )
)

#' Millimetres at the intended scale to template pixels
pd_mm_to_px <- function(mm, px_per_mm = pd_template_scale$px_per_mm) {
  mm * px_per_mm
}
