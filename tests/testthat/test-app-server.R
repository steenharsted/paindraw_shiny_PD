# Server-level tests of the whole app (app.R) with shiny::testServer().
# The browser is simulated by setting the inputs the JavaScript would send.

with_mode <- function(mode, code) {
  old <- Sys.getenv("PAINDRAW_SHINY_MODE", unset = NA)
  Sys.setenv(PAINDRAW_SHINY_MODE = mode)
  on.exit(
    if (is.na(old)) {
      Sys.unsetenv("PAINDRAW_SHINY_MODE")
    } else {
      Sys.setenv(PAINDRAW_SHINY_MODE = old)
    }
  )
  force(code)
}

test_app <- function() shiny::shinyAppDir(app_dir)

# Strokes as the browser sends them: a JSON string
browser_strokes <- function(n = 1, offset = 0L) {
  strokes <- lapply(seq_len(n), function(i) {
    raw_stroke(
      stroke_id = i,
      draw_input_type = "touch",
      tool = "pen",
      color = "#0000ff",
      alpha = 1,
      spray_density = NULL,
      spray_radius = NULL,
      points = list(c(10L + offset, 20L), c(11L + i, 21L))
    )
  })
  as.character(jsonlite::toJSON(strokes, auto_unbox = TRUE, null = "null"))
}

data_url_png <- function(w = 700, h = 700, alpha = 1) {
  img <- array(1, c(h, w, 4))
  img[,, 4] <- alpha
  paste0("data:image/png;base64,", base64enc::base64encode(png::writePNG(img)))
}

# Files in a ZIP download
zip_contents <- function(bytes) {
  f <- tempfile(fileext = ".zip")
  d <- tempfile("unzip_")
  on.exit(unlink(c(f, d), recursive = TRUE))
  writeBin(bytes, f)
  zip::unzip(f, exdir = d)
  files <- list.files(d)
  stats::setNames(
    lapply(files, function(x) {
      readBin(file.path(d, x), "raw", file.size(file.path(d, x)))
    }),
    files
  )
}

# Both UIs, as built by app.R
app_uis <- function() {
  env <- new.env()
  old <- setwd(app_dir)
  on.exit(setwd(old))
  for (f in list.files("R", pattern = "\\.[Rr]$", full.names = TRUE)) {
    source(f, local = env)
  }
  source("app.R", local = env)
  lapply(
    list(assessment = env$ui_assessment, general = env$ui_general),
    function(ui) as.character(htmltools::renderTags(ui)$html)
  )
}

test_that("assessment UI hides the general tools and undo; general UI keeps them", {
  uis <- app_uis()
  has_id <- function(html, id) grepl(paste0('id="', id, '"'), html, fixed = TRUE)
  a <- uis$assessment
  for (id in c("participant_id", "background", "hand", "trial", "dl_zip", "new_drawing")) {
    expect_true(has_id(a, id), info = id)
  }
  for (id in c("tool", "color", "line_width", "spray_radius", "transparency", "drawing_id")) {
    expect_false(has_id(a, id), info = id)
  }
  expect_false(grepl('data-pd-action="undo"', a, fixed = TRUE))
  expect_true(grepl('data-pd-action="clear"', a, fixed = TRUE))
  expect_true(grepl(pd_tr("restart_trial"), a, fixed = TRUE))
  expect_true(grepl("Spiral (3 turns)", a, fixed = TRUE))

  g <- uis$general
  for (id in c("background", "tool", "color", "line_width", "spray_radius",
               "spray_density", "transparency", "drawing_id", "dl_json",
               "dl_png", "dl_png_transparent", "dl_zip", "new_drawing")) {
    expect_true(has_id(g, id), info = id)
  }
  expect_true(grepl('data-pd-action="undo"', g, fixed = TRUE))
})

test_that("assessment mode: a trial is saved under its trial ID", {
  with_mode(
    "assessment",
    shiny::testServer(test_app(), {
      session$setInputs(background = "bg_spiral_3") # initial value, as the browser sends it
      draw <- function(n = 1, offset = 0L) {
        session$setInputs(
          `pad-canvas_state` = list(
            token = canvas$token(),
            strokes = browser_strokes(n, offset)
          )
        )
      }
      save <- function(kind = "zip", n = 1, offset = 0L) {
        session$setInputs(
          `pad-canvas_request` = list(
            token = canvas$token(),
            kind = kind,
            strokes = browser_strokes(n, offset),
            png = if (kind %in% c("png", "zip")) data_url_png(),
            png_transparent = if (kind %in% c("png_transparent", "zip")) data_url_png(alpha = 0),
            nonce = as.numeric(Sys.time())
          )
        )
      }

      expect_null(input$tool) # no tool controls in assessment mode
      expect_equal(settings()$tool, "pen")
      expect_equal(settings()$alpha, 1)
      expect_equal(active_bg(), "bg_spiral_3")

      draw()
      expect_equal(state()$n, 1L)
      expect_match(problem(), "participant")
      session$setInputs(participant_id = "P001")
      expect_match(problem(), "hand")
      session$setInputs(hand = "right", trial = 1)
      expect_null(problem())
      expect_equal(id_check()$id, "P001_spiral3_R_T1")

      save("zip")
      expect_equal(pending()$filename, "P001_spiral3_R_T1.zip")
      files <- zip_contents(pending()$bytes)
      expect_setequal(
        names(files),
        c("P001_spiral3_R_T1.json", "P001_spiral3_R_T1.png",
          "P001_spiral3_R_T1_transparent.png")
      )
      x <- jsonlite::fromJSON(
        rawToChar(files[["P001_spiral3_R_T1.json"]]),
        simplifyVector = FALSE
      )
      expect_equal(x$app, "paindraw_shiny_PD")
      expect_equal(x$drawing_id, "P001_spiral3_R_T1")
      expect_equal(x$template_file, "bg_spiral_3.png")
      expect_equal(x$assessment$hand, "right")
      expect_equal(x$assessment$trial, 1L)
      expect_true(is_saved())

      # The saved drawing can't be relabelled as another hand/trial
      session$setInputs(hand = "left")
      expect_false(id_check()$ok)
      expect_match(problem(), "saved as 'P001_spiral3_R_T1'")
      session$setInputs(trial = 2)
      expect_false(id_check()$ok)
      session$setInputs(hand = "right", trial = 1)
      expect_null(problem())

      # Next trial: new drawing, trial number advanced
      d <- drawing()
      session$setInputs(new_drawing = 1)
      expect_equal(drawing(), d + 1L)
      expect_null(last_download())
      session$setInputs(trial = 2) # what updateNumericInput() does in the browser
      draw(offset = 5L)
      expect_equal(id_check()$id, "P001_spiral3_R_T2")
      # Trial 1 can't be reused for this new drawing
      session$setInputs(trial = 1)
      expect_match(problem(), "already used")
    })
  )
})

test_that("assessment mode: restarting a saved trial starts a new drawing", {
  with_mode(
    "assessment",
    shiny::testServer(test_app(), {
      session$setInputs(background = "bg_spiral_3") # initial value, as the browser sends it
      session$setInputs(participant_id = "P002", hand = "left", trial = 1)
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      session$setInputs(
        `pad-canvas_request` = list(
          token = canvas$token(),
          kind = "json",
          strokes = browser_strokes(),
          nonce = 1
        )
      )
      expect_equal(pending()$filename, "P002_spiral3_L_T1.json")
      d <- drawing()
      # "Restart trial" clears the canvas in the browser, which reports no strokes
      session$setInputs(
        `pad-canvas_state` = list(token = canvas$token(), strokes = "[]")
      )
      expect_equal(drawing(), d + 1L)
      expect_null(last_download())
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes(2)
        )
      )
      expect_match(problem(), "already used") # still trial 1 in this mock
      session$setInputs(trial = 2)
      expect_null(problem())
    })
  )
})

test_that("assessment mode: a template change never reuses a saved ID", {
  with_mode(
    "assessment",
    shiny::testServer(test_app(), {
      session$setInputs(background = "bg_spiral_3") # initial value, as the browser sends it
      session$setInputs(participant_id = "P003", hand = "right", trial = 1)
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      session$setInputs(
        `pad-canvas_request` = list(
          token = canvas$token(),
          kind = "json",
          strokes = browser_strokes(),
          nonce = 1
        )
      )
      expect_equal(pending()$filename, "P003_spiral3_R_T1.json")

      # Change test while a drawing is on the canvas: confirmation first
      session$setInputs(background = "bg_circle")
      expect_equal(active_bg(), "bg_spiral_3")
      session$setInputs(bg_ok = 1)
      expect_equal(active_bg(), "bg_circle")
      expect_null(last_download())
      expect_equal(id_check()$id, "P003_circle_R_T1")
      expect_equal(background()$file, "bg_circle.png")

      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      session$setInputs(
        `pad-canvas_request` = list(
          token = canvas$token(),
          kind = "json",
          strokes = browser_strokes(),
          nonce = 2
        )
      )
      expect_equal(pending()$filename, "P003_circle_R_T1.json")
      x <- jsonlite::fromJSON(rawToChar(pending()$bytes))
      expect_equal(x$template_file, "bg_circle.png")
      expect_equal(x$assessment$test, "circle")

      # Back to the spiral: trial 1 there is taken by the earlier drawing
      session$setInputs(background = "bg_spiral_3")
      session$setInputs(bg_ok = 2)
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      expect_match(problem(), "already used")

      # Cancelling a change keeps the template and the drawing
      session$setInputs(background = "bg_star")
      session$setInputs(bg_cancel = 1)
      expect_equal(active_bg(), "bg_spiral_3")
      expect_equal(state()$n, 1L)
    })
  )
})

test_that("assessment mode: stale strokes from before a reset are ignored", {
  with_mode(
    "assessment",
    shiny::testServer(test_app(), {
      session$setInputs(background = "bg_spiral_3") # initial value, as the browser sends it
      old <- canvas$token()
      session$setInputs(background = "bg_star") # empty canvas: no confirmation
      expect_equal(active_bg(), "bg_star")
      expect_gt(canvas$token(), old)
      session$setInputs(
        `pad-canvas_state` = list(token = old, strokes = browser_strokes())
      )
      expect_equal(state()$n, 0L)
    })
  )
})

test_that("general mode keeps all tools and the free drawing ID", {
  with_mode(
    "general",
    shiny::testServer(test_app(), {
      session$setInputs(background = "bg_spiral_3") # initial value, as the browser sends it
      expect_match(output$save_status$html, "Enter a drawing ID|Draw something")
      session$setInputs(
        tool = "spray",
        color = "#00ff00",
        line_width = 5,
        spray_radius = 7,
        spray_density = 20,
        transparency = 50
      )
      expect_equal(settings()$tool, "spray")
      expect_equal(settings()$color, "#00ff00")
      expect_equal(settings()$alpha, 0.5)
      session$setInputs(tool = "pen")
      expect_equal(settings()$tool, "pen")
      expect_equal(settings()$alpha, 1) # pen keeps its own transparency

      session$setInputs(drawing_id = "1")
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      session$setInputs(
        `pad-canvas_request` = list(
          token = canvas$token(),
          kind = "png",
          strokes = browser_strokes(),
          png = data_url_png(),
          nonce = 1
        )
      )
      expect_equal(pending()$filename, "1.png")
      expect_null(problem())

      # A new background is a new drawing: "1" is taken by the first one
      d <- drawing()
      session$setInputs(background = "bg_star")
      session$setInputs(bg_ok = 1)
      expect_equal(drawing(), d + 1L)
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      session$setInputs(drawing_id = "1")
      expect_match(problem(), "already used")
      session$setInputs(drawing_id = "2")
      expect_null(problem())
    })
  )
})

test_that("general mode: undoing every stroke of a saved drawing starts a new one", {
  with_mode(
    "general",
    shiny::testServer(test_app(), {
      session$setInputs(background = "bg_spiral_3") # initial value, as the browser sends it
      session$setInputs(drawing_id = "A1")
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      session$setInputs(
        `pad-canvas_request` = list(
          token = canvas$token(),
          kind = "json",
          strokes = browser_strokes(),
          nonce = 1
        )
      )
      d <- drawing()
      session$setInputs(
        `pad-canvas_state` = list(token = canvas$token(), strokes = "[]")
      )
      expect_equal(drawing(), d + 1L)
      session$setInputs(
        `pad-canvas_state` = list(
          token = canvas$token(),
          strokes = browser_strokes()
        )
      )
      expect_match(problem(), "already used")
    })
  )
})
