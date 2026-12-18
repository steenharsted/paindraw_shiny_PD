# paindraw_shiny_PD: collect geometric drawing tests in the PainDraw data
# format (schema 1.0). Adapted from paindraw_shiny.
# Shiny sources the files in R/ automatically before this file.
#
# pd_config$mode selects the interface (R/config.R):
#   "assessment"  standardised drawing tests (fixed pen, trial IDs), default
#   "general"     the general paindraw_shiny interface with all drawing tools

library(shiny)
library(bslib)

app_version <- pd_app_version("DESCRIPTION")
backgrounds <- pd_backgrounds("www/backgrounds")
default_background <- if (
  pd_config$default_background %in% names(backgrounds)
) {
  pd_config$default_background
} else {
  names(backgrounds)[1]
}
assessment <- pd_is_assessment()

pd_color_input <- function(id, label, value) {
  div(
    class = "form-group shiny-input-container",
    tags$label(class = "control-label", `for` = id, label),
    tags$input(
      id = id,
      type = "color",
      value = value,
      class = "pd-color form-control form-control-color"
    )
  )
}

pd_confirm_modal <- function(title, body, ok_id, cancel_id) {
  modalDialog(
    title = title,
    body,
    easyClose = FALSE,
    footer = tagList(
      actionButton(cancel_id, pd_tr("btn_cancel")),
      actionButton(ok_id, pd_tr("btn_continue"), class = "btn-danger")
    )
  )
}

# The logo replaces the text title; without a logo, the text is shown
pd_title <- if (is.null(pd_config$logo)) {
  pd_tr("app_title")
} else {
  tags$span(
    class = "pd-title",
    tags$img(
      src = pd_config$logo,
      class = "pd-logo",
      alt = pd_tr("app_title")
    )
  )
}

background_choices <- stats::setNames(
  names(backgrounds),
  vapply(backgrounds, `[[`, "", "label")
)

download_ids <- c("dl_json", "dl_png", "dl_png_transparent", "dl_zip")

# General interface (paindraw_shiny) ----
ui_general <- page_sidebar(
  title = pd_title,
  window_title = pd_tr("app_title"),
  fillable = FALSE,
  tags$head(tags$link(rel = "stylesheet", href = "css/app.css")),
  sidebar = sidebar(
    width = 300,
    open = "closed",
    selectInput(
      "background",
      pd_tr("background_label"),
      choices = background_choices,
      selected = default_background
    ),
    radioButtons(
      "tool",
      pd_tr("tool_label"),
      inline = TRUE,
      choices = stats::setNames(
        c("spray", "pen"),
        c(pd_tr("tool_spray"), pd_tr("tool_pen"))
      ),
      selected = pd_tool_defaults$tool
    ),
    pd_color_input("color", pd_tr("color_label"), pd_tool_defaults$color),
    sliderInput(
      "line_width",
      pd_tr("line_width_label"),
      min = pd_tool_ranges$line_width[1],
      max = pd_tool_ranges$line_width[2],
      value = pd_tool_defaults$line_width,
      step = 1
    ),
    conditionalPanel(
      "input.tool == 'spray'",
      sliderInput(
        "spray_radius",
        pd_tr("spray_radius_label"),
        min = pd_tool_ranges$spray_radius[1],
        max = pd_tool_ranges$spray_radius[2],
        value = pd_tool_defaults$spray_radius,
        step = 1
      ),
      sliderInput(
        "spray_density",
        pd_tr("spray_density_label"),
        min = pd_tool_ranges$spray_density[1],
        max = pd_tool_ranges$spray_density[2],
        value = pd_tool_defaults$spray_density,
        step = 1
      )
    ),
    sliderInput(
      "transparency",
      pd_tr("transparency_label"),
      min = pd_tool_ranges$transparency[1],
      max = pd_tool_ranges$transparency[2],
      value = pd_default_transparency(pd_tool_defaults$tool),
      step = 1,
      post = " %"
    ),
    helpText(pd_tr("tools_help"))
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(8, 4)),
    card(
      card_header(pd_tr("canvas_title")),
      card_body(mod_canvas_ui("pad")),
      card_footer(class = "small text-muted", pd_tr("canvas_help"))
    ),
    card(
      card_header(pd_tr("save_title")),
      textInput("drawing_id", pd_tr("id_label"), value = "1"),
      helpText(pd_tr("id_help")),
      uiOutput("save_status"),
      div(
        class = "pd-downloads",
        mod_canvas_download_button("pad", "dl_json", "json", pd_tr("dl_json")),
        mod_canvas_download_button("pad", "dl_png", "png", pd_tr("dl_png")),
        mod_canvas_download_button(
          "pad",
          "dl_png_transparent",
          "png_transparent",
          pd_tr("dl_png_transparent")
        ),
        mod_canvas_download_button(
          "pad",
          "dl_zip",
          "zip",
          pd_tr("dl_zip"),
          class = "btn-outline-primary"
        ),
        # Hidden; clicked by the JS once the requested file has been built
        downloadLink("dl_file", label = NULL, style = "display: none;")
      ),
      actionButton("new_drawing", pd_tr("new_drawing"), class = "btn-secondary")
    )
  ),
  tags$footer(class = "small text-muted mt-3", pd_tr("footer", app_version)),
  # At the end of the page, so Shiny's own JavaScript is loaded first
  tags$script(src = "js/paindraw_shiny.js")
)

# Assessment interface (paindraw_shiny_PD) ----
# The drawing tools are fixed (pd_assessment_settings()), so the tool
# controls are left out; there is no undo, only a restart of the whole trial.
ui_assessment <- page_fluid(
  title = pd_tr("app_title"),
  tags$head(tags$link(rel = "stylesheet", href = "css/app.css")),
  div(
    class = "pd-header",
    tags$h1(class = "pd-app-title", pd_tr("app_title")),
    if (!is.null(pd_config$logo)) pd_title
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(8, 4)),
    card(
      card_header(textOutput("test_title", inline = TRUE)),
      card_body(
        uiOutput("instructions"),
        mod_canvas_ui(
          "pad",
          undo = FALSE,
          clear_label = pd_tr("restart_trial"),
          clear_confirm = pd_tr("restart_confirm")
        )
      )
    ),
    card(
      card_header(pd_tr("trial_title")),
      textInput("participant_id", pd_tr("participant_label"), value = ""),
      selectInput(
        "background",
        pd_tr("test_label"),
        choices = background_choices,
        selected = default_background
      ),
      radioButtons(
        "hand",
        pd_tr("hand_label"),
        inline = TRUE,
        choices = stats::setNames(
          names(pd_assessment$hands),
          c(pd_tr("hand_left"), pd_tr("hand_right"))
        ),
        selected = character(0) # no default: the hand must be chosen
      ),
      numericInput(
        "trial",
        pd_tr("trial_label"),
        value = 1,
        min = 1,
        max = pd_assessment$max_trial,
        step = 1
      ),
      p(
        class = "pd-drawing-id",
        pd_tr("drawing_id_label"),
        " ",
        textOutput("drawing_id_text", inline = TRUE)
      ),
      uiOutput("save_status"),
      div(
        class = "pd-downloads",
        mod_canvas_download_button("pad", "dl_zip", "zip", pd_tr("dl_trial")),
        mod_canvas_download_button(
          "pad",
          "dl_json",
          "json",
          pd_tr("dl_json"),
          class = "btn-outline-primary btn-sm"
        ),
        mod_canvas_download_button(
          "pad",
          "dl_png",
          "png",
          pd_tr("dl_png"),
          class = "btn-outline-primary btn-sm"
        ),
        mod_canvas_download_button(
          "pad",
          "dl_png_transparent",
          "png_transparent",
          pd_tr("dl_png_transparent"),
          class = "btn-outline-primary btn-sm"
        ),
        downloadLink("dl_file", label = NULL, style = "display: none;")
      ),
      actionButton("new_drawing", pd_tr("next_trial"), class = "btn-secondary")
    )
  ),
  tags$footer(class = "small text-muted mt-3", pd_tr("footer", app_version)),
  tags$script(src = "js/paindraw_shiny.js")
)

ui <- if (assessment) ui_assessment else ui_general

server <- function(input, output, session) {
  # Background, with confirmation when it would clear a drawing ----
  active_bg <- reactiveVal(default_background)
  background <- reactive(backgrounds[[active_bg()]])

  # Tool settings ----
  if (assessment) {
    settings <- reactive(pd_assessment_settings())
  } else {
    # Spray and pen each remember their own transparency. The slider shows the
    # value of the active tool; `settings` reads the remembered value, so a
    # tool switch never sends the other tool's transparency to the browser.
    transparency <- reactiveVal(c(
      spray = pd_default_transparency("spray"),
      pen = pd_default_transparency("pen")
    ))
    active_tool <- reactive(
      if (identical(input$tool, "pen")) "pen" else "spray"
    )

    observeEvent(input$transparency, {
      tr <- transparency()
      tr[[active_tool()]] <- input$transparency
      transparency(tr)
    })
    observeEvent(
      input$tool,
      updateSliderInput(
        session,
        "transparency",
        value = transparency()[[active_tool()]]
      ),
      ignoreInit = TRUE
    )

    settings <- reactive(pd_tool_settings(
      active_tool(),
      input$color,
      input$line_width,
      input$spray_radius,
      input$spray_density,
      transparency()[[active_tool()]]
    ))
  }

  canvas <- mod_canvas_server("pad", background, settings)
  state <- canvas$state

  observeEvent(
    input$background,
    {
      key <- input$background
      if (!key %in% names(backgrounds) || identical(key, active_bg())) {
        return()
      }
      if (state()$n == 0) {
        active_bg(key)
      } else {
        showModal(pd_confirm_modal(
          pd_tr("confirm_bg_title"),
          pd_tr("confirm_bg_body"),
          "bg_ok",
          "bg_cancel"
        ))
      }
    },
    ignoreInit = TRUE
  )
  observeEvent(input$bg_ok, {
    removeModal()
    if (input$background %in% names(backgrounds)) active_bg(input$background)
  })
  observeEvent(input$bg_cancel, {
    removeModal()
    updateSelectInput(session, "background", selected = active_bg())
  })

  # Drawing IDs ----
  # `drawing` numbers the drawings in this session; `used_ids` maps each
  # downloaded ID to the drawing it was used for.
  drawing <- reactiveVal(1L)
  used_ids <- reactiveVal(stats::setNames(integer(), character()))
  # ID and strokes JSON of the last download of the current drawing
  last_download <- reactiveVal(NULL)

  # Assessment mode: the ID is built from participant, test, hand and trial
  trial_id <- reactive(pd_assessment_id(
    input$participant_id,
    active_bg(),
    input$hand,
    input$trial
  ))

  id_check <- reactive({
    if (assessment) {
      a <- trial_id()
      if (!a$ok) {
        return(a)
      }
      pd_check_locked(
        pd_check_id(a$id, used_ids(), drawing()),
        last_download()$id
      )
    } else {
      pd_check_id(input$drawing_id, used_ids(), drawing())
    }
  })

  # The drawing as it is now has been downloaded (under any ID) ...
  drawing_downloaded <- reactive({
    !is.null(last_download()) &&
      identical(state()$strokes_json, last_download()$strokes_json)
  })
  # ... and under the ID that is entered now
  is_saved <- reactive({
    drawing_downloaded() && identical(id_check()$id, last_download()$id)
  })

  problem <- reactive(pd_download_problem(state(), id_check()))

  observe({
    session$sendCustomMessage(
      "pd-enable",
      list(ids = download_ids, enabled = is.null(problem()))
    )
  })

  output$save_status <- renderUI({
    msg <- problem()
    if (!is.null(msg)) {
      p(class = "small text-danger", msg)
    } else if (is_saved()) {
      p(
        class = "small text-success",
        pd_tr(
          if (assessment) "status_saved_trial" else "status_saved",
          id_check()$id
        )
      )
    } else {
      p(class = "small text-muted", pd_tr("status_strokes", state()$n))
    }
  })

  if (assessment) {
    output$test_title <- renderText(background()$label)
    output$instructions <- renderUI({
      txt <- pd_instructions(active_bg())
      if (is.null(txt)) {
        return(NULL)
      }
      div(
        class = "pd-instructions",
        lang = "da",
        tags$strong(pd_tr("instructions_title")),
        p(txt)
      )
    })
    output$drawing_id_text <- renderText({
      a <- trial_id()
      if (a$ok) a$id else pd_tr("drawing_id_pending")
    })
  }

  # Downloads ----
  # A click sends the drawing (with the PNG if needed) as canvas$request().
  # We build the file, keep it in `pending`, and let the browser fetch it
  # through the hidden download link.
  pending <- reactiveVal(NULL)

  observeEvent(canvas$request(), {
    rq <- canvas$request()
    chk <- id_check()
    msg <- pd_download_problem(rq$state, chk)
    if (!is.null(msg)) {
      showNotification(msg, type = "error")
      return()
    }
    file <- tryCatch(
      pd_make_download(
        rq$kind,
        chk$id,
        background(),
        rq$state,
        app_version,
        assessment = if (assessment) trial_id()$meta
      ),
      error = function(e) e
    )
    if (inherits(file, "error")) {
      showNotification(
        pd_tr("invalid_drawing", conditionMessage(file)),
        type = "error"
      )
      return()
    }
    pending(file)
    used <- used_ids()
    used[chk$id] <- drawing()
    used_ids(used)
    last_download(list(id = chk$id, strokes_json = rq$state$strokes_json))
    # A saved trial is complete: no more strokes until restart/next trial
    if (assessment) {
      canvas$lock(TRUE)
    }
    session$sendCustomMessage("pd-download", list(id = "dl_file"))
  })

  output$dl_file <- downloadHandler(
    filename = function() pending()$filename,
    content = function(file) writeBin(pending()$bytes, file)
  )
  # The link is hidden, but its URL must still be set
  outputOptions(output, "dl_file", suspendWhenHidden = FALSE)

  # New drawing / next trial ----
  # Suggest an unused ID for the next drawing
  advance_id <- function() {
    if (assessment) {
      updateNumericInput(
        session,
        "trial",
        value = pd_next_trial(
          input$participant_id,
          active_bg(),
          input$hand,
          input$trial,
          names(used_ids())
        )
      )
    } else {
      updateTextInput(
        session,
        "drawing_id",
        value = pd_next_id(input$drawing_id, names(used_ids()))
      )
    }
  }
  start_new_drawing <- function() {
    canvas$clear()
    drawing(drawing() + 1L)
    last_download(NULL)
    pending(NULL)
    advance_id()
  }
  observeEvent(input$new_drawing, {
    if (state()$n > 0 && !drawing_downloaded()) {
      showModal(pd_confirm_modal(
        pd_tr(if (assessment) "confirm_next_title" else "confirm_new_title"),
        pd_tr(if (assessment) "confirm_next_body" else "confirm_new_body"),
        "new_ok",
        "new_cancel"
      ))
    } else {
      start_new_drawing()
    }
  })
  observeEvent(input$new_ok, {
    removeModal()
    start_new_drawing()
  })
  observeEvent(input$new_cancel, removeModal())

  # A downloaded drawing that is cleared (restart, clear, undo of every
  # stroke) is finished: what is drawn next is a new drawing and must not be
  # saved under the downloaded drawing's ID.
  observeEvent(state()$n, {
    if (state()$n == 0 && !is.null(last_download())) start_new_drawing()
  })

  # A new background always starts a new drawing, so drawings on different
  # templates are never saved under the same ID.
  observeEvent(
    active_bg(),
    {
      drawing(drawing() + 1L)
      last_download(NULL)
      pending(NULL)
      if (!assessment) advance_id()
    },
    ignoreInit = TRUE,
    # Before the observer above sees the emptied canvas, so the drawing
    # counter is advanced once
    priority = 10
  )
}

shinyApp(ui, server)
