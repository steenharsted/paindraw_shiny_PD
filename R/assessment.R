# Parkinson's-specific assessment mode (paindraw_shiny_PD)
#
# In assessment mode the app administers standardised drawing tests: fixed
# opaque pen, no undo, restart of a whole trial only, and drawing IDs built
# from participant, test, hand and trial. The general drawing tools are kept
# (pd_config$mode = "general") and are only hidden here.

pd_assessment <- list(
  # Fixed pen for all trials: opaque, predefined colour and width.
  # 3 px = 0.6 mm at the templates' intended 5 px/mm.
  pen_color = "#0000ff",
  pen_line_width = 3L,
  # Hand codes used in drawing IDs
  hands = c(left = "L", right = "R"),
  max_trial = 99L,
  max_participant_chars = 50L,
  # Study protocol: repetitions shown in the instructions
  circle_repetitions = 10L,
  star_repetitions = 1L
)

#' Is the app running in assessment mode?
pd_is_assessment <- function(mode = pd_config$mode) {
  !identical(mode, "general")
}

#' Fixed tool settings for assessment mode (same shape as pd_tool_settings())
pd_assessment_settings <- function() {
  pd_tool_settings(
    tool = "pen",
    color = pd_assessment$pen_color,
    line_width = pd_assessment$pen_line_width,
    spray_radius = NULL,
    spray_density = NULL,
    transparency = 0
  )
}

#' Short test code of a background, for drawing IDs
pd_test_code <- function(key, templates = pd_templates) {
  code <- templates[[key]]$code
  if (is.null(code)) gsub("[^A-Za-z0-9]", "", sub("^bg_", "", key)) else code
}

#' Build and check the drawing ID of one trial
#'
#' The ID is `<participant>_<test>_<hand>_T<trial>`, e.g. `P001_spiral3_R_T1`,
#' so different tests, hands and trials never share an ID or file name.
#'
#' @param participant Raw participant ID.
#' @param test_key Background key, e.g. "bg_spiral_3".
#' @param hand "left" or "right".
#' @param trial Trial number (1 to `pd_assessment$max_trial`).
#' @return list(ok, id, message, meta): `meta` is the `assessment` object
#'   written to the JSON.
pd_assessment_id <- function(participant, test_key, hand, trial) {
  participant <- if (pd_is_string(participant)) trimws(participant) else ""
  fail <- function(msg) list(ok = FALSE, id = "", message = msg, meta = NULL)
  n <- nchar(participant, type = "chars", allowNA = TRUE)
  if (is.na(n)) {
    return(fail(pd_tr("id_invalid")))
  }
  if (n == 0) {
    return(fail(pd_tr("participant_empty")))
  }
  if (n > pd_assessment$max_participant_chars) {
    return(fail(pd_tr(
      "participant_too_long",
      pd_assessment$max_participant_chars
    )))
  }
  if (!pd_is_string(test_key) || !nzchar(test_key)) {
    return(fail(pd_tr("test_missing")))
  }
  if (!pd_is_string(hand) || !hand %in% names(pd_assessment$hands)) {
    return(fail(pd_tr("hand_missing")))
  }
  if (!pd_is_int(trial) || trial < 1 || trial > pd_assessment$max_trial) {
    return(fail(pd_tr("trial_invalid", pd_assessment$max_trial)))
  }
  trial <- as.integer(trial)
  code <- pd_test_code(test_key)
  list(
    ok = TRUE,
    id = paste(
      participant,
      code,
      pd_assessment$hands[[hand]],
      paste0("T", trial),
      sep = "_"
    ),
    message = NULL,
    meta = list(
      participant_id = participant,
      test = code,
      hand = hand,
      trial = trial,
      px_per_mm = pd_template_scale$px_per_mm
    )
  )
}

#' Once a trial has been saved, its drawing keeps that ID
#'
#' @param id_check From `pd_check_id()`.
#' @param saved_id ID the current drawing was saved under, or NULL.
pd_check_locked <- function(id_check, saved_id) {
  if (id_check$ok && !is.null(saved_id) && !identical(id_check$id, saved_id)) {
    return(list(
      ok = FALSE,
      id = id_check$id,
      message = pd_tr("trial_locked", saved_id)
    ))
  }
  id_check
}

#' Trial number for the next trial: the next one whose ID is unused
pd_next_trial <- function(
  participant,
  test_key,
  hand,
  trial,
  used = character()
) {
  t <- if (pd_is_int(trial) && trial >= 0) as.integer(trial) else 0L
  repeat {
    t <- t + 1L
    if (t >= pd_assessment$max_trial) {
      return(pd_assessment$max_trial)
    }
    a <- pd_assessment_id(participant, test_key, hand, t)
    if (!a$ok || !a$id %in% used) return(t)
  }
}

#' Participant instructions (Danish) for a template, or NULL
pd_instructions <- function(key, templates = pd_templates) {
  task <- templates[[key]]$task
  if (is.null(task)) {
    return(NULL)
  }
  switch(
    task,
    spiral = pd_tr("instr_spiral"),
    circle = pd_tr("instr_circle", pd_assessment$circle_repetitions),
    star = if (pd_assessment$star_repetitions > 1) {
      paste(
        pd_tr("instr_star"),
        pd_tr("instr_star_reps", pd_assessment$star_repetitions)
      )
    } else {
      pd_tr("instr_star")
    },
    NULL
  )
}
