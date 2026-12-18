# All user-facing text. A translation is a change to this file only.

pd_strings <- list(
  app_title = "Geometric drawing tests",

  # Sidebar
  background_label = "Template",
  tool_label = "Tool",
  tool_spray = "Spray",
  tool_pen = "Pen",
  color_label = "Colour",
  line_width_label = "Line width / dot size (px)",
  spray_radius_label = "Spray radius (px)",
  spray_density_label = "Spray density (dots per point)",
  transparency_label = "Transparency",
  tools_help = "Changes apply to the next stroke. Spray and pen each keep their own transparency.",

  # Canvas
  canvas_title = "Drawing",
  canvas_aria = "Drawing canvas",
  canvas_help = "Draw with a mouse, finger or stylus.",
  undo = "Undo",
  clear = "Clear",
  clear_confirm = "Clear the whole drawing? This cannot be undone.",
  bg_load_error = "The background image could not be loaded.",

  # Save card
  save_title = "Save",
  id_label = "Drawing ID",
  id_help = paste(
    "The ID is stored in the files and used as the file name.",
    "Each drawing in this session needs its own ID.",
    "Nothing is stored on the server, so IDs from earlier sessions",
    "cannot be checked."
  ),
  dl_json = "Data (JSON)",
  dl_png = "Image (PNG)",
  dl_png_transparent = "Drawing only (transparent PNG)",
  dl_zip = "All (zip)",
  new_drawing = "New drawing",
  status_strokes = "%d stroke(s), not downloaded yet.",
  status_saved = "Downloaded as '%s'. Press 'New drawing' to start the next one.",

  # Problems
  no_strokes = "Draw something before downloading.",
  invalid_drawing = "The drawing could not be validated: %s",
  id_empty = "Enter a drawing ID.",
  id_invalid = "The drawing ID contains invalid characters.",
  id_too_long = "The drawing ID can have at most %d characters.",
  id_used = "The ID '%s' is already used for another drawing in this session.",
  id_file_clash = "The ID '%s' gives the same file name as '%s', used earlier in this session.",

  # Footer (%s = app version)
  footer = paste(
    "paindraw_shiny_PD v%s by Steen Harsted and S\u00f8ren O'Neill.",
    "Free software under the GNU GPL (version 3 or later).",
    "If you use it in research, please cite paindraw_shiny_PD and paindrawR.",
    "Nothing you draw is stored on the server."
  ),

  # Assessment mode (R/assessment.R)
  trial_title = "Trial",
  participant_label = "Participant ID",
  test_label = "Test",
  hand_label = "Hand",
  hand_left = "Left",
  hand_right = "Right",
  trial_label = "Trial number",
  drawing_id_label = "Drawing ID:",
  drawing_id_pending = "(incomplete)",
  restart_trial = "Restart trial",
  restart_confirm = "Restart the trial? The current drawing will be deleted.",
  next_trial = "Next trial",
  dl_trial = "Save trial (zip)",
  status_saved_trial = "Saved as '%s'. Press 'Next trial' to continue.",
  participant_empty = "Enter a participant ID.",
  participant_too_long = "The participant ID can have at most %d characters.",
  test_missing = "Select a test.",
  hand_missing = "Select the hand used.",
  trial_invalid = "Enter a trial number from 1 to %d.",
  trial_locked = paste(
    "This drawing has been saved as '%s'.",
    "Press 'Next trial' or 'Restart trial' to draw another."
  ),
  confirm_next_title = "Start the next trial?",
  confirm_next_body = "The current drawing has not been saved and will be lost.",

  # Participant instructions (Danish). Proposed wording, subject to approval
  # by the research team. %d = number of repetitions (pd_assessment).
  instructions_title = "Instruktion",
  instr_spiral = paste(
    "Start i midten af spiralen.",
    "F\u00f8lg linjen udad s\u00e5 pr\u00e6cist som muligt i et behageligt",
    "tempo, helst uden at l\u00f8fte pennen.",
    "St\u00f8t ikke h\u00e5nden p\u00e5 sk\u00e6rmen."
  ),
  instr_circle = paste(
    "Start ved det markerede punkt.",
    "Tegn cirklen med uret %d gange i tr\u00e6k i et behageligt tempo",
    "uden bevidst at l\u00f8fte pennen.",
    "St\u00f8t ikke h\u00e5nden p\u00e5 sk\u00e6rmen."
  ),
  instr_star = paste(
    "Start i midten.",
    "F\u00f8lg hver linje udad til dens endepunkt og tilbage til midten.",
    "Forts\u00e6t med uret, og begynd med linjen, der peger opad."
  ),
  instr_star_reps = "Gennemf\u00f8r stjernen %d gange.",

  # Dialogues
  confirm_bg_title = "Change background?",
  confirm_bg_body = "Changing the background clears the current drawing.",
  confirm_new_title = "Start a new drawing?",
  confirm_new_body = "The current drawing has not been downloaded and will be lost.",
  btn_cancel = "Cancel",
  btn_continue = "Continue"
)

#' Look up a UI string; extra arguments are passed to sprintf()
pd_tr <- function(key, ...) {
  txt <- pd_strings[[key]]
  if (is.null(txt)) {
    stop("Unknown UI string: ", key, call. = FALSE)
  }
  if (...length() > 0) sprintf(txt, ...) else txt
}
