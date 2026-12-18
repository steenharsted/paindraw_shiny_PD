# paindraw_shiny_PD

A Shiny app for collecting geometric drawing tests (spirals, circle, star) used
in neurological research, particularly Parkinson's disease and tremor
assessment. Adapted from paindraw_shiny. Drawings are saved in the PainDraw
drawing schema 1.0 (shared with paindrawEM) and can be analysed with paindrawR.

## Running

```r
shiny::runApp()
```

The default is the assessment interface. Set the environment variable
`PAINDRAW_SHINY_MODE=general` to get the general paindraw_shiny drawing
interface (all tools, undo, colours, spray) with the same templates.

Tests: `testthat::test_dir("tests/testthat")` from the app directory.

## Templates

All templates are 700 x 700 px PNGs (140 x 140 mm at 5 px/mm, origin at the
centre, black lines on white, about 0.5 mm line width), within paindrawEM's
796 px width limit. They are identified in the JSON by file name and MD5.

| File            | Label            | Geometry                                 |
| --------------- | ---------------- | ---------------------------------------- |
| bg_spiral_3.png | Spiral (3 turns) | Archimedean spiral, 15 mm between turns  |
| bg_spiral_5.png | Spiral (5 turns) | Archimedean spiral, 12 mm between turns  |
| bg_circle.png   | Circle           | 120 mm diameter, start marker at 12 o'clock |
| bg_star.png     | Star             | Eight radial lines, 50 mm radius         |

## Assessment interface

Participant ID, test, hand, trial number, Danish instructions for the selected
test, the canvas, "restart trial" (with confirmation) and "save trial". The pen
is fixed (opaque, blue, 3 px = 0.6 mm); tool controls and undo are hidden, not
removed. Repetitions shown in the instructions (circle 10, star 1) are set in
`pd_assessment` in R/assessment.R. The instructions are proposed research
instructions, not a validated clinical protocol.

The drawing ID is `<participant>_<test>_<hand>_T<trial>`, e.g.
`P001_spiral3_R_T1`. A saved trial is locked to its ID; changing the template or
clearing a saved drawing starts a new drawing, so different tests, hands and
trials never share an ID or file name.

## Output files

| File                  | Content                                               |
| --------------------- | ----------------------------------------------------- |
| P001.json             | Structured stroke data (primary research data)        |
| P001.png              | Template plus drawing (unchanged from paindraw_shiny) |
| P001_transparent.png  | Drawing only, transparent background (RGBA)           |
| P001.zip              | All three files                                       |

Both PNGs have the canvas size and coordinate system, and carry the
`drawing_id` and `schema_version` as PNG text chunks.

## Changes relative to paindraw_shiny (deviations to note)

JSON schema. No new schema version; both additions are optional and older
files remain valid and readable.

- `pointer_type` (optional, per stroke): physical input device at stroke start
  from the Pointer Events API, one of `mouse`, `touch`, `pen` (stylus, e.g.
  Apple Pencil) or `unknown`. `draw_input_type` is unchanged (`mouse`/`touch`;
  a stylus is still `touch`). This is the input device, not the drawing tool.
- `assessment` (optional, top level, assessment mode only): participant, test,
  hand and trial behind the drawing ID.
- `app` is `paindraw_shiny_PD`.

Rendering. The template is now the canvas's CSS background image instead of
being painted into the canvas pixels, so the canvas holds the drawing only.
The combined PNG is composited from template and drawing pixels on a temporary
canvas (spray dots are not regenerated), and looks as before, including
semi-transparent strokes. Pointer coordinates and the pen rendering algorithm
are unchanged.

ZIP download. Now contains three files (adds `_transparent.png`); the general
interface's button is labelled "All (zip)".

Not changed: paindrawEM. `pointer_type` and the transparent export should be
considered there separately, after inspecting its own event handling.

Deferred (not implemented): per-point timestamps, velocity/acceleration/jerk,
tremor frequency analysis, pressure, subpixel coordinates, a new pen renderer.

## Manual checks still to do

- Draw with mouse, finger and Apple Pencil and check `pointer_type` in the JSON.
- Ten-revolution circle on the actual iPad: rendering and responsiveness.
- Open `_transparent.png` downloads from a real browser in paindrawR.
