test_that("assessment mode is the default; 'general' switches it off", {
  expect_true(pd_is_assessment("assessment"))
  expect_true(pd_is_assessment(""))
  expect_false(pd_is_assessment("general"))
})

test_that("the assessment pen is fixed, opaque and not a spray", {
  s <- pd_assessment_settings()
  expect_equal(s$tool, "pen")
  expect_equal(s$alpha, 1)
  expect_equal(s$color, pd_assessment$pen_color)
  expect_equal(s$line_width, pd_assessment$pen_line_width)
})

test_that("trial IDs combine participant, test, hand and trial", {
  a <- pd_assessment_id(" P001 ", "bg_spiral_3", "right", 1)
  expect_true(a$ok)
  expect_equal(a$id, "P001_spiral3_R_T1")
  expect_equal(
    a$meta,
    list(
      participant_id = "P001",
      test = "spiral3",
      hand = "right",
      trial = 1L,
      px_per_mm = 5
    )
  )
  expect_equal(
    pd_assessment_id("P001", "bg_star", "left", 12)$id,
    "P001_star_L_T12"
  )
  expect_equal(
    pd_assessment_id("P001", "bg_circle", "left", 1)$id,
    "P001_circle_L_T1"
  )
  # Unknown backgrounds (general use) get a code from the file name
  expect_equal(
    pd_assessment_id("X", "bg_lower_arm", "left", 1)$id,
    "X_lowerarm_L_T1"
  )
})

test_that("every test, hand and trial gives a different ID and file name", {
  grid <- expand.grid(
    test = names(pd_templates),
    hand = names(pd_assessment$hands),
    trial = 1:3,
    stringsAsFactors = FALSE
  )
  ids <- mapply(
    function(t, h, n) pd_assessment_id("P001", t, h, n)$id,
    grid$test,
    grid$hand,
    grid$trial
  )
  expect_false(anyDuplicated(ids) > 0)
  expect_false(anyDuplicated(pd_file_stem(ids)) > 0)
})

test_that("incomplete trial details are reported", {
  expect_match(
    pd_assessment_id("", "bg_star", "left", 1)$message,
    "participant"
  )
  expect_match(
    pd_assessment_id(NULL, "bg_star", "left", 1)$message,
    "participant"
  )
  expect_match(
    pd_assessment_id(strrep("x", 51), "bg_star", "left", 1)$message,
    "at most"
  )
  expect_match(pd_assessment_id("P1", "bg_star", NULL, 1)$message, "hand")
  expect_match(pd_assessment_id("P1", "bg_star", "both", 1)$message, "hand")
  for (bad in list(NA, NULL, 0, -1, 1.5, 100, "1")) {
    expect_match(
      pd_assessment_id("P1", "bg_star", "left", bad)$message,
      "trial"
    )
  }
  expect_false(pd_assessment_id("P1", NULL, "left", 1)$ok)
})

test_that("a saved drawing is locked to its ID", {
  chk <- pd_check_id("P1_star_L_T1")
  expect_true(pd_check_locked(chk, NULL)$ok)
  expect_true(pd_check_locked(chk, "P1_star_L_T1")$ok)
  locked <- pd_check_locked(chk, "P1_star_R_T1")
  expect_false(locked$ok)
  expect_match(locked$message, "P1_star_R_T1")
})

test_that("the next trial is the next unused one", {
  used <- c("P1_star_L_T1", "P1_star_L_T2", "P1_star_L_T4")
  expect_equal(pd_next_trial("P1", "bg_star", "left", 1, used), 3L)
  expect_equal(pd_next_trial("P1", "bg_star", "left", 3, used), 5L)
  expect_equal(pd_next_trial("P1", "bg_star", "right", 1, used), 2L)
  expect_equal(pd_next_trial("P1", "bg_star", NULL, 1, used), 2L)
  expect_equal(pd_next_trial("P1", "bg_star", "left", NA, used), 3L)
  expect_equal(pd_next_trial("P1", "bg_star", "left", 99, used), 99L)
})

test_that("each template has Danish instructions with protocol settings", {
  for (key in names(pd_templates)) {
    expect_true(pd_is_string(pd_instructions(key)))
  }
  expect_match(pd_instructions("bg_spiral_3"), "midten af spiralen")
  expect_identical(
    pd_instructions("bg_spiral_3"),
    pd_instructions("bg_spiral_5")
  )
  expect_match(
    pd_instructions("bg_circle"),
    paste(pd_assessment$circle_repetitions, "gange")
  )
  expect_match(pd_instructions("bg_star"), "peger opad")
  expect_null(pd_instructions("bg_unknown"))
})

test_that("assessment metadata is an extra top-level key after the schema keys", {
  meta <- pd_assessment_id("P001", "bg_star", "left", 2)$meta
  valid <- pd_validate_strokes(list(raw_stroke()), 100, 200)
  json <- pd_payload_json(
    pd_build_payload(
      "P001_star_L_T2",
      test_background(),
      valid,
      "0.1.0",
      assessment = meta
    )
  )
  x <- expect_schema_1_0(json)
  expect_identical(names(x), c(schema_top_keys, "assessment"))
  expect_identical(x$assessment$trial, 2L)
  expect_identical(x$assessment$hand, "left")
  expect_identical(x$assessment$test, "star")
  # Without assessment metadata the payload is unchanged
  plain <- jsonlite::fromJSON(
    pd_payload_json(pd_build_payload("1", test_background(), valid, "0.1.0")),
    simplifyVector = FALSE
  )
  expect_identical(names(plain), schema_top_keys)
})
