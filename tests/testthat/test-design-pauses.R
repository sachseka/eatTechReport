test_that("pauses refer to original testlet positions regardless of input order", {
  slots <- data.frame(
    booklet_id = c("V1", "V1", "V1", "V2", "V2"),
    position = c(1L, 2L, 3L, 1L, 2L),
    kind = c("instruction", "block", "block", "block", "block"),
    block_id = c(NA, "B1", "B2", "B1", "B2"),
    duration_minutes = c(5, 15, 20, 15, 20)
  )
  pauses <- data.frame(booklet_id = c("V1", "V2", "V1"),
                       after_testlet_no = c(2, 2, 1), duration_minutes = c(3, 5, 2))
  result <- add_design_pauses(slots[c(2L, 5L, 1L, 3L, 4L), ], pauses)

  expect_identical(result, data.frame(
    booklet_id = c(rep("V1", 5L), rep("V2", 3L)),
    position = c(1:5, 1:3),
    kind = c("instruction", "pause", "block", "pause", "block", "block", "block", "pause"),
    block_id = c(NA, NA, "B1", NA, "B2", "B1", "B2", NA),
    duration_minutes = c(5, 2, 15, 3, 20, 15, 20, 5)
  ))
  expect_identical(add_design_pauses(slots, NULL), slots)
  expect_identical(add_design_pauses(slots, pauses[0, ]), slots)
})

test_that("pause specifications have valid positions, keys and durations", {
  slots <- data.frame(booklet_id = "V1", position = 1L, kind = "block",
                      block_id = "B1", duration_minutes = 15)
  pause <- data.frame(booklet_id = "V1", after_testlet_no = 1, duration_minutes = 5)

  expect_error(add_design_pauses(slots, list(pause)), "pauses erwartet genau")
  expect_error(add_design_pauses(slots, transform(pause, extra = 1)), "pauses erwartet genau")
  expect_error(add_design_pauses(slots, transform(pause, booklet_id = NA_character_)), "booklet_id")
  expect_error(add_design_pauses(slots, transform(pause, booklet_id = "V2")), "Testversion V2")
  expect_error(add_design_pauses(slots, transform(pause, after_testlet_no = 2L)), "Testlet-Position 2")
  expect_error(add_design_pauses(slots, transform(pause, after_testlet_no = 1.5)), "after_testlet_no")
  expect_error(add_design_pauses(slots, transform(pause, after_testlet_no = NA_real_)), "after_testlet_no")
  expect_error(add_design_pauses(slots, transform(pause, duration_minutes = -1)), "duration_minutes")
  expect_error(add_design_pauses(slots, transform(pause, duration_minutes = Inf)), "duration_minutes")
  expect_error(add_design_pauses(slots, transform(pause, duration_minutes = TRUE)[0, ]), "duration_minutes")
  expect_error(add_design_pauses(slots, rbind(pause, pause)), "eine Pause")
  expect_error(add_design_pauses(transform(slots, position = .Machine$integer.max),
                 transform(pause, after_testlet_no = .Machine$integer.max)), "Bereich der Positionen")
})
