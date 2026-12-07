test_that("get_design unit and variable rows produce the same ordered report positions", {
  units <- data.frame(
    booklet_id = rep("Version1", 5L), testlet_id = c("A", "A", "B", "P", "C"),
    testlet_no = c(1L, 1L, 2L, 3L, 4L), unit_key = letters[1:5]
  )
  export <- merge(units, expand.grid(login_code = c("one", "two"), variable_id = c("x", "y")))
  map <- data.frame(testlet_id = c("P", "C", "A", "B"),
                    kind = c("pause", "block", "block", "block"),
                    block_id = c(NA, "DL3", "DL1", "DL2"), duration_minutes = c(5, 10, 11, 12))
  slots <- booklet_slots_from_design(export[nrow(export):1, ], map)
  expect_identical(slots, booklet_slots_from_design(units, rbind(map, map[1, ])))
  expect_named(slots, c("booklet_id", "position", "kind", "block_id", "duration_minutes"))
  expect_identical(slots$position, 1:4)
  expect_identical(slots$block_id, c("DL1", "DL2", NA, "DL3"))
  expect_equal(slots$duration_minutes, c(11, 12, 5, 10))
  config <- example_leistung_input()$config
  design <- example_design_data(config)
  # Three-block version plus an explicit pause goes through the normal matrix path.
  block_ids <- design$blocks$block_id[1:3]
  demo_id <- design$booklets$booklet_id[1L]
  demo_slots <- slots
  demo_slots$block_id[demo_slots$kind == "block"] <- block_ids
  demo_slots$booklet_id <- paste0(demo_id, "_extra")
  design$booklets <- rbind(design$booklets, data.frame(
    booklet_id = demo_slots$booklet_id[1L], design_id = design$booklets$design_id[1L]))
  design$booklet_slots <- rbind(design$booklet_slots, demo_slots)
  summaries <- summarise_design_data(design, config)
  extra <- summaries$booklets[summaries$booklets$booklet_id == demo_slots$booklet_id[1L], ]
  expect_equal(extra$n_blocks, 3L)
  expect_equal(extra$total_minutes, 38)
  matrix <- study_design_tables(summaries)[[1L]]$parts[[1L]]
  expect_true("Block 3" %in% names(matrix))
  expect_true(any(attr(matrix, "design_pause_columns") < match("Block 3", names(matrix))))
})

test_that("version-specific mappings require one unambiguous entry per exported testlet", {
  export <- data.frame(booklet_id = c("V1", "V2"), testlet_no = 1L, testlet_id = "T")
  map <- data.frame(booklet_id = c("V1", "V2"), testlet_id = "T",
                    kind = "block", block_id = c("A", "B"), duration_minutes = c(8, 13))
  expect_identical(booklet_slots_from_design(export, map)$block_id, c("A", "B"))
  expect_error(booklet_slots_from_design(export, map[1L, ]), "Testlet T in Testversion V2")
  expect_error(booklet_slots_from_design(export, map[names(map) != "booklet_id"]), "Widerspruechliche Zuordnung")
  expect_error(booklet_slots_from_design(rbind(export, transform(export, testlet_id = "X")), map),
               "Testversion V1 an Position 1")
  expect_error(booklet_slots_from_design(transform(export, testlet_no = 1.5), map), "Positionsnummern")
  expect_error(booklet_slots_from_design(transform(export, testlet_id = NA_character_), map), "testlet_id")
  expect_error(booklet_slots_from_design(export, transform(map, kind = "automatic")), "testlets\\$kind")
  expect_error(booklet_slots_from_design(export, transform(map, kind = "pause")), "NA_character_")
  expect_error(booklet_slots_from_design(export, transform(map, block_id = NA_character_)), "block_id")
  expect_error(booklet_slots_from_design(export, transform(map, duration_minutes = NA_real_)), "Minuten")
  expect_error(booklet_slots_from_design(export, transform(map, kind = "instruction", block_id = NA_character_)),
               "mindestens einen Testblock")
})
