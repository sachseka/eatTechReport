eatpreptba_design_fixture <- function(config = example_report()$config) {
  export <- data.frame(
    booklet_id = c(rep("V1", 5L), rep("V2", 3L)),
    testlet_id = c("Core", "Core", "Pause", "Supplement", "Supplement",
                   "Core", "Supplement", "Supplement"),
    testlet_no = c(1L, 1L, 2L, 3L, 3L, 1L, 2L, 2L),
    unit_key = c("U1", "Uaux", NA, "U2", "U3", "U1", "U2", "U3")
  )
  list(
    design = export,
    testlets = data.frame(
      booklet_id = c(rep("V1", 3L), "V2", "V2"),
      testlet_id = c("Core", "Pause", "Supplement", "Core", "Supplement"),
      kind = c("block", "pause", "block", "block", "block"),
      block_id = c("B1", NA, "B2", "B3", "B2"),
      duration_minutes = c(12, 4, 10, 12, 10)
    ),
    unit_items = data.frame(unit_key = c("U1", "Uaux", "U2", "U2", "U3"),
                            item_id = c("I1", NA, "I2", "I3", "I2")),
    items = data.frame(item_id = c("I1", "I2", "I3"), task_id = c("A1", "A2", "A2"),
                       domain_id = c("DL", "DH", "DH"), role = c("anchor", "pilot", "pilot")),
    blocks = data.frame(block_id = c("B1", "B2", "B3"), label = paste("Block", 1:3),
                        module = "base", is_norming = c(FALSE, FALSE, TRUE)),
    booklets = data.frame(booklet_id = c("V1", "V2"), design_id = "D1"),
    design_rules = data.frame(design_id = "D1", label = "Pilotierung", assignment_unit = "person",
                              assignment_description = "Zuteilung nach Testplan."),
    config = config
  )
}

test_that("a complete unit export produces valid report design tables", {
  input <- example_report()
  fixture <- eatpreptba_design_fixture(input$config)
  design <- do.call(design_from_eatpreptba, fixture)

  expect_named(design, c("items", "blocks", "block_items", "booklets", "booklet_slots", "design_rules"))
  expect_identical(design$block_items, data.frame(block_id = c("B1", "B2", "B2", "B3"),
                                                 item_id = c("I1", "I2", "I3", "I1")))
  expect_identical(design$booklet_slots, booklet_slots_from_design(fixture$design, fixture$testlets))
  expect_identical(design$blocks$is_norming, c(FALSE, FALSE, TRUE))
  input$data$design <- design
  sample_data <- example_sample_data(input)
  input$data[names(sample_data)] <- sample_data
  expect_true(validate_report_input(input))

  repeated <- fixture
  repeated$design <- rbind(transform(fixture$design, login_code = "p1"),
                           transform(fixture$design[nrow(fixture$design):1L, ], login_code = "p2"))
  repeated$unit_items <- rbind(fixture$unit_items, fixture$unit_items[1L, ])
  expect_identical(do.call(design_from_eatpreptba, repeated), design)

  fixture$blocks$is_norming <- NULL
  design <- do.call(design_from_eatpreptba, fixture)
  expect_false("is_norming" %in% names(design$blocks))
})

test_that("incomplete and ambiguous Testcenter positions are rejected", {
  fixture <- eatpreptba_design_fixture()
  missing_pause <- fixture
  missing_pause$design <- missing_pause$design[missing_pause$design$testlet_id != "Pause", ]
  expect_error(do.call(design_from_eatpreptba, missing_pause), "Fehlende Testlet-Positionen.*V1")

  missing_last <- fixture
  missing_last$design <- subset(missing_last$design, booklet_id != "V1" | testlet_no != 3L)
  expect_error(do.call(design_from_eatpreptba, missing_last), "nicht alle Testlets")

  conflicting <- fixture
  conflicting$design <- rbind(fixture$design, transform(fixture$design[1L, ], testlet_id = "Other"))
  expect_error(do.call(design_from_eatpreptba, conflicting), "Widerspruechliche Testlets")

  fixture$booklets <- rbind(fixture$booklets, data.frame(booklet_id = "V3", design_id = "D1"))
  expect_error(do.call(design_from_eatpreptba, fixture), "booklet_slots\\$booklet_id")
})

test_that("block units must have explicit unambiguous item metadata", {
  fixture <- eatpreptba_design_fixture()
  missing <- fixture
  missing$unit_items <- subset(missing$unit_items, unit_key != "Uaux")
  expect_error(do.call(design_from_eatpreptba, missing), "Item-Zuordnung fehlt fuer Unit Uaux")

  ambiguous <- fixture
  ambiguous$unit_items <- rbind(fixture$unit_items, data.frame(unit_key = "U1", item_id = NA_character_))
  expect_error(do.call(design_from_eatpreptba, ambiguous), "Widerspruechliche Item-Zuordnung.*U1")

  bad_key <- fixture
  bad_key$design$unit_key[1L] <- NA_character_
  expect_error(do.call(design_from_eatpreptba, bad_key), "design\\$unit_key")

  bad_item <- fixture
  bad_item$unit_items$item_id[1L] <- "unknown"
  expect_error(do.call(design_from_eatpreptba, bad_item), "block_items\\$item_id.*unbekannte IDs")
})

enriched_eatpreptba_design_fixture <- function() {
  data.frame(
    booklet_id = rep(c("V1", "V2"), each = 2L),
    testlet_no = rep(1:2, times = 2L),
    testlet_id = c("T01", "T02", "T02", "T01"),
    testlet_label = c("Aufgabenblock", "Normierungsblock", "Normierungsblock", "Aufgabenblock"),
    unit_key = c("U01", "U02", "U02", "U01"),
    item_id = c("I01", "I02", "I02", "I01"),
    task_id = c("A01", "A02", "A02", "A01"),
    domain_id = c("DL", "DH", "DH", "DL"),
    role = c("pilot", "anchor", "anchor", "pilot"),
    duration_minutes = c(15, 9, 9, 15),
    assignment_unit = "person",
    assignment_description = "Die Testversionen wurden innerhalb der Klassen abwechselnd ausgegeben."
  )
}

test_that("an enriched export defaults to blocks and imports explicit norming flags", {
  export <- enriched_eatpreptba_design_fixture()
  config <- example_report()$config
  export$is_norming <- export$testlet_id %in% "T02"
  pauses <- data.frame(booklet_id = "V1", after_testlet_no = 1L, duration_minutes = 5)
  result <- design_from_eatpreptba(export, config = config, pauses = pauses)
  explicit_kind <- transform(export, kind = "block")
  expect_identical(design_from_eatpreptba(explicit_kind, config = config, pauses = pauses), result)

  expect_true(validate_design_data(result, config))
  expect_setequal(result$items$item_id, c("I01", "I02"))
  expect_identical(result$block_items,
                   data.frame(block_id = c("T01", "T02"), item_id = c("I01", "I02")))
  expect_identical(result$blocks$label[match("T02", result$blocks$block_id)], "Normierungsblock")
  expect_identical(result$blocks$block_id[result$blocks$is_norming], "T02")
  expect_setequal(result$booklets$booklet_id, c("V1", "V2"))
  expect_identical(result$design_rules$assignment_description, export$assignment_description[1L])
  expect_identical(result$booklet_slots$kind, c("block", "pause", "block", "block", "block"))
  expect_identical(result$booklet_slots$position, c(1L, 2L, 3L, 1L, 2L))
  expect_identical(result$booklet_slots$duration_minutes, c(15, 5, 9, 9, 15))
})

test_that("an existing item inventory can provide unit-to-item mappings directly", {
  export <- enriched_eatpreptba_design_fixture()
  item_columns <- c("item_id", "task_id", "domain_id", "role", "unit_key")
  items <- unique(export[item_columns])
  export <- export[setdiff(names(export), setdiff(item_columns, "unit_key"))]
  result <- design_from_eatpreptba(export, items = items, config = example_report()$config)

  expect_identical(names(result$items), setdiff(item_columns, "unit_key"))
  expect_identical(result$block_items$item_id, c("I01", "I02"))
})

test_that("enriched exports preserve the scored items of each block occurrence", {
  export <- enriched_eatpreptba_design_fixture()
  config <- example_report()$config
  last <- nrow(export)
  export$item_id[last] <- "I03"
  expect_error(design_from_eatpreptba(export, config = config), "verschiedene Berichtsitems")

  export$item_id[last] <- NA_character_
  expect_error(design_from_eatpreptba(export, config = config), "keine Berichtsitems")
})

test_that("a raw unit export identifies the missing report metadata", {
  config <- example_report()$config
  export <- enriched_eatpreptba_design_fixture()
  export <- export[c("booklet_id", "testlet_no", "testlet_id", "testlet_label", "unit_key")]
  expect_error(design_from_eatpreptba(export, config = config),
               "duration_minutes.*item_id.*assignment_unit.*Testplan")
})

test_that("a reused block has the same nonempty set of items at every position", {
  fixture <- eatpreptba_design_fixture()
  second <- with(fixture$design, booklet_id == "V2" & testlet_id == "Supplement")

  incomplete <- fixture
  incomplete$design <- fixture$design[!second | fixture$design$unit_key %in% "U3", ]
  expect_error(do.call(design_from_eatpreptba, incomplete), "Block B2.*verschiedene Berichtsitems")

  empty <- fixture
  empty$design$unit_key[second] <- "Uaux"
  expect_error(do.call(design_from_eatpreptba, empty), "Block B2 in Testversion V2 an Position 2.*keine Berichtsitems")
})
