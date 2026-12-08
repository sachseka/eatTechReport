test_that("participation tables pair displayed N with the same percentage denominator", {
  input <- example_report(n_persons = 6L)
  result <- summarise_sample_data(input$data$sample, input)
  table <- study_sample_table(result)
  expect_equal(ncol(table), 5L)
  expect_false("Personen Auswertung" %in% names(table))
  expect_identical(names(table)[5L], "Anteil an der Pilotierungsstichprobe (%)")
  expect_identical(table[[5L]][-nrow(table)],
                   study_number(100 * result$by_state$n_participants /
                                  result$totals$n_participants))
  expect_false(identical(table[[5L]][-nrow(table)], study_number(result$by_state$analysis_percent)))

  input$config$report$data_origin <- "observed"
  input$config$editorial <- list(exclusion_reasons = "Es lagen keine auswertbaren Testdaten vor.")
  note <- study_sample_note(result, input$config)
  expect_match(note, "alle teilnehmenden", fixed = TRUE)
  expect_match(note, "2 Personen nicht in die Auswertung", fixed = TRUE)
  expect_match(note, "keine auswertbaren Testdaten", fixed = TRUE)
  expect_match(note, "Hintergrundmerkmale beziehen sich auf die ausgewerteten", fixed = TRUE)
  input$config$report$data_origin <- "synthetic"
  expect_match(study_sample_note(result, input$config),
               '[Es lagen keine auswertbaren Testdaten vor\\.]{custom-style="EatSimulatedValue"}', fixed = TRUE)
  result$totals$n_not_analysed <- 0L
  expect_false(grepl("keine auswertbaren|nicht in die Auswertung", study_sample_note(result, input$config)))
})

test_that("the participation section omits unknown class requests", {
  input <- example_report(n_persons = 6L)
  input$data$class_counts <- NULL
  config <- input$config
  results <- summarise_report_input(input)
  table <- study_sample_table(results$sample)
  expect_equal(ncol(table), 4L)
  expect_false("Klassen angefragt" %in% names(table))
  expect_true(is.na(results$sample$totals$n_requested_classes))

  source <- readLines(system.file("quarto", "texts", "pilotierung_stichprobe_ruecklauf.qmd",
                                  package = "eatTechReport"), encoding = "UTF-8")
  text <- paste(knitr::knit_child(text = source, envir = environment(),
                                  options = list(echo = FALSE), quiet = TRUE), collapse = "\n")
  expect_match(text, "deutschen Ländern. Für", fixed = TRUE)
  expect_match(text, "Klassen Teilnahme", fixed = TRUE)
  expect_false(grepl("(angeforderte Stichprobe: ", text, fixed = TRUE))
  expect_false(grepl("Klassen angefragt", text, fixed = TRUE))
})

test_that("revised characteristic prose retains all categories and optional inclusion rule", {
  input <- example_report(n_persons = 6L)
  input$config$report$data_origin <- "observed"
  result <- summarise_sample_data(input$data$sample, input)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[1L], "Weiterhin waren", fixed = TRUE)
  expect_match(text[1L], "divers und", fixed = TRUE)
  expect_match(text[1L], "% machten keine Angabe.", fixed = TRUE)
  expect_match(text[2L], "Bezüglich ihrer Familiensprache", fixed = TRUE)
  expect_false(any(grepl("regulär|ausgeschlossen", text)))
  input$config$editorial <- list(changed_conditions_included = TRUE)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[3L], "mit veränderten Testbedingungen wurden regulär in die Auswertung einbezogen", fixed = TRUE)
  input$config$report$data_origin <- "synthetic"
  expect_match(study_characteristic_sentences(result, input$config)[3L],
    '[Schülerinnen und Schüler mit veränderten Testbedingungen wurden regulär in die Auswertung einbezogen\\.]{custom-style="EatSimulatedValue"}', fixed = TRUE)

  input$config$report$data_origin <- "observed"
  input$data$sample$altered_conditions <- FALSE
  result <- summarise_sample_data(input$data$sample, input)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[3L], "Veränderte Testbedingungen waren kein Ausschlussgrund", fixed = TRUE)
  expect_false(grepl("wurden regulär in die Auswertung", text[3L], fixed = TRUE))
})

test_that("excluded test conditions are reported for participants without filtering supplied data", {
  input <- example_report(n_persons = 6L)
  input$config$report$data_origin <- "observed"
  input$config$editorial <- list(changed_conditions_included = FALSE)
  original_pvs <- input$data$pvs
  input$data$sample$altered_conditions <- !input$data$sample$person_id %in% original_pvs$person_id
  expect_true(validate_sample_data(input$data$sample, input))
  result <- summarise_sample_data(input$data$sample, input)
  expect_identical(input$data$pvs, original_pvs)
  expect_equal(result$characteristics$changed_conditions$percent, c(0, 100, 0))
  expect_equal(result$changed_conditions_participants$percent, c(25, 75, 0))
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[3L], "25,0 % der Teilnehmenden", fixed = TRUE)
  expect_match(text[3L], "mit veränderten Testbedingungen wurden von der Auswertung ausgeschlossen", fixed = TRUE)
  expect_equal(result$characteristics$gender$denominator, rep(6L, 4L))

  contradictory <- input$data$sample
  contradictory$altered_conditions[1L] <- TRUE
  expect_error(validate_sample_data(contradictory, input), "widerspricht.*PVs")
  no_characteristic <- input$data$sample
  no_characteristic$altered_conditions <- NULL
  expect_error(validate_sample_data(no_characteristic, input), "changed_conditions_included")
})

test_that("uncaptured and custom condition categories keep explicit prose", {
  input <- example_report(n_persons = 6L)
  input$config$report$data_origin <- "observed"
  input$data$sample$gender <- NULL
  input$data$sample$family_language <- NA_character_
  conditions <- c("verändert", "unverändert")
  input$data$sample$altered_conditions <- factor(rep(conditions, length.out = nrow(input$data$sample)),
                                                  levels = conditions)
  result <- summarise_sample_data(input$data$sample, input)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[1L], "Geschlecht wurde für diesen Durchgang nicht erhoben", fixed = TRUE)
  expect_match(text[2L], "Für 100,0 % lagen keine Angaben zur Familiensprache vor.", fixed = TRUE)
  expect_match(text[3L], "folgende Angaben gemacht: verändert", fixed = TRUE)

  input <- example_report(n_persons = 6L)
  input$config$report$data_origin <- "observed"
  input$data$sample$altered_conditions <- factor(
    c("teilweise", rep("nein", nrow(input$data$sample) - 1L)), levels = c("ja", "nein", "teilweise"))
  result <- summarise_sample_data(input$data$sample, input)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[3L], "teilweise (16,7 %)", fixed = TRUE)
  input$config$editorial <- list(changed_conditions_included = TRUE)
  expect_error(validate_sample_data(input$data$sample, input), "changed_conditions_included")
})

test_that("participation, strongly changed conditions and analysis use distinct person counts", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_ms")) {
    input <- example_report(profile, n_persons = 6L)
    sample <- input$data$sample
    sample$participation_status <- "usable"
    non_participants <- sample[rep(NA_integer_, 2L), , drop = FALSE]
    non_participants$person_id <- c("empty", "tech")
    non_participants$land <- c("Beispielland C", sample$land[1L])
    non_participants$class_id <- c("demo_class_04", sample$class_id[1L])
    non_participants$participation_status <- c("only_missing", "technical_failure")
    sample <- rbind(sample, non_participants)
    extra <- which(sample$participation_status == "usable" & !sample$person_id %in% input$data$pvs$person_id)
    sample$altered_conditions_reason <- NA_character_
    sample$altered_conditions_reason[extra[1L]] <- "Schulbegleitung, zieldifferenter Unterricht"
    sample$altered_conditions[extra[1L]] <- TRUE
    input$config$report$data_origin <- "observed"
    input$config$editorial <- list(changed_conditions_included = TRUE)
    result <- summarise_sample_data(sample, input)
    expect_equal(result$registrations, data.frame(n_registered = 10L, n_only_missing = 1L,
                                                 n_technical_failure = 1L))
    expect_equal(result$totals$n_participants, 8L)
    expect_equal(result$totals$n_analysis_persons, 6L)
    expect_equal(result$by_state$n_participants, c(6L, 2L, 0L))
    expect_equal(result$by_state$participant_percent, c(75, 25, 0))
    expect_equal(result$condition_exclusions$n_persons, 1L)
    note <- study_sample_note(result, input$config)
    expect_match(note, "Testanmeldungen ohne Antworten", fixed = TRUE)
    expect_match(note, "Bei 1 davon waren stark veränderte Testbedingungen ausschlaggebend", fixed = TRUE)
    expect_match(note, "Schulbegleitung, zieldifferenter Unterricht", fixed = TRUE)
    conditions <- study_characteristic_sentences(result, input$config)[3L]
    expect_match(conditions, "33,3 % der ausgewerteten", fixed = TRUE)
    expect_match(conditions, "Die übrigen dokumentierten Veränderungen", fixed = TRUE)
    expect_false(grepl("keine Angabe|Bearbeitungszeit|Aufgabenmenge", conditions))
    sample$participation_status[1L] <- "technical_failure"
    expect_error(validate_sample_data(sample, input), "ohne dokumentierte Teilnahme")
    sample$participation_status[1L] <- "unknown"
    expect_error(validate_sample_data(sample, input), "participation_status")
    sample$participation_status[1L] <- "usable"
    sample$altered_conditions_reason[sample$person_id == "tech"] <- "Schulbegleitung"
    expect_error(validate_sample_data(sample, input), "altered_conditions_reason")
    sample$altered_conditions_reason[sample$person_id == "tech"] <- NA_character_
    sample$altered_conditions_reason[1L] <- "Schulbegleitung"
    expect_error(validate_sample_data(sample, input), "altered_conditions_reason")
    sample$altered_conditions_reason <- NA_character_
    expect_equal(summarise_sample_data(sample, input)$condition_exclusions$n_persons, 0L)
  }
})

test_that("response prose joins German domains and puts all anchor counts in one footnote", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_ms")) {
    input <- example_report(profile, size = "realistic", n_persons = 20L, n_pv = 1L)
    config <- input$config
    config$report$data_origin <- "observed"
    results <- summarise_report_input(input)
    source <- readLines(system.file("quarto", "texts", "pilotierung_stichprobe_bearbeitungen.qmd",
                                    package = "eatTechReport"), encoding = "UTF-8")
    source <- sub("#\\| label: ", paste0("#| label: ", profile, "_response_"), source)
    text <- paste(knitr::knit_child(text = source, envir = environment(),
                                    options = list(echo = FALSE), quiet = TRUE), collapse = "\n")
    expect_match(text, "vor.[^ankeritem_bearbeitungen]", fixed = TRUE)
    expect_match(text, "[^ankeritem_bearbeitungen]: Ausgenommen sind die zur Verlinkung eingesetzten Normierungsitems.", fixed = TRUE)
    if (config$report$subject == "de") {
      expect_match(text, "vor. Durch das oben beschriebene Testdesign", fixed = TRUE)
      expect_match(text, "Normierungsitems im Kompetenzbereich „Zuhören“", fixed = TRUE)
    }
    design <- input$data$design
    design$blocks$is_norming <- NULL
    expect_identical(study_anchor_label(design), "Ankeritems")

    input$data$item_responses <- NULL
    results <- summarise_report_input(input)
    source <- sub("#\\| label: ", "#| label: without_counts_", source)
    text <- paste(knitr::knit_child(text = source, envir = environment(),
                                    options = list(echo = FALSE), quiet = TRUE), collapse = "\n")
    expect_identical(trimws(text), "")
  }
})
