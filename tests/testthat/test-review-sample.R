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
  input$data$sample$characteristics$changed_conditions$values$value[] <- "nein"
  result <- summarise_sample_data(input$data$sample, input)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[3L], "Veränderte Testbedingungen waren kein Ausschlussgrund", fixed = TRUE)
  expect_false(grepl("wurden regulär in die Auswertung", text[3L], fixed = TRUE))
})

test_that("excluded test conditions are reported for participants without filtering supplied data", {
  input <- example_report(n_persons = 6L)
  input$config$report$data_origin <- "observed"
  input$config$editorial <- list(changed_conditions_included = FALSE)
  original_population <- input$data$population
  values <- input$data$sample$characteristics$changed_conditions$values
  values$value <- ifelse(values$person_id %in% input$data$population$person_id, "nein", "ja")
  input$data$sample$characteristics$changed_conditions$values <- values
  expect_true(validate_sample_data(input$data$sample, input))
  result <- summarise_sample_data(input$data$sample, input)
  expect_identical(input$data$population, original_population)
  expect_equal(result$characteristics$changed_conditions$percent, c(0, 100, 0))
  expect_equal(result$changed_conditions_participants$percent, c(25, 75, 0))
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[3L], "25,0 % der Teilnehmenden", fixed = TRUE)
  expect_match(text[3L], "mit veränderten Testbedingungen wurden von der Auswertung ausgeschlossen", fixed = TRUE)
  expect_equal(result$characteristics$gender$denominator, rep(6L, 4L))

  missing_participant <- input$data$sample
  missing_participant$characteristics$changed_conditions$values <- values[-nrow(values), ]
  expect_error(validate_sample_data(missing_participant, input), "alle Teilnehmenden")
  contradictory <- input$data$sample
  contradictory$characteristics$changed_conditions$values$value[1L] <- "ja"
  expect_error(validate_sample_data(contradictory, input), "widerspricht der Auswertungspopulation")
  no_characteristic <- input$data$sample
  no_characteristic$characteristics["changed_conditions"] <- list(NULL)
  expect_error(validate_sample_data(no_characteristic, input), "erhobene Testbedingungen")
})

test_that("uncaptured and custom condition categories keep explicit prose", {
  input <- example_report(n_persons = 6L)
  input$config$report$data_origin <- "observed"
  input$data$sample$characteristics["gender"] <- list(NULL)
  input$data$sample$characteristics$changed_conditions$categories <- c("verändert", "unverändert")
  original <- input$data$sample$characteristics$changed_conditions$values$value
  input$data$sample$characteristics$changed_conditions$values$value <-
    c("verändert", "unverändert")[match(original, c("ja", "nein"))]
  result <- summarise_sample_data(input$data$sample, input)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[1L], "Geschlecht wurde für diesen Durchgang nicht erhoben", fixed = TRUE)
  expect_match(text[3L], "folgende Angaben gemacht: verändert", fixed = TRUE)

  input <- example_report(n_persons = 6L)
  input$config$report$data_origin <- "observed"
  input$data$sample$characteristics$changed_conditions$categories <- c("ja", "nein", "teilweise")
  input$data$sample$characteristics$changed_conditions$values$value[1L] <- "teilweise"
  result <- summarise_sample_data(input$data$sample, input)
  text <- study_characteristic_sentences(result, input$config)
  expect_match(text[3L], "teilweise (16,7 %)", fixed = TRUE)
  input$config$editorial <- list(changed_conditions_included = TRUE)
  expect_error(validate_sample_data(input$data$sample, input), "genau den Kategorien")
})

test_that("participation, strongly changed conditions and analysis use distinct person counts", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_ms")) {
    input <- example_report(profile, n_persons = 6L)
    sample <- input$data$sample
    participants <- sample$persons
    sample$persons$participation_status <- "usable"
    sample$persons <- rbind(sample$persons, data.frame(
      person_id = c("empty", "tech"), class_id = c("demo_class_04", "demo_class_01"),
      participation_status = c("only_missing", "technical_failure")))
    extras <- setdiff(participants$person_id, input$data$population$person_id)
    sample$condition_exclusions <- data.frame(person_id = rep(extras[1L], 2L),
      reason = c("Schulbegleitung", "zieldifferenter Unterricht"))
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
    sample$persons$participation_status[1L] <- "technical_failure"
    expect_error(validate_sample_data(sample, input), "ohne dokumentierte Teilnahme")
    sample$persons$participation_status[1L] <- "unknown"
    expect_error(validate_sample_data(sample, input), "participation_status")
    sample$persons$participation_status[1L] <- "usable"
    sample$condition_exclusions$person_id[1L] <- "tech"
    expect_error(validate_sample_data(sample, input), "ausserhalb der Auswertungspopulation")
    sample$condition_exclusions$person_id[1L] <- participants$person_id[1L]
    expect_error(validate_sample_data(sample, input), "ausserhalb der Auswertungspopulation")
    sample$condition_exclusions <- sample$condition_exclusions[rep(2L, 2L), ]
    expect_error(validate_sample_data(sample, input), "eindeutige Person-Grund-Paare")
    sample$condition_exclusions <- sample$condition_exclusions[FALSE, ]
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
  }
})
