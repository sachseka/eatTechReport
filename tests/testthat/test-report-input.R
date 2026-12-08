test_that("complete examples keep the pilot-study summaries consistent", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_mm")) {
    input <- example_report(profile, n_persons = 2L, n_pv = 1L)
    expect_true(validate_report_input(input))
    expect_named(input$config, c("report", "domains", "focus_domains", "performance", "scales"))
    summary <- summarise_report_input(input)
    performance <- summarise_leistung_input(input)
    expect_identical(summary[names(performance)], performance)
    expect_identical(summary$descriptives$n_persons, rep(2L, length(input$config$scales)))
    expect_equal(summary$sample$totals$n_analysis_persons, 2)
    expect_equal(summary$sample$totals$n_participants, 4)
    expect_equal(summary$design$totals$n_items, nrow(input$data$design$items))
    n_main_items <- nrow(input$data$main_test$task_items)
    expect_equal(summary$main_test$totals$n_items, n_main_items)
    expect_equal(nrow(summary$main_test_stats$item_statistics), n_main_items)
  }
})

test_that("the same complete input structure accepts synthetic and observed data", {
  input <- example_report(n_persons = 2L, n_pv = 1L)
  expect_identical(input$config$report$data_origin, "synthetic")
  expect_true(validate_report_input(input))
  input$config$report$data_origin <- "observed"
  expect_error(validate_report_input(input), "Demo-Cuts")
  for (scale in names(input$config$scales)) {
    input$config$scales[[scale]]$cut_source <- "Testquelle"
  }
  expect_true(validate_report_input(input))
  input$config$report$data_origin <- "unknown"
  expect_error(validate_report_input(input), "data_origin")
})

test_that("full input validation checks every report section before output", {
  input <- example_report()
  input$data$item_responses$counts$n_valid[1L] <- 10000
  expect_error(validate_report_input(input), "Nvalid")
  expect_error(render_report(input$config, input$data,
                             corporate_template = tempfile(fileext = ".dotx"),
                             output_dir = tempfile()), "Nvalid")
  # PV calculations validate the performance data they use.
  expect_true(validate_leistung_input(input))

  input <- example_report()
  input$data$design$block_items$item_id[1L] <- "missing_item"
  expect_error(summarise_report_input(input), "unbekannte IDs")
  input <- example_report()
  input$data$extra <- TRUE
  expect_error(validate_report_input(input), "data erwartet genau")
  input <- example_report()
  input$config$schema_version <- "0.5.0-draft"
  expect_error(validate_report_input(input), "config erwartet genau")
  input <- example_report()
  input$config$scope <- "bericht"
  expect_error(validate_report_input(input), "config erwartet genau")
  input <- example_report()
  input$unexpected <- TRUE
  expect_error(validate_report_input(input), "input erwartet genau")
})

test_that("all five data blocks are required", {
  input <- example_report(n_persons = 2L, n_pv = 1L)
  input$data$class_counts <- NULL
  input$data$item_responses <- NULL
  expect_true(validate_report_input(input))
  expect_named(input$data, c("pvs", "design", "sample", "main_test", "main_test_stats"))
  for (field in names(input$data)) {
    incomplete <- input
    incomplete$data[[field]] <- NULL
    expect_error(validate_report_input(incomplete), "data erwartet genau")
  }
  input$data$population <- unique(input$data$pvs[c("person_id", "scale_id")])
  expect_error(validate_report_input(input), "data erwartet genau")
})

test_that("complete text editing includes the required main-test and final blocks", {
  destination <- tempfile("complete-texts-")
  files <- edit_report_texts(destination)
  expect_length(files, 15L)
  expect_true(all(c("haupttest_auswahl.qmd", "haupttest_module.qmd") %in% basename(files)))
  expect_true(all(report_completion_text_names() %in% basename(files)))
  expect_setequal(normalizePath(report_text_files(destination), winslash = "/"), files)
  unlink(file.path(destination, "haupttest_module.qmd"))
  expect_error(report_text_files(destination), "haupttest_module")
})

test_that("invalid main-test selection and statistics prevent rendering", {
  input <- example_report(n_persons = 2L, n_pv = 1L)
  invalid <- input
  invalid$data$main_test$module_tasks$module_type[1L] <- "unknown"
  expect_error(render_report(invalid$config, invalid$data, output_dir = tempfile()), "module_type")
  invalid <- input
  invalid$data$main_test_stats$item_statistics$p_correct[1L] <- 2
  expect_error(render_report(invalid$config, invalid$data, output_dir = tempfile()), "p_correct")
})
