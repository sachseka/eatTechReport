main_test_text_fixture <- function() {
  list(
    totals = data.frame(n_tasks = 2L, n_items = 3L, n_modules = 2L),
    pool = data.frame(domain_id = c("DL", "DH"), scale_id = c("DL", "DH"),
                       n_tasks = c(1L, 1L), n_items = c(2L, 1L)),
    modules = data.frame(module_id = c("core", "extension"),
                          label = c("Grundlage [A]", "Zusatz | B"),
                          module_type = c("base", "supplement"),
                          position = c(1L, 2L), duration_minutes = c(12.5, 0),
                          n_tasks = c(1L, 2L), n_items = c(2L, 2L),
                          domain_ids = c("DL", "DL, DH"),
                          scale_ids = c("DL", "DL, DH")),
    tasks = data.frame(module_id = c("core", "extension", "extension"),
                        task_position = c(1L, 2L, 4L),
                        task_id = c("reading", "listening", "reading"),
                        task_label = c("Lesen | Test", "H\u00f6ren [A]", "Lesen | Test"),
                        domain_id = c("DL", "DH", "DL"), n_items = c(2L, 1L, 1L)),
    waves = data.frame(wave_id = c("old", "current"), pilot_year = c(2025L, 2026L),
                        label = c("Fr\u00fchere Pilotierung", "Aktuelle Pilotierung"),
                        n_tasks = c(1L, 2L), n_items = c(1L, 3L)),
    source_overlap = TRUE
  )
}

render_main_test_blocks <- function(source, config, main_test) {
  previous_options <- options(device = function(...) grDevices::pdf(file = NULL, ...))
  on.exit(options(previous_options), add = TRUE)
  config$report$data_origin <- "observed"
  value <- function(x, markdown = FALSE) report_text_value(x, config, markdown)
  results <- list(main_test = main_test)
  paste(knitr::knit_child(text = source, envir = environment(),
                          options = list(echo = FALSE), quiet = TRUE), collapse = "\n")
}

test_that("main-test presentation retains overlap, partial tasks and supplied positions", {
  tables <- main_test_tables(main_test_text_fixture(), example_report()$config)
  expect_equal(tables$pool$Items, c(2L, 1L))
  expect_equal(tables$modules$Items, c(2L, 2L))
  expect_equal(tables$waves$Items, c(1L, 3L))
  expect_identical(tables$modules$Bearbeitungszeit, c("12,5\u00a0min", "0,0\u00a0min"))
  expect_identical(tables$modules$Modul,
                   paste0(main_test_text_fixture()$modules$label,
                          c(" (Basismodul)", " (Erg\u00e4nzungsmodul)")))
  expect_identical(tables$task_lists[[2L]]$table$Position, c(2L, 4L))
  expect_identical(tables$task_lists[[1L]]$table$Items, 2L)
  expect_identical(tables$task_lists[[2L]]$table$Items, c(1L, 1L))
  expect_identical(tables$task_lists[[2L]]$table$Aufgabe,
                   c("H\u00f6ren [A]", "Lesen | Test"))
})

test_that("module labels already naming their type do not repeat it", {
  fixture <- main_test_text_fixture()
  fixture$modules$label <- c("DL Basismodul", "DH Erg\u00e4nzungsmodul")
  tables <- main_test_tables(fixture, example_report()$config)
  expect_identical(tables$modules$Modul, fixture$modules$label)
})

test_that("main-test Quarto blocks render separate captions and escape user labels", {
  config <- example_report()$config
  sources <- system.file("quarto", "texts",
                          c("haupttest_auswahl.qmd", "haupttest_module.qmd"),
                          package = "eatTechReport")
  source <- unlist(lapply(sources, readLines, encoding = "UTF-8"), use.names = FALSE)
  rendered <- render_main_test_blocks(source, config, main_test_text_fixture())
  expect_match(rendered, "# Informationen zum Haupttest 2027", fixed = TRUE)
  expect_match(rendered, "{#haupttest_auswahl}", fixed = TRUE)
  expect_match(rendered, "{#haupttest_module}", fixed = TRUE)
  expect_match(rendered, "{#tbl-haupttest-aufgabenmatrix-1}", fixed = TRUE)
  expect_match(rendered, "Aufgaben in den Testmodulen f\u00fcr VERA-3-2027 (Lesen).", fixed = TRUE)
  expect_match(rendered, "Aufgaben in den Testmodulen f\u00fcr VERA-3-2027 (Lesen, Zuh\u00f6ren).", fixed = TRUE)
  expect_false(grepl("Teil 1 von", rendered, fixed = TRUE))
  expect_match(rendered, "Zusatz &#124; B", fixed = TRUE)
  expect_match(rendered, "H\u00f6ren \\[A\\]", fixed = TRUE)
  expect_false(grepl("tbl-haupttest-module|## Aufbau der Testmodule", rendered))
  expect_match(rendered, "mehreren Pilotierungen", fixed = TRUE)
  expect_match(rendered, "nicht zu einer Gesamtzahl addiert", fixed = TRUE)
  expect_match(rendered, "Kriterien und Begr\u00fcndung", fixed = TRUE)
  expect_false(grepl("[Kriterien", rendered, fixed = TRUE))
  expect_false(grepl("\\b(NA|NaN|Inf)\\b| Min", rendered))
  fixture <- main_test_text_fixture()
  fixture$modules$module_type[] <- "domain"
  source <- sub("#| label: ", "#| label: domain_", source, fixed = TRUE)
  rendered <- render_main_test_blocks(source, config, fixture)
  expect_match(rendered, "Aufgaben in den Testmodulen f\u00fcr VERA-3-2027", fixed = TRUE)
  expect_false(grepl("Aufgaben im VERA-3-2027-Basismodul", rendered, fixed = TRUE))
})

test_that("task captions use configured domains and retain the mathematics base-module title", {
  input <- example_report("v3_ma_mg_ms")
  config <- input$config
  main_test <- summarise_report_input(input)$main_test
  parts <- main_test_task_matrices(main_test, config = config)
  expect_length(parts, 1L)
  expect_match(main_test_task_matrix_caption(parts[[1L]], config, 1L),
               "Basismodul und in den Erg\u00e4nzungsmodulen", fixed = TRUE)
  config$domains$label[config$domains$domain_id == "MG"] <- "Messung [neu]"
  single_modules <- main_test_task_matrices(main_test, max_modules = 1L, config = config)
  measurement <- which(vapply(single_modules, function(part) identical(part$domain_ids, "MG"),
                              logical(1)))[1L]
  caption <- main_test_task_matrix_caption(single_modules[[measurement]], config, length(single_modules))
  expect_match(caption, "Messung \\[neu\\]", fixed = TRUE)
  expect_match(caption, 'custom-style="EatSimulatedValue"', fixed = TRUE)
  expect_false(grepl("Teil", caption, fixed = TRUE))
})

test_that("the joint task matrix aligns positions rather than task identities", {
  fixture <- main_test_text_fixture()
  table <- main_test_task_matrices(fixture)[[1L]]$table
  expect_identical(table$Position, c(1L, 2L, 4L))
  expect_identical(table[[2L]], c("Lesen | Test", "\u2014", "\u2014"))
  expect_identical(table[[3L]], c("\u2014", "H\u00f6ren [A]", "Lesen | Test"))
  expect_identical(names(table)[-1L], fixture$modules$label)
  parts <- main_test_task_matrices(fixture, max_modules = 1L)
  expect_length(parts, 2L)
  expect_identical(unlist(lapply(parts, `[[`, "module_ids"), use.names = FALSE), fixture$modules$module_id)
  fixture$modules$label[] <- "Gleicher Name"
  expect_identical(names(main_test_task_matrices(fixture)[[1L]]$table)[-1L],
                    c("Gleicher Name (core)", "Gleicher Name (extension)"))
  expect_error(main_test_task_matrices(fixture, max_modules = 0), "positive ganze")
})

test_that("mathematics text keeps global scaling and distinguishes task from item origins", {
  config <- example_report("v3_ma_mg_mm")$config
  results <- list(main_test = main_test_text_fixture())
  results$main_test$pool$domain_id <- c("MG", "MM")
  results$main_test$pool$scale_id <- c("MO", "MO")
  results$main_test$source_overlap <- FALSE
  source <- readLines(system.file("quarto", "texts", "haupttest_auswahl.qmd",
                                   package = "eatTechReport"), encoding = "UTF-8")
  source <- sub("#\\| label: ", "#| label: ma_", source)
  rendered <- render_main_test_blocks(source, config, results$main_test)
  expect_match(rendered, "Mathematik insgesamt (MO)", fixed = TRUE)
  expect_match(rendered, "In der Pilotierung 2025 wurden davon", fixed = TRUE)
  expect_match(rendered, "Aufgaben k\u00f6nnen Items aus mehreren Pilotierungen", fixed = TRUE)
  expect_false(grepl("Einzelne Items wurden in mehreren", rendered, fixed = TRUE))
  unpublished_years <- results$main_test
  unpublished_years$waves <- unpublished_years$waves[FALSE, ]
  source <- sub("#| label: ma_", "#| label: no_year_", source, fixed = TRUE)
  rendered <- render_main_test_blocks(source, config, unpublished_years)
  expect_false(grepl("In der Pilotierung|mehreren Pilotierungen", rendered))
})
