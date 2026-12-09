main_results_fixture <- function(profile = "v3_de_lesen_zuhoeren") {
  config <- example_report(profile)$config
  main_test <- example_main_test_data(config)
  list(config = config, main_test = main_test,
       data = example_main_test_stats(config, main_test))
}

test_that("final item summaries use the derived item transformations", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_mm")) {
    fixture <- main_results_fixture(profile)
    expect_true(validate_main_test_stats(fixture$data, fixture$config, fixture$main_test))
    result <- summarise_main_test_stats(fixture$data, fixture$config, fixture$main_test)
    expect_equal(stats::plogis((result$item_statistics$report_score - 500) / 100 -
                                result$item_statistics$logit),
                 rep(0.625, nrow(result$item_statistics)))
    expect_equal(nrow(result$item_statistics), nrow(fixture$main_test$task_items))
    expect_gt(sum(result$module_statistics$n_items), nrow(result$item_statistics))
    expect_identical(result$transformations$target,
                     rep(c("person", "item"), length(unique(result$item_statistics$scale_id))))
    expect_true(all(result$item_statistics$p_correct >= 0 & result$item_statistics$p_correct <= 1))
    if (profile == "v3_ma_mg_mm") expect_identical(unique(result$module_statistics$scale_id), "MO")
  }
})

test_that("reference values are converted to the coefficients used in the report", {
  fixture <- main_results_fixture("v3_ma_mg_mm")
  data <- fixture$data
  data$transformations$m_ref <- c(0.25, -0.2)
  data$transformations$sd_ref <- c(1.25, 2)
  data$transformations$response_probability <- c(NA_real_, 0.8)
  result <- summarise_main_test_stats(data, fixture$config, fixture$main_test)

  expect_equal(result$transformations$slope, c(80, 50))
  expect_equal(result$transformations$intercept, c(480, 510 + 50 * stats::qlogis(0.8)))
  expect_equal(result$item_statistics$report_score,
               500 + 50 * (result$item_statistics$logit + stats::qlogis(0.8) + 0.2))

  legacy <- data
  legacy$transformations <- result$transformations
  expect_identical(summarise_main_test_stats(legacy, fixture$config, fixture$main_test), result)

  data$transformations$response_probability <- NULL
  unshifted <- summarise_main_test_stats(data, fixture$config, fixture$main_test)
  expect_equal(unshifted$transformations$intercept, c(480, 510))
  data$transformations$response_probability <- NA
  expect_identical(summarise_main_test_stats(data, fixture$config, fixture$main_test), unshifted)
})

test_that("module statistics distinguish reused items and mixed scale modules", {
  fixture <- main_results_fixture()
  fixture$data$item_statistics$p_correct <- seq_len(nrow(fixture$data$item_statistics)) / 10
  fixture$data$item_statistics$logit <- seq_len(nrow(fixture$data$item_statistics))
  module_tasks <- fixture$main_test$module_tasks
  extra <- module_tasks[module_tasks$module_id == "DH_BM", ]
  module_fields <- c("module_id", "module_label", "module_type", "module_position", "duration_minutes")
  extra[module_fields] <- module_tasks[match("DL_BM", module_tasks$module_id), module_fields]
  extra$task_position <- extra$task_position + 10
  fixture$main_test$module_tasks <- rbind(module_tasks, extra)
  result <- summarise_main_test_stats(fixture$data, fixture$config, fixture$main_test)
  module_items <- main_test_module_items(fixture$main_test)
  for (i in seq_len(nrow(result$module_statistics))) {
    row <- result$module_statistics[i, ]
    ids <- module_items$item_id[module_items$module_id == row$module_id]
    selected <- subset(result$item_statistics, item_id %in% ids & scale_id == row$scale_id)
    expect_equal(row$n_items, nrow(selected))
    expect_equal(row$mean_p_correct, mean(selected$p_correct))
    expect_equal(row$mean_logit, mean(selected$logit))
    expect_equal(c(row$min_report_score, row$max_report_score), range(selected$report_score))
  }
  expect_identical(result$module_statistics$scale_id[result$module_statistics$module_id == "DL_BM"],
                     c("DL", "DH"))
})

test_that("summaries are stable under row and column reordering", {
  fixture <- main_results_fixture()
  expected <- summarise_main_test_stats(fixture$data, fixture$config, fixture$main_test)
  reorder <- function(x) x[rev(seq_len(nrow(x))), rev(names(x)), drop = FALSE]
  fixture$main_test <- lapply(fixture$main_test, reorder)
  fixture$data$item_statistics <- reorder(fixture$data$item_statistics)
  fixture$data$transformations <- reorder(fixture$data$transformations)
  fixture$data$definitions <- rev(fixture$data$definitions)
  expect_identical(summarise_main_test_stats(fixture$data, fixture$config, fixture$main_test), expected)
  expect_identical(example_main_test_stats(fixture$config, fixture$main_test),
                   example_main_test_stats(fixture$config, lapply(fixture$main_test, reorder)))
})

test_that("transformations require exactly both purposes for the used scales", {
  fixture <- main_results_fixture()
  valid <- fixture$data
  check <- function(data) validate_main_test_stats(data, fixture$config, fixture$main_test)
  data <- valid
  data$transformations <- data$transformations[-1L, ]
  expect_error(check(data), "person und item fuer jede")
  data <- valid
  data$transformations <- rbind(data$transformations, data$transformations[1L, ])
  expect_error(check(data), "doppelte Skala-Ziel")
  data <- valid
  data$transformations$target[1L] <- "threshold"
  expect_error(check(data), "nur person und item")
  data <- valid
  data$transformations$scale_id[1L] <- "unknown"
  expect_error(check(data), "unbekannte oder ungenutzte")
  fixture$config$domains <- rbind(fixture$config$domains,
    data.frame(domain_id = "DO", label = "Orthografie", scale_id = "DO"))
  expect_true(check(valid))
  data <- valid
  unused <- data$transformations[1:2, ]
  unused$scale_id <- "DO"
  data$transformations <- rbind(data$transformations, unused)
  expect_error(check(data), "unbekannte oder ungenutzte")
})

test_that("invalid item statistics fail before summarising", {
  fixture <- main_results_fixture()
  valid <- fixture$data
  check <- function(data) validate_main_test_stats(data, fixture$config, fixture$main_test)
  data <- valid
  data$item_statistics <- data$item_statistics[-1L, ]
  expect_error(check(data), "jedes ausgewaehlte Item")
  data <- valid
  data$item_statistics$item_id[1L] <- "unknown"
  expect_error(check(data), "unbekannte IDs")
  data <- valid
  data$item_statistics$item_id[1L] <- data$item_statistics$item_id[2L]
  expect_error(check(data), "Duplikate")
  for (value in list(-0.1, 1.1, Inf, NA_real_, "0.5", 1 + 1i)) {
    data <- valid
    data$item_statistics$p_correct[1L] <- value
    expect_error(check(data), "p_correct")
  }
  data <- valid
  data$item_statistics$p_correct[c(1, 2)] <- c(0, 1)
  expect_true(check(data))
  for (value in list(NA_real_, NaN, Inf, "0", 1 + 1i)) {
    data <- valid
    data$item_statistics$logit[1L] <- value
    expect_error(check(data), "logit")
  }
})

test_that("reference parameters and explanatory metadata are explicit and finite", {
  fixture <- main_results_fixture()
  valid <- fixture$data
  check <- function(data) validate_main_test_stats(data, fixture$config, fixture$main_test)
  for (value in list(0, -1, Inf, NA_real_, "100", 1 + 1i)) {
    data <- valid
    data$transformations$sd_ref[1L] <- value
    expect_error(check(data), "sd_ref")
  }
  for (value in list(NA_real_, Inf, "500", 1 + 1i)) {
    data <- valid
    data$transformations$m_ref[1L] <- value
    expect_error(check(data), "m_ref")
  }
  data <- valid
  data$transformations$sd_ref[1L] <- 1e-310
  expect_error(check(data), "nichtendliche Transformationskoeffizienten")
  item <- which(valid$transformations$target == "item")[1L]
  for (value in list(-0.2, 0, 1, Inf, NaN, "0.625", 1 + 1i)) {
    data <- valid
    data$transformations$response_probability[item] <- value
    expect_error(check(data), "response_probability")
  }
  data <- valid
  data$transformations$response_probability[1L] <- 0.625
  expect_error(check(data), "nur fuer target = 'item'")
  data <- valid
  data$item_statistics$logit[] <- 1e308
  expect_error(check(data), "nichtendliche Berichtswerte")
  for (value in list("", NA_character_, "text\ntext")) {
    data <- valid
    data$transformations$source_label[1L] <- value
    expect_error(check(data), "source_label")
  }
  data <- valid
  data$definitions$population <- NULL
  expect_error(check(data), "definitions erwartet genau")
  data <- valid
  data$definitions$p_correct <- c("one", "two")
  expect_error(check(data), "genau einen Beschreibungstext")
  data <- valid
  data$definitions$logit <- ""
  expect_error(check(data), "definitions.*Zeichenketten")
})

test_that("legacy coefficient tables still require finite valid coefficients", {
  fixture <- main_results_fixture()
  valid <- fixture$data
  valid$transformations <- main_test_transformation_coefficients(valid$transformations)
  check <- function(data) validate_main_test_stats(data, fixture$config, fixture$main_test)
  for (value in list(0, -1, Inf, NA_real_, "100", 1 + 1i)) {
    data <- valid
    data$transformations$slope[1L] <- value
    expect_error(check(data), "slope")
  }
  for (value in list(NA_real_, Inf, "500", 1 + 1i)) {
    data <- valid
    data$transformations$intercept[1L] <- value
    expect_error(check(data), "intercept")
  }
})

test_that("input structure is strict and transformation purposes stay distinct", {
  fixture <- main_results_fixture()
  valid <- fixture$data
  check <- function(data) validate_main_test_stats(data, fixture$config, fixture$main_test)
  expect_error(check(valid[-1L]), "main_test_stats erwartet genau")
  data <- valid
  data$unknown <- TRUE
  expect_error(check(data), "main_test_stats erwartet genau")
  data <- valid
  data$item_statistics$extra <- 1
  expect_error(check(data), "item_statistics muss.*genau")
  data <- valid
  data$item_statistics <- data$item_statistics[FALSE, ]
  expect_error(check(data), "nichtleere Tabelle")
  data <- valid
  data$item_statistics$logit <- as.list(data$item_statistics$logit)
  expect_error(check(data), "eindimensionale Spalten")
  data <- valid
  data$transformations$m_ref <- NULL
  expect_error(check(data), "entweder m_ref und sd_ref")
  data <- valid
  data$transformations$intercept <- 500
  data$transformations$slope <- 100
  expect_error(check(data), "entweder m_ref und sd_ref")
  before <- summarise_main_test_stats(valid, fixture$config, fixture$main_test)
  data <- valid
  data$transformations$m_ref[data$transformations$target == "person"] <- 0.25
  fixture$config$scales$DL$cuts <- fixture$config$scales$DL$cuts + 100
  after <- summarise_main_test_stats(data, fixture$config, fixture$main_test)
  expect_equal(after$transformations$intercept[after$transformations$target == "person"], c(475, 475))
  expect_identical(after$item_statistics, before$item_statistics)
  expect_identical(after$module_statistics, before$module_statistics)
})
