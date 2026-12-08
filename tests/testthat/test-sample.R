sample_input_fixture <- function(profile = "v3_de_lesen_zuhoeren") {
  input <- example_report(profile, n_persons = 6L, n_pv = 2L)
  domains <- input$config$domains$domain_id
  input$data$design <- list(items = data.frame(
    item_id = paste0("item_", seq_len(length(domains) * 3L)),
    task_id = paste0("task_", rep(seq_along(domains), each = 3L)),
    domain_id = rep(domains, each = 3L),
    role = rep(c("pilot", "pilot", "anchor"), times = length(domains)),
    stringsAsFactors = FALSE
  ))
  sample_data <- example_sample_data(input)
  input$data[names(sample_data)] <- sample_data
  input
}

test_that("sample totals distinguish participants, analysis persons and scales", {
  input <- sample_input_fixture()
  sample <- input$data$sample
  expect_true(validate_sample_data(sample, input))
  result <- summarise_sample_data(sample, input)
  expect_equal(result$totals$n_participants, 8L)
  expect_equal(result$totals$n_analysis_persons, 6L)
  expect_equal(result$totals$n_not_analysed, 2L)
  expect_equal(result$by_scale$n_analysis_persons, c(6L, 6L))
  expect_equal(sum(result$by_state$n_analysis_persons), 6L)
  expect_equal(sum(result$by_state$participant_percent), 100)
  expect_equal(sum(result$by_state$analysis_percent), 100)
  expect_identical(input$data$pvs, example_report(n_persons = 6L, n_pv = 2L)$data$pvs)
})

test_that("PV membership determines scale-specific limits and distinct persons overall", {
  input <- sample_input_fixture()
  pvs <- input$data$pvs
  ids <- unique(pvs$person_id)
  excluded <- (pvs$scale_id == "DL" & pvs$person_id == ids[1L]) |
    (pvs$scale_id == "DH" & pvs$person_id %in% ids[2:3])
  input$data$pvs <- pvs[!excluded, ]
  sample <- input$data$sample
  input$data$item_responses$counts$n_valid <- rep(c(5L, 4L), each = 3L)

  result <- summarise_sample_data(sample, input)
  expect_equal(result$by_scale$n_analysis_persons, c(5L, 4L))
  expect_equal(result$totals$n_analysis_persons, 6L)
  expect_equal(result$characteristics$age$n, 6L)
  expect_equal(result$response_counts$n_eligible, rep(c(5L, 4L), each = 3L))

  input$data$item_responses$counts$n_valid[4L] <- 5L
  expect_error(validate_sample_data(sample, input), "Nvalid.*zugehoerigen Skala")
})

test_that("requested and participating classes are independent counts", {
  input <- sample_input_fixture()
  result <- summarise_sample_data(input$data$sample, input)
  extra <- result$by_state[result$by_state$label == "Beispielland B", ]
  absent <- result$by_state[result$by_state$label == "Beispielland C", ]
  expect_equal(extra$n_requested_classes, 0)
  expect_equal(extra$n_participating_classes, 1)
  expect_gt(extra$n_participants, 0)
  expect_equal(absent$n_requested_classes, 1)
  expect_equal(absent$n_participating_classes, 0)
  expect_equal(absent$n_participants, 0)
  expect_equal(absent$participant_percent, 0)
})

test_that("classes are derived within each land when no class counts are supplied", {
  input <- sample_input_fixture()
  input$data$class_counts <- NULL
  input$data$sample$class_id <- "Klasse 1"
  result <- summarise_sample_data(input$data$sample, input)
  expect_equal(result$totals$n_participating_classes, 2L)
  expect_true(is.na(result$totals$n_requested_classes))
  expect_equal(result$by_state$n_participating_classes, c(1L, 1L))
})

test_that("item response summaries count each inventory item and include zero", {
  input <- sample_input_fixture()
  input$data$item_responses$counts$n_valid <- c(0, 4, 3, 2, 6, 5)
  result <- summarise_sample_data(input$data$sample, input)
  pilot <- result$responses_overall[result$responses_overall$role == "pilot", ]
  anchor <- result$responses_overall[result$responses_overall$role == "anchor", ]
  expect_equal(pilot$n_items, 4)
  expect_equal(pilot$min, 0)
  expect_equal(pilot$median, 3)
  expect_equal(pilot$max, 6)
  expect_equal(anchor$n_items, 2)
  expect_equal(anchor$median, 4)
  expect_true(all(result$response_counts$n_eligible == 6))

  # Changing a block mapping cannot duplicate the item distribution.
  input$data$design$block_items <- data.frame(block_id = c("a", "b"), item_id = rep("item_1", 2))
  expect_equal(summarise_sample_data(input$data$sample, input)$responses_overall,
               result$responses_overall)
})

test_that("mathematics response limits use its one global analysis scale", {
  input <- sample_input_fixture("v3_ma_mg_mm")
  result <- summarise_sample_data(input$data$sample, input)
  expect_identical(result$by_scale$scale_id, "MO")
  expect_equal(result$totals$n_analysis_persons, 6)
  expect_true(all(result$response_counts$n_eligible == 6))
  expect_setequal(result$responses_by_domain$domain_id, input$config$domains$domain_id)
})

test_that("sample keys, membership and class counts are checked", {
  input <- sample_input_fixture()
  original <- input$data$sample
  expect_error(validate_sample_data(rbind(original, original[1, ]), input), "sample\\$person_id")
  expect_error(validate_sample_data(original[-1, ], input), "Auswertungsstichprobe")
  sample <- original
  sample$class_id[1] <- ""
  expect_error(validate_sample_data(sample, input), "sample\\$class_id")
  sample <- original
  sample$land[1] <- "unknown"
  expect_error(validate_sample_data(sample, input), "alle Laender")
  invalid <- input
  invalid$data$class_counts$n_requested_classes[1] <- NA
  expect_error(validate_sample_data(original, invalid), "n_requested_classes")
  invalid <- input
  invalid$data$class_counts$n_participating_classes[1] <- 0
  expect_error(validate_sample_data(original, invalid), "unterschreitet")
  sample <- original
  sample$person_id <- matrix(rep(sample$person_id, 2L), ncol = 2L)
  expect_error(validate_sample_data(sample, input), "Matrix- oder Listenwerte")
  sample <- original
  sample$gender <- matrix(rep(as.character(sample$gender), 2L), ncol = 2L)
  expect_error(validate_sample_data(sample, input), "Matrix- oder Listenwerte")
})

test_that("optional response counts and their definition are checked together", {
  input <- sample_input_fixture()
  responses <- input$data$item_responses
  sample <- input$data$sample
  input$data$item_responses$counts <- rbind(responses$counts, responses$counts[1, ])
  expect_error(validate_sample_data(sample, input), "counts\\$item_id")
  input$data$item_responses$counts <- responses$counts[-1, ]
  expect_error(validate_sample_data(sample, input), "jedes Inventaritem")
  input$data$item_responses <- responses
  input$data$item_responses$counts$n_valid[1] <- 7
  expect_error(validate_sample_data(sample, input), "Nvalid")
  input$data$item_responses$counts$n_valid[1] <- 0.5
  expect_error(validate_sample_data(sample, input), "ganze Zahlen")
  input$data$item_responses$counts$n_valid[1] <- NA_real_
  expect_error(validate_sample_data(sample, input), "ganze Zahlen")
  input$data$item_responses <- responses
  input$data$item_responses$definition <- ""
  expect_error(validate_sample_data(sample, input), "item_responses\\$definition")
  input$data$item_responses$definition <- NULL
  expect_error(validate_sample_data(sample, input), "counts und definition")
  input$data$item_responses <- NULL
  result <- summarise_sample_data(sample, input)
  expect_null(result$responses_overall)
  expect_null(result$response_definition)
})

test_that("sample examples are deterministic and preserve RNG state", {
  input <- sample_input_fixture()
  set.seed(19)
  before <- .Random.seed
  sample_data <- example_sample_data(input)
  expect_identical(.Random.seed, before)
  expect_identical(sample_data, input$data[names(sample_data)])
})

test_that("composition uses analysis persons once and includes missing categories", {
  input <- sample_input_fixture()
  sample <- input$data$sample
  sample$gender <- c("männlich", "weiblich", "divers", NA,
                     "männlich", "weiblich", "divers", "divers")
  sample$age <- c(8, 9, NA, 8, 9, 10, 40, 50)
  result <- summarise_sample_data(sample, input)$characteristics
  expect_identical(result$gender$category, c("männlich", "weiblich", "divers", "keine Angabe"))
  expect_equal(result$gender$n, c(2, 2, 1, 1))
  expect_equal(result$gender$denominator, rep(6L, 4L))
  expect_equal(result$gender$percent, 100 * c(2, 2, 1, 1) / 6)
  expect_equal(result$age$n, 6)
  expect_equal(result$age$n_valid, 5)
  expect_equal(result$age$n_missing, 1)
  expect_equal(result$age$mean, mean(c(8, 9, 8, 9, 10)))
  expect_equal(result$age$sd, stats::sd(c(8, 9, 8, 9, 10)))
})

test_that("family language by state has explicit denominators and empty-state percentages", {
  input <- sample_input_fixture()
  result <- summarise_sample_data(input$data$sample, input)$characteristics
  by_state <- result$family_language_by_state
  absent <- by_state[by_state$state_id == "Beispielland C", ]
  expect_true(all(absent$n == 0))
  expect_true(all(absent$denominator == 0))
  expect_true(all(is.na(absent$percent)))
  present <- by_state[by_state$state_id != "Beispielland C", ]
  expect_equal(as.numeric(tapply(present$percent, present$state_id, sum)), c(100, 100))
  expect_equal(sum(by_state$n), 6)
})

test_that("not collected is distinct from collected with all missing answers", {
  input <- sample_input_fixture()
  sample <- input$data$sample
  sample$altered_conditions <- NULL
  sample$gender[] <- NA_character_
  sample$age[] <- NA_real_
  result <- summarise_sample_data(sample, input)$characteristics
  expect_null(result$changed_conditions)
  expect_equal(result$gender$percent, c(0, 0, 0, 100))
  expect_equal(result$age$n_valid, 0)
  expect_true(is.na(result$age$mean))
  expect_true(is.na(result$age$sd))
  sample$age[1] <- 8.5
  one_age <- summarise_sample_data(sample, input)$characteristics$age
  expect_equal(one_age$mean, 8.5)
  expect_true(is.na(one_age$sd))
  sample$family_language <- NULL
  result <- summarise_sample_data(sample, input)$characteristics
  expect_null(result$family_language)
  expect_null(result$family_language_by_state)
})

test_that("background codes and missing entries are explicit", {
  input <- sample_input_fixture()
  sample <- input$data$sample
  sample$gender <- as.character(sample$gender)
  sample$gender[1] <- "1"
  expect_error(validate_sample_data(sample, input), "nicht automatisch")
  sample <- input$data$sample
  sample$age[1] <- Inf
  expect_error(validate_sample_data(sample, input), "Altersangaben")
  sample <- input$data$sample
  sample$family_language <- factor(rep("Deutsch", nrow(sample)), levels = c("Deutsch", "keine Angabe"))
  expect_error(validate_sample_data(sample, input), "wird aus NA erzeugt")
  sample <- input$data$sample
  sample$age <- NULL
  expect_null(summarise_sample_data(sample, input)$characteristics$age)
})
