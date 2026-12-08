test_that("larger examples are opt-in and respect explicit population sizes", {
  expect_identical(example_report(size = "small"), example_report())
  large <- example_report(size = "realistic")
  expect_equal(length(unique(large$data$pvs$person_id)), 2400L)
  expect_equal(nrow(large$data$pvs), 2400L * 15L * 2L)
  small_population <- example_report(size = "realistic", n_persons = 2L, n_pv = 1L)
  expect_true(validate_report_input(small_population))
  expect_equal(length(unique(small_population$data$pvs$person_id)), 2L)
  expect_gt(nrow(small_population$data$design$items), 200L)
  expect_error(example_report(size = "unknown"), "arg")
})

test_that("study-sized synthetic designs have coherent exposure and module counts", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_mm")) {
    input <- example_report(profile, size = "realistic")
    expect_true(validate_report_input(input))
    expect_equal(length(unique(input$data$pvs$person_id)), 2400L)
    design <- input$data$design
    expect_gt(nrow(design$items), 200L)
    expect_gte(nrow(design$booklets), 20L)
    expect_true(any(design$blocks$is_norming))
    expect_gt(nrow(design$booklet_slots), nrow(design$blocks))
    exposed <- example_realistic_exposures(input)
    counts <- input$data$item_responses$counts$n_valid
    expect_true(all(counts <= exposed))
    expect_true(all(exposed < 2400L))
    expect_true(all(exposed > 0L))
    expect_true(any(counts < exposed))
    expect_gte(sum(input$data$class_counts$n_participating_classes), 100L)
    expect_equal(nrow(input$data$class_counts), 7L)
    expect_gt(nrow(input$data$sample), 2400L)
    expect_true(anyNA(input$data$sample$age))
    main <- input$data$main_test
    expect_named(main, c("module_tasks", "task_items"))
    n_main_items <- nrow(main$task_items)
    expect_gte(n_main_items, 70L)
    n_module_items <- sum(table(main$task_items$task_id)[main$module_tasks$task_id])
    expect_gt(n_module_items, n_main_items)
    current <- vapply(main$task_items$pilot_year,
                      function(years) input$config$report$pilot_year %in% years, logical(1))
    expect_true(all(main$task_items$item_id[current] %in% design$items$item_id))
    expect_true(any(!main$task_items$item_id %in% design$items$item_id))
    summary <- summarise_report_input(input)
    expect_equal(sum(summary$main_test$item_levels$selection$n_items), n_main_items)
    expect_equal(sum(summary$main_test$item_levels$modules$n_items), n_module_items)
    # The example supplies assignments that agree with its artificial scores;
    # the report still consumes these assignments without deriving real ones.
    scores <- summary$main_test_stats$item_statistics
    for (scale in unique(scores$scale_id)) {
      selected <- scores[scores$scale_id == scale, ]
      expected <- input$config$scales[[scale]]$level_labels[
        findInterval(selected$report_score, input$config$scales[[scale]]$cuts) + 1L]
      expect_identical(main$task_items$level_label[match(selected$item_id, main$task_items$item_id)], expected)
    }
  }
})

test_that("larger example generation is deterministic and preserves caller RNG state", {
  set.seed(123)
  before <- .Random.seed
  first <- example_report(size = "realistic", n_persons = 120L, seed = 19L)
  expect_identical(.Random.seed, before)
  expect_identical(first, example_report(size = "realistic", n_persons = 120L, seed = 19L))
  second <- example_report(size = "realistic", n_persons = 120L, seed = 20L)
  expect_false(identical(first$data$sample$age, second$data$sample$age))
  expect_false(identical(first$data$main_test_stats$item_statistics, second$data$main_test_stats$item_statistics))
  expect_identical(.Random.seed, before)
})
