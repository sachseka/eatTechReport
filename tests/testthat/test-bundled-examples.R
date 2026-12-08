test_that("distributed examples are complete synthetic reports", {
  for (subject in c("de", "ma")) {
    path <- system.file("examples", paste0("bericht-", subject, ".rds"),
                        package = "eatTechReport", mustWork = TRUE)
    input <- readRDS(path)

    expect_true(validate_report_input(input))
    expect_identical(input$config$report$subject, subject)
    expect_identical(input$config$report$data_origin, "synthetic")
    expect_setequal(names(input$data),
                    c("pvs", "design", "sample", "main_test", "main_test_stats",
                      "class_counts", "item_responses"))
    expect_s3_class(input$data$sample, "data.frame")
    expect_true(all(c("person_id", "land", "class_id") %in% names(input$data$sample)))
    expect_named(input$data$main_test, c("module_tasks", "task_items"))
    expect_s3_class(input$data$main_test$module_tasks, "data.frame")
    expect_s3_class(input$data$main_test$task_items, "data.frame")
    expect_false(any(c("scope", "schema_version") %in% names(input$config)))
  }
})
