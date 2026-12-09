#' Validate inputs for a complete technical report
#'
#' Validate pilot-study performance, design and sample, along with main-test
#' selection, item statistics and scale transformations. The analysis
#' population is defined by the supplied PV data.
#'
#' @param input A list with `config` and `data`, as returned by [example_report()].
#' @return Invisibly `TRUE`, or an error identifying invalid input.
#' @details `data` requires `pvs`, `design`, `sample`, `main_test`
#'   and `main_test_stats`. Optional `class_counts` and `item_responses`
#'   supplement pilot-study reporting. `config$report$data_origin` is
#'   `"synthetic"` for simulated data or `"observed"` for real results.
#'   Design blocks may additionally contain
#'   logical `is_norming` values without missing entries. This explicit flag
#'   controls norming-block shading; anchor items alone do not imply it.
#'   Optional `config$conventions`, created with [report_conventions()],
#'   supplies thresholds for report text.
#'   Optional `config$editorial`, created with [report_editorial()], supplies
#'   study-specific text values and explicit statements about procedures.
#'   `data$main_test` contains two data frames joined by `task_id`.
#'   `module_tasks` has one row per module and task with `module_id`,
#'   `module_label`, `module_type`, `module_position`, `duration_minutes`,
#'   `task_id`, `task_label`, `task_position` and `domain_id`. For partial
#'   tasks, the optional list column `item_ids` gives the included items in
#'   presentation order. An empty entry uses all items of the task.
#'   `task_items` has one row per item with `task_id`, `item_id` and
#'   `item_position`. Optional `pilot_year` records one year per item or
#'   uses a list column for items piloted in multiple years. Optional
#'   `level_label` supplies the upstream competence-level assignment for each
#'   selected item and enables the corresponding figures.
#'   `data$main_test_stats` contains complete item statistics, scale
#'   transformations and their definitions.
#'   Item statistics contain finite `logit` values and `p_correct` values
#'   between zero and one for every selected item. Supply one `"person"` row
#'   and one `"item"` row in `transformations` per scale used by selected items.
#'   Each row has `scale_id`, `target`, a finite reference mean `m_ref`,
#'   a positive finite reference standard deviation `sd_ref` and a nonempty
#'   `source_label`.
#'   The conversion uses `slope = 100 / sd_ref` and
#'   `intercept = 500 - slope * m_ref`. The optional column
#'   `response_probability` can specify a probability strictly between 0 and 1
#'   for an item row. This adds `slope * qlogis(response_probability)` to its
#'   intercept for dichotomous Rasch difficulties defined at 50 percent.
#'   Use `NA` for rows without a shift, including person rows.
#'   Existing tables with `intercept` and `slope` instead of reference inputs
#'   are also accepted.
#'   `data$sample` has one row per person with `person_id`, `land` and
#'   `class_id`. Optional `participation_status` defaults to `"usable"`;
#'   alternatives are `"only_missing"` and `"technical_failure"`.
#'   Optional columns `age` (years), `gender`, `family_language` and
#'   `altered_conditions` describe the distinct persons in `data$pvs`.
#'   Omitted columns indicate uncollected characteristics. Missing categorical values
#'   form a separate category and remain in percentage denominators.
#'   `altered_conditions_reason` can document actual exclusions for
#'   participants without PVs.
#'   `data$class_counts` supplies `n_requested_classes` and
#'   `n_participating_classes` per `land`. Otherwise the reported class count
#'   comes from distinct state and class pairs among usable participants.
#'   `data$item_responses` supplies `counts` with `item_id` and `n_valid`
#'   for every design item, plus `definition` describing the analysis group,
#'   scoring and missing-value rules. Counts use the analysis population of
#'   the corresponding scale.
#' @seealso [summarise_report_input()], [render_report()]
#' @examples
#' validate_report_input(example_report())
#' @export
validate_report_input <- function(input) {
  validate_leistung_input(input)
  validate_design_data(input$data$design, input$config)
  validate_sample_data(input$data$sample, input)
  validate_main_test_stats(input$data$main_test_stats, input$config, input$data$main_test)
  invisible(TRUE)
}

#' Summarise the implemented technical-report sections
#'
#' Build the common numerical source for editable text, tables and graphics.
#' Totals count distinct persons, items and tasks rather than adding overlapping
#' groups. Values remain unrounded until they are displayed in the report.
#'
#' @inheritParams validate_report_input
#' @return The performance components `descriptives`, `percentages`, `per_pv`,
#'   plus `design`, `sample`, `main_test` and `main_test_stats`. Design includes item
#'   pool counts, blocks, booklets and their slots. Sample includes overall and
#'   state-level participation, characteristics and valid-response summaries
#'   separated by pilot and anchor roles when supplied. Uncollected characteristics
#'   and omitted valid-response summaries are NULL;
#'   percentages for empty populations and undefined sample SDs are NA.
#'   `sample$changed_conditions_participants` is NULL unless editorial input
#'   explicitly documents exclusion for changed conditions; then it contains
#'   the corresponding participation-based frequencies. Ordinary background
#'   characteristics always use the analysis population derived from `data$pvs`.
#'   Mathematical domains in derived summaries follow the canonical order
#'   `MZ`, `MG`, `MS` (or legacy `MM`), `MR`, `MD`.
#'   `main_test` includes distinct overall/domain counts, module counts,
#'   ordered tasks and pilot-wave counts.
#'   Wave counts can overlap; module durations are not added to a test duration.
#'   When supplied, `main_test$item_levels` contains complete competence-level
#'   item counts for `selection` and `modules`, including zero-count levels.
#'   `main_test_stats` includes `item_statistics`,
#'   `module_statistics`, `transformations` and `definitions`.
#'   The returned `transformations` include the affine coefficients
#'   `intercept` and `slope`. Module summaries
#'   contain unweighted item means of `p_correct` and `logit`, and minimum and
#'   maximum item report scores calculated using the supplied item
#'   transformations. Person PV values are never transformed again.
#' @seealso [example_report()], [validate_report_input()]
#' @examples
#' results <- summarise_report_input(example_report())
#' results$design$pool
#' results$sample$characteristics$gender
#' @export
summarise_report_input <- function(input) {
  validate_report_input(input)
  result <- summarise_leistung_input(input)
  presentation_config <- report_presentation_config(input$config)
  result$design <- summarise_design_data(input$data$design, presentation_config)
  result$sample <- summarise_sample_data(input$data$sample, input)
  result$main_test <- summarise_main_test_data(input$data$main_test, presentation_config)
  result$main_test_stats <- summarise_main_test_stats(
    input$data$main_test_stats, presentation_config, input$data$main_test)
  result
}
