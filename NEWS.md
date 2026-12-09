# eatTechReport (development version)

* Supply reference means and standard deviations in
  `data$main_test_stats$transformations`. The package calculates the
  corresponding affine coefficients and supports an optional Rasch response
  probability for item placement. Existing coefficient tables remain valid.

# eatTechReport 0.0.3

* Use one input structure for complete reports. Remove `scope` and
  `schema_version` from `config`, and remove the `scope` arguments from
  `example_report()` and `edit_report_texts()`. Set `config$report$data_origin`
  to `"synthetic"` for simulated data or `"observed"` for real data.
* Ship complete simulated input objects for German and mathematics. Load
  `bericht-de.rds` or `bericht-ma.rds` from the package's `examples` directory.
  `example_report()` replaces `example_leistung_input()` for simulated inputs.
  The performance helpers check or summarise PV results from a complete
  report input.
* Derive analysis membership and person counts from `data$pvs`. Drop the
  separate `data$population` input. Each supplied person and scale combination
  requires its complete configured PV set.
* Supply one row per person in `data$sample`, with optional participation
  status and background columns. Use `data$class_counts` for class counts by
  state and `data$item_responses` for valid responses by item and their
  definition. Both inputs are optional.
* Build a full report design from an enriched eatPrepTBA unit export with
  `design_from_eatpreptba()`. The adapter uses item and test plan information
  in the export and accepts planned breaks separately. Testlets default to
  blocks. The export can mark norming blocks with `is_norming`.
* Set the item group for supplied coding agreement with
  `report_editorial(reliability_item_set = ...)`. The default covers the
  pilot items excluding anchor items.
* Supply `module_tasks` and `task_items` in `data$main_test`, joined by
  `task_id`. Add optional `level_label` and `pilot_year` columns to `task_items`
  for competence-level figures and pilot-study provenance.
  Supply and retrieve main-test results under `main_test_stats`.
* Remove the target range for item solution proportions from report
  conventions and report prose. Consolidate user guidance in the real-data
  vignette.

# eatTechReport 0.0.2

* Use `booklet_slots_from_design()` to turn an eatPrepTBA design export and a
  table of testlet roles and durations into the ordered positions for each
  test version. The realistic German listening example includes versions with
  two and three blocks.
* Distinguish registrations, participants with usable data and persons included
  in the analysis. An optional `participation_status` field identifies
  registrations with only missing responses or a complete technical failure.
  Supply `condition_exclusions` to report how many participants were excluded
  for substantially altered testing conditions and why.
* Cite the revised 2022 educational standards by subject. For custom analysis
  chapters, `report_editorial()` can now record which items the coding
  agreement covers, the calibration model, the treatment of norming items
  and the software used for recoding and DIF analyses.
* Document an optional study-specific target range for item solution
  proportions via the `p_correct_range` argument of `report_conventions()`.
  The report explains the interpretation of Infit values below 1 and
  how a confidence interval conveys uncertainty in an individual score.
* Identify the competence areas in German main-test task table captions.
  Link performance summaries to the numbered figures, keep pilot-study
  subsections in the text flow and add space after table and figure notes.

# eatTechReport 0.0.1

* Add validated editorial inputs for study-specific text, coding summaries and
  software citations. Show open editorial values without brackets and mark
  them yellow in synthetic reports.
* Derive booklet structure, test duration and distinct main-test task counts
  from the supplied data. Place valid-response counts with the test design.
* Consolidate family-language tables and clarify participation percentages.
  Document exclusions in table notes and support an explicit statement about
  changed test conditions without filtering any input cases.
* Apply 10 pt single spacing to table notes and footnotes as well as figure
  notes. Label the narrow pause column in booklet designs.
* Add the mathematics example profile `v3_ma_mg_ms` with revised domain names
  and order; retain the legacy `v3_ma_mg_mm` profile and `MM` input code.

* Add optional, validated reporting conventions for discrimination, Infit and
  residual-correlation-based linking. Supplied thresholds are highlighted in
  synthetic reports without surrounding brackets; they never trigger
  automatic item selection or modify upstream results.
* Add reproducible, larger synthetic examples with multiple tasks, booklet
  designs and main-test modules. Keep compact examples available for quick
  experimentation and tests.
* Add spacing between bibliography entries while retaining the report's
  paragraph and font conventions.
* Repeat column headings when longer task and booklet matrices span pages.
  Preserve customised header fields when marking simulated title values.

# eatTechReport 0.0.0.9000

* Highlight data- and configuration-derived Word text in yellow for synthetic
  reports, including inline values, table values and cover inputs. Observed
  reports retain their usual presentation. Explicit Quarto value markers keep
  fixed prose separate from dynamic inputs.
* Use 10 pt Arial and single spacing for figure notes while retaining the
  11 pt body-text minimum. Render hyperlinks and cross-references in corporate
  burgundy, including links generated by Word field updates.
* Restore the main-test chapter structure: section 3.1 combines selection,
  modules, item statistics, task matrices and plots; section 3.2 contains
  analysis guidance, the general person transformation and reference mean/SD;
  section 3.3 contains school-feedback recommendations. Display reference
  values derived from the supplied person coefficients instead of separate
  affine person/item formula blocks. The R input and result contracts remain
  unchanged; private editorial source text is not distributed.
* Align the illustrative item transformation with the report's response
  probability of 0.625. User-supplied transformations remain unchanged.

* Repair pkgdown publication within the repository's existing Actions policy;
  use the Pages API for deployment and show main-branch status in badges.
* Reconcile the package overview, function reference, articles and README with
  the current input validation, rendering and return values. Repair the
  standalone example loader after the report code was split into modules.

* Follow the original report figures: compare German modules within each scale;
  show the global mathematics base module separately and compare supplementary
  modules within each focus domain. Use narrow bars, short legends on the right
  and the same corporate colours for each group. Omit extra selection figures
  and in-plot titles, count labels and notes from report output.
* Use Kompetenz in report prose and headings while retaining the existing API
  names. Present competence summaries and percentages with the density plots
  without duplicating them in additional PV tables. Add chapter-based figure
  and table captions, narrative cross-references and separate explanatory notes.
* Display booklet designs as block matrices with narrow blank pause columns
  and explicitly marked norming blocks via optional `blocks$is_norming`.
  Keep timing information in notes rather than inside block cells; retain the
  existing timing data and calculation rules.
* Shade task-matrix columns in corporate colours, use short module headers,
  and show all five mathematics modules together. Task titles are supplied
  through `data$main_test$items$task_label`, consistently for each `task_id`.
* Add a pkgdown workflow that builds and checks pull requests and deploys the
  website from `main` through GitHub Pages, using synthetic examples only.
* Add the opt-in `bericht` scope (schema `0.5.0-draft`) for a complete example
  report through item statistics, transformations, analysis and feedback
  guidance, and references. Its 15 editable public Quarto blocks include five
  new final-chapter blocks. Existing scopes and the default remain unchanged.
* Validate `data$main_test_results` with complete per-item solution proportions
  and logits, separate upstream person/item transformation coefficients per
  scale, and explicit metric and population definitions. Summarise module item
  statistics without transforming person PVs again. Demo coefficients are
  clearly synthetic and must be replaced with approved upstream results.
* Add a task matrix placing module task sequences side by side by task position.
* Add competence-level item-count graphics using supplied assignments and
  shared module axes. `plot_item_levels()` retains the optional overall
  selection view for use outside Word reports.
* Accept optional, complete upstream item-level assignments in
  `data$main_test$item_levels`. Count reused items once overall and once per
  module, and display empty levels explicitly. Synthetic examples include
  illustrative assignments; no item stages are inferred from person PVs/cuts.
* Add the opt-in `haupttest_struktur` scope (schema `0.4.0-draft`) with main-test
  selection, pilot-wave provenance and ordered module contents. Support reused
  items, partial tasks and multiple waves without inflating overall counts.
  Existing scopes and the default remain unchanged.
* Add two editable Quarto blocks for main-test selection and modules, synthetic
  German/mathematics examples, and documentation of the new R input tables.
* Balance visible space above and below table text while preserving Arial 11
  and 1.5 line spacing.
* Add configurable cover authors and a shared affiliation, with visible
  placeholders when unspecified and support for multiple affiliation lines.
* Centre table text vertically, add cell padding and thin horizontal rules
  beneath headers and between data rows, retaining strong outer rules.
* Display minutes as `min`, use umlauts in report text, and report missing
  age information as a percentage of the analysis population.
* Bundle the approved corporate Word template. `render_report()` uses it by
  default with `corporate_template = NULL`; an explicit DOTX or DOCX path remains
  optional. Private source reports, data and editorial text remain local.
* Use Arial at 11 pt or larger, 1.5 line spacing and more space before headings.
  Set heading levels 1–4 to 16/13/12/11 pt, the three-line cover title to 22 pt
  and its subtitle to 18 pt. Reduce the gap between table captions and tables.
* Add strong black outer table rules and spacing between tables and surrounding
  text. Display statistical symbols M, N and SD in italics in tables and plots.
* Revise pilot-study prose and valid-response summaries to follow the established
  technical-report style; use Pilotierungsitems consistently.
* Support optional local Quarto chapters for competence descriptions, study
  administration and analysis, including them in the rendering archive without
  distributing private source texts.
* Extend `example_report()` and Word output with test design and sample sections.
  The default `pilotierung` scope uses schema `0.3.0-draft`; the earlier
  `pilotierung_leistung` scope remains available explicitly.
* Add `validate_report_input()` and `summarise_report_input()` for consistent
  item/task counts, variable booklet designs, participation and analysis
  populations, sample characteristics, and valid item-response counts.
* Include missing categorical answers in percentage denominators and report
  them separately. Keep pilot-item and anchor-item response summaries distinct;
  anchor statistics appear in a separate Word footnote.
* Add five editable Quarto blocks and an article covering the new inputs.
  `edit_report_texts()` now selects the blocks for the requested report scope.
* Allocate table widths explicitly for item pools, booklet positions and sample
  counts so long labels leave enough space for identifiers and numeric headings.
* Add cross-platform R CMD check and Codecov workflows, with additional tests
  for report generation, archived results, and safe recovery after failures.
* Include author ORCIDs and workflow/coverage badges in the documentation.
* Keep internal planning documents locally; user documentation remains in the
  package reference and website articles.
* Provide an installable development package for VERA-3 technical-report drafts.
* Provide reproducible synthetic German and mathematics inputs with 15
  plausible values by default, independent report years, and the agreed
  domain/scale codes.
* Validate complete, unweighted population/PV combinations and calculate
  means, standard deviations, and proficiency-level percentages on the
  reporting scale.
* Plot PV distributions with common smoothing and the same proficiency-level
  percentages returned in the R summaries.
* Render editable Quarto pilot-study sections to Word using the approved
  corporate template, and save a reproducibility snapshot.
  Successful reruns retain the previous output as a backup. With Microsoft Word
  on Windows, update the contents and page-number fields automatically.
* Add function documentation, synthetic website examples, package tests, and
  light/dark logo variants. Private source files, data, and rendered corporate
  documents are excluded from package builds and website examples.
