#' Build report design data from an eatPrepTBA export
#'
#' @param design Complete unit-level data from `eatPrepTBA::get_design(workspace,
#'   units = NULL)` with `booklet_id`, `testlet_no`, `testlet_id` and `unit_key`.
#'   The function reads additional fields from this table when the corresponding
#'   arguments are omitted. Join item metadata and design-plan fields to the
#'   export before using the short form of the call.
#' @param testlets Mapping as in [booklet_slots_from_design()]. When omitted,
#'   `design` supplies `duration_minutes` and optionally `kind`. If `kind` is
#'   absent, all testlets are blocks. Use `"instruction"` or `"pause"` for those
#'   positions in the export. If `block_id` is absent, blocks use `testlet_id`.
#' @param unit_items Data frame with `unit_key` and `item_id` for units in test
#'   blocks. Supply one row per item, or one row with `item_id = NA_character_`
#'   for a unit that has no report items. When omitted, the mapping comes from
#'   `design` or `items` if that table contains `unit_key`.
#' @param items Data frame with `item_id`, `task_id`, `domain_id` and `role`.
#'   When omitted, these fields are taken from the item rows of `design`.
#'   For a report with a single domain, an absent `domain_id` uses that domain.
#' @param blocks Data frame with `block_id`, `label`, `module` and optional
#'   logical `is_norming`. When omitted, the blocks are read from the testlet
#'   mapping. Labels use `block_label` or `testlet_label` from `design` and fall
#'   back to the block ID. Supply `module` in `design` for a modularized design.
#'   The default `"none"` describes an unmodularized design. Set the logical
#'   `is_norming` column of `design` to `TRUE` for each norming block and `FALSE`
#'   for other blocks. When absent, the report marks no blocks as norming.
#' @param booklets Data frame with planned `booklet_id` and `design_id` pairs.
#'   When omitted, booklet IDs come from `design`. If `design_id` is absent, a
#'   single supplied rule applies to all booklets. Without a supplied rule, this
#'   is a single design with ID `"pilot"`.
#' @param design_rules Data frame with `design_id`, `label`, `assignment_unit`
#'   and `assignment_description`. When omitted, the corresponding columns
#'   in `design` supply the rules. Use `design_label` for the label, which
#'   defaults to `"Pilotierung"` for a single design or to each design ID.
#' @param config Report configuration with `domains` used to validate item domains.
#' @param pauses Optional data frame with `booklet_id`, `after_testlet_no` and
#'   `duration_minutes` for planned pauses outside the export. Positions refer
#'   to the original testlet numbers within each booklet.
#' @details Use the study plan to add any planned positions or booklets absent
#'   from the export, including booklets not assigned to a testtaker. Testlet
#'   positions must run consecutively from one within each booklet. Additional
#'   columns such as testtaker identifiers are ignored. Planned durations,
#'   item roles and the allocation procedure require explicit study metadata.
#'   Every occurrence of a block must contain the same nonempty set of report
#'   items. Repeated
#'   assignments of the same block and item produce one row. Units in pauses and
#'   instructions do not require an item mapping.
#' @return A validated list for `input$data$design` with `items`, `blocks`,
#'   `block_items`, `booklets`, `booklet_slots` and `design_rules`.
#' @seealso [booklet_slots_from_design()], [validate_report_input()]
#' @examples
#' export <- data.frame(booklet_id = "V1", testlet_id = c("T1", "T2"),
#'   testlet_no = 1:2, unit_key = c("U1", "U2"),
#'   item_id = c("I1", "I2"), task_id = c("A1", "A2"),
#'   domain_id = c("DL", "DH"), role = c("pilot", "anchor"),
#'   duration_minutes = 15, assignment_unit = "person",
#'   assignment_description = "Zuteilung nach Testplan.")
#' # With no kind or block_id columns, each testlet is a block with its own ID.
#' export$is_norming <- export$testlet_id %in% "T2"
#' pauses <- data.frame(booklet_id = "V1", after_testlet_no = 1L,
#'   duration_minutes = 5)
#' design_from_eatpreptba(export, config = example_report()$config, pauses = pauses)
#' @export
design_from_eatpreptba <- function(design, testlets = NULL, unit_items = NULL,
                                    items = NULL, blocks = NULL, booklets = NULL,
                                    design_rules = NULL, config, pauses = NULL) {
  if (!is.data.frame(design) || !nrow(design) || anyDuplicated(names(design))) {
    stop("design braucht eine nichtleere Tabelle mit eindeutigen Spaltennamen.", call. = FALSE)
  }
  if (!"unit_key" %in% names(design) || !is.character(design$unit_key) ||
      !is.null(dim(design$unit_key))) {
    stop("design braucht eine Zeichenspalte unit_key.", call. = FALSE)
  }
  design <- as.data.frame(design)
  domains <- if (is.list(config) && is.data.frame(config$domains)) config$domains$domain_id
  needed <- c(
    "booklet_id", "testlet_no", "testlet_id",
    if (is.null(testlets)) "duration_minutes",
    if (is.null(items) || (is.null(unit_items) && !"unit_key" %in% names(items))) "item_id",
    if (is.null(items)) c("task_id", "role", if (length(domains) != 1L) "domain_id"),
    if (is.null(design_rules)) c("assignment_unit", "assignment_description")
  )
  missing_fields <- setdiff(needed, names(design))
  if (length(missing_fields)) {
    stop("Im Designexport fehlen: ", paste(missing_fields, collapse = ", "),
         ". Itemfelder aus den Itemmetadaten und Planungsfelder aus dem Testplan ",
         "ergaenzen oder die zugehoerigen Argumenttabellen uebergeben.", call. = FALSE)
  }
  if (is.null(testlets)) {
    kind <- design[["kind"]]
    if (is.null(kind)) kind <- rep("block", nrow(design))
    block_id <- design[["block_id"]]
    if (is.null(block_id)) block_id <- ifelse(kind == "block", design$testlet_id, NA_character_)
    testlets <- unique(data.frame(booklet_id = design$booklet_id, testlet_id = design$testlet_id,
                                  kind = kind, block_id = block_id,
                                  duration_minutes = design$duration_minutes))
  }
  booklet_slots <- booklet_slots_from_design(design, testlets)

  positions <- split(booklet_slots$position, booklet_slots$booklet_id)
  missing_positions <- vapply(positions, function(x) any(x != seq_along(x)), logical(1))
  if (any(missing_positions)) {
    stop("Fehlende Testlet-Positionen in Testversion ",
         names(missing_positions)[which(missing_positions)[1L]], ".", call. = FALSE)
  }
  testlet_keys <- intersect(c("booklet_id", "testlet_id"), names(testlets))
  planned_testlets <- unique(as.data.frame(testlets)[testlet_keys])
  exported_testlets <- unique(as.data.frame(design)[testlet_keys])
  if (nrow(merge(planned_testlets, exported_testlets, by = testlet_keys)) < nrow(planned_testlets)) {
    stop("design enthaelt nicht alle Testlets aus testlets.", call. = FALSE)
  }

  units <- unique(design[c("booklet_id", "testlet_no", "unit_key")])
  slots <- booklet_slots[booklet_slots$kind == "block", c("booklet_id", "position", "block_id")]
  slots$slot_index <- seq_len(nrow(slots))
  block_units <- merge(units, slots, by.x = c("booklet_id", "testlet_no"),
                       by.y = c("booklet_id", "position"), sort = FALSE)
  block_units <- unique(block_units[c("slot_index", "block_id", "unit_key")])
  check_ids <- function(x, field) {
    if (!is.character(x) || !is.null(dim(x)) || anyNA(x) ||
        any(!nzchar(trimws(x))) || any(grepl("[[:cntrl:]]", x))) {
      stop(field, " braucht nichtleere Zeichenketten ohne Fehlwerte oder Steuerzeichen.",
           call. = FALSE)
    }
  }
  check_ids(block_units$unit_key, "design$unit_key in Testbloecken")

  links_from_export <- NULL
  if (is.null(blocks) || is.null(items) || is.null(unit_items)) {
    slot_key <- paste(slots$booklet_id, slots$position, sep = "\r")
    export_key <- paste(design$booklet_id, as.integer(design$testlet_no), sep = "\r")
    slot_index <- match(export_key, slot_key)
    block_rows <- design[!is.na(slot_index), , drop = FALSE]
    block_rows$block_id <- slots$block_id[slot_index[!is.na(slot_index)]]
  }
  if (is.null(blocks)) blocks <- blocks_from_eatpreptba_rows(block_rows)
  if (is.null(unit_items)) {
    item_source <- if ("item_id" %in% names(block_rows)) block_rows else items
    unit_items <- unique(as.data.frame(item_source)[c("unit_key", "item_id")])
    # A variable-level export can contain both scored and unscored variables.
    scored <- !is.na(unit_items$item_id)
    unit_items <- unit_items[scored | !unit_items$unit_key %in% unit_items$unit_key[scored], ]
    if ("item_id" %in% names(block_rows)) {
      # Keep the item set at each position when the export supplies it.
      links_from_export <- data.frame(slot_index = slot_index[!is.na(slot_index)],
                                      block_id = block_rows$block_id, item_id = block_rows$item_id)
      links_from_export <- links_from_export[!is.na(links_from_export$item_id), ]
    }
  }
  if (is.null(items)) {
    if (!"domain_id" %in% names(block_rows)) block_rows$domain_id <- domains
    fields <- c("item_id", "task_id", "domain_id", "role")
    items <- unique(block_rows[!is.na(block_rows$item_id), fields, drop = FALSE])
    rownames(items) <- NULL
  } else if (is.data.frame(items) && "unit_key" %in% names(items)) {
    items$unit_key <- NULL
  }

  if (!is.data.frame(unit_items) || anyDuplicated(names(unit_items)) ||
      !all(c("unit_key", "item_id") %in% names(unit_items))) {
    stop("unit_items braucht eine Tabelle mit unit_key und item_id.", call. = FALSE)
  }
  check_ids(unit_items$unit_key, "unit_items$unit_key")
  if (!is.character(unit_items$item_id) || !is.null(dim(unit_items$item_id))) {
    stop("unit_items$item_id braucht eine Zeichenspalte.", call. = FALSE)
  }
  has_item <- !is.na(unit_items$item_id)
  check_ids(unit_items$item_id[has_item], "unit_items$item_id")
  ambiguous <- intersect(unit_items$unit_key[has_item], unit_items$unit_key[!has_item])
  if (length(ambiguous)) {
    stop("Widerspruechliche Item-Zuordnung fuer Unit ", ambiguous[1L], ".", call. = FALSE)
  }
  missing_units <- setdiff(block_units$unit_key, unit_items$unit_key)
  if (length(missing_units)) {
    stop("Item-Zuordnung fehlt fuer Unit ", missing_units[1L],
         ". Fuer Units ohne Berichtsitems item_id = NA_character_ angeben.", call. = FALSE)
  }

  if (is.null(links_from_export)) {
    mapped_items <- unique(as.data.frame(unit_items)[has_item, c("unit_key", "item_id")])
    links <- merge(block_units, mapped_items, by = "unit_key", sort = FALSE)
  } else {
    links <- links_from_export
  }
  links <- unique(links[c("slot_index", "block_id", "item_id")])
  items_by_slot <- split(links$item_id, factor(links$slot_index, levels = slots$slot_index))
  empty_slots <- which(lengths(items_by_slot) == 0L)
  if (length(empty_slots)) {
    i <- empty_slots[1L]
    stop("Block ", slots$block_id[i], " in Testversion ", slots$booklet_id[i],
         " an Position ", slots$position[i], " hat keine Berichtsitems.", call. = FALSE)
  }
  for (block_id in unique(slots$block_id)) {
    item_sets <- items_by_slot[slots$block_id == block_id]
    if (!all(vapply(item_sets[-1L], setequal, logical(1), y = item_sets[[1L]]))) {
      stop("Block ", block_id, " enthaelt je nach Testversion oder Position verschiedene Berichtsitems.",
           call. = FALSE)
    }
  }
  block_items <- unique(links[c("block_id", "item_id")])
  block_items <- block_items[order(block_items$block_id, block_items$item_id, method = "radix"), ]
  rownames(block_items) <- NULL

  if (is.null(booklets) || is.null(design_rules)) {
    design_id <- design[["design_id"]]
    if (is.null(design_id)) {
      if (!is.null(booklets)) {
        design_id <- booklets$design_id[match(design$booklet_id, booklets$booklet_id)]
      } else if (is.null(design_rules)) {
        design_id <- "pilot"
      } else if (is.data.frame(design_rules) && nrow(design_rules) == 1L &&
                 "design_id" %in% names(design_rules)) {
        design_id <- design_rules$design_id
      } else {
        stop("Bei mehreren Zuteilungsregeln design_id je Testversion angeben.", call. = FALSE)
      }
    }
    if (is.null(booklets)) {
      booklets <- unique(data.frame(booklet_id = design$booklet_id, design_id = design_id))
      rownames(booklets) <- NULL
    }
    if (is.null(design_rules)) {
      label <- design[["design_label"]]
      if (is.null(label)) label <- if (length(unique(design_id)) == 1L) "Pilotierung" else design_id
      design_rules <- unique(data.frame(design_id = design_id, label = label,
                                       assignment_unit = design$assignment_unit,
                                       assignment_description = design$assignment_description))
      rownames(design_rules) <- NULL
    }
  }
  booklet_slots <- add_design_pauses(booklet_slots, pauses)
  result <- list(items = items, blocks = blocks, block_items = block_items,
                 booklets = booklets, booklet_slots = booklet_slots, design_rules = design_rules)
  validate_design_data(result, config)
  result
}

blocks_from_eatpreptba_rows <- function(rows) {
  module <- rows[["module"]]
  if (is.null(module)) module <- "none"
  label <- rows[["block_label"]]
  if (is.null(label)) label <- rows[["testlet_label"]]
  if (is.null(label)) label <- rows$block_id
  if (!is.character(label) || !is.null(dim(label))) {
    stop("Blockbeschriftungen im Designexport muessen Zeichenketten sein.", call. = FALSE)
  }
  labels <- unique(data.frame(block_id = rows$block_id, label = label))
  labels <- labels[!is.na(labels$label) & nzchar(trimws(labels$label)), , drop = FALSE]
  if (anyDuplicated(labels$block_id)) {
    stop("Unterschiedliche Blockbeschriftungen im Designexport. Spalte block_label ergaenzen.",
         call. = FALSE)
  }
  block_labels <- labels$label[match(rows$block_id, labels$block_id)]
  missing_labels <- is.na(block_labels)
  block_labels[missing_labels] <- rows$block_id[missing_labels]
  blocks <- data.frame(block_id = rows$block_id, label = block_labels, module = module)
  if ("is_norming" %in% names(rows)) blocks$is_norming <- rows$is_norming
  result <- unique(blocks)
  rownames(result) <- NULL
  result
}
