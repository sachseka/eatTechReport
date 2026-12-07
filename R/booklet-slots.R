#' Convert an eatPrepTBA design table to report positions
#'
#' @param design A data frame returned by `eatPrepTBA::get_design()`. Only
#'   `booklet_id`, `testlet_no` and `testlet_id` are used. Select the complete
#'   unit-level export (`units = NULL`) to include pauses and instructions
#'   without coding variables.
#' @param testlets A data frame mapping each `testlet_id` to `kind`
#'   (`"block"`, `"pause"` or `"instruction"`), `block_id` and
#'   `duration_minutes`. For version-specific mappings, also supply
#'   `booklet_id` on every row. Non-block positions have `block_id = NA_character_`.
#'   Supply planned durations in minutes, including explicit zeros where applicable.
#'
#' @details Each supplied testlet position is counted once across testtakers,
#'   units and variables. A position with missing identifiers or conflicting
#'   testlets, or a testlet without an unambiguous mapping, raises an error.
#'   Pass an export containing all planned versions and positions. In particular,
#'   versions without assigned testtakers and testlets without exported units
#'   may be absent from the source table.
#'
#' @return A data frame for `data$design$booklet_slots` with `booklet_id`,
#'   `position`, `kind`, `block_id` and `duration_minutes`, sorted by version
#'   and position. Person, unit and variable columns are not retained.
#' @examples
#' design <- data.frame(booklet_id = "V1", testlet_id = c("A", "P", "B"),
#'                      testlet_no = 1:3)
#' testlets <- data.frame(testlet_id = c("A", "P", "B"),
#'                        kind = c("block", "pause", "block"),
#'                        block_id = c("B1", NA, "B2"),
#'                        duration_minutes = c(15, 5, 15))
#' booklet_slots_from_design(design, testlets)
#' @export
booklet_slots_from_design <- function(design, testlets) {
  select_fields <- function(table, fields, label) {
    if (!is.data.frame(table) || !nrow(table) || anyDuplicated(names(table)) ||
        !all(fields %in% names(table))) {
      stop(label, " erwartet eine nichtleere Tabelle mit: ",
           paste(fields, collapse = ", "), ".", call. = FALSE)
    }
    columns <- lapply(fields, function(field) table[[field]])
    if (any(vapply(columns, function(x) !is.atomic(x) || !is.null(dim(x)), logical(1)))) {
      stop(label, " braucht eindimensionale Spalten.", call. = FALSE)
    }
    names(columns) <- fields
    unique(as.data.frame(columns, stringsAsFactors = FALSE))
  }
  check_ids <- function(x, label) {
    if (!is.character(x) || anyNA(x) || any(!nzchar(trimws(x))) ||
        any(grepl("[[:cntrl:]]", x))) {
      stop(label, " braucht explizite, nichtleere IDs ohne Steuerzeichen.", call. = FALSE)
    }
  }
  positions <- select_fields(design, c("booklet_id", "testlet_no", "testlet_id"), "design")
  check_ids(positions$booklet_id, "design$booklet_id")
  check_ids(positions$testlet_id, "design$testlet_id")
  index <- positions$testlet_no
  if (!is.numeric(index) || any(!is.finite(index)) ||
      any(index < 1 | index > .Machine$integer.max | index != floor(index))) {
    stop("design$testlet_no braucht positive ganze Positionsnummern.", call. = FALSE)
  }
  conflict <- duplicated(positions[c("booklet_id", "testlet_no")])
  if (any(conflict)) {
    i <- which(conflict)[1L]
    stop("Widerspruechliche Testlets in Testversion ", positions$booklet_id[i],
         " an Position ", index[i], ".", call. = FALSE)
  }
  keys <- if ("booklet_id" %in% names(testlets)) c("booklet_id", "testlet_id") else "testlet_id"
  fields <- c("kind", "block_id", "duration_minutes")
  mapping <- select_fields(testlets, c(keys, fields), "testlets")
  for (key in keys) check_ids(mapping[[key]], paste0("testlets$", key))
  if (anyDuplicated(mapping[keys])) {
    stop("Widerspruechliche Zuordnung in testlets fuer denselben Schluessel.", call. = FALSE)
  }
  if (!is.character(mapping$kind) ||
      !all(mapping$kind %in% c("block", "pause", "instruction"))) {
    stop("testlets$kind erwartet block, pause oder instruction.", call. = FALSE)
  }
  blocks <- mapping$kind == "block"
  check_ids(mapping$block_id[blocks], "testlets$block_id")
  if (any(!is.na(mapping$block_id[!blocks]))) {
    stop("Pausen und Instruktionen brauchen block_id = NA_character_.", call. = FALSE)
  }
  minutes <- mapping$duration_minutes
  if (!is.numeric(minutes) || any(!is.finite(minutes) | minutes < 0)) {
    stop("testlets$duration_minutes braucht endliche, nichtnegative Minuten.", call. = FALSE)
  }
  slots <- merge(positions, mapping, by = keys, all.x = TRUE, sort = FALSE)
  if (anyNA(slots$kind)) {
    i <- which(is.na(slots$kind))[1L]
    stop("Zuordnung fehlt fuer Testlet ", slots$testlet_id[i], " in Testversion ",
         slots$booklet_id[i], ".", call. = FALSE)
  }
  if (!all(slots$booklet_id %in% slots$booklet_id[slots$kind == "block"])) {
    stop("Jede Testversion braucht mindestens einen Testblock.", call. = FALSE)
  }
  slots$position <- as.integer(slots$testlet_no)
  slots <- slots[order(slots$booklet_id, slots$position),
                 c("booklet_id", "position", fields), drop = FALSE]
  rownames(slots) <- NULL
  slots
}
