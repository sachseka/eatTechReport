# Presentation helpers used by the editable pilot-study text blocks. Values are
# formatted only here; the result tables retain their original precision.
study_number <- function(value, digits = 1L) {
  out <- rep("\u2014", length(value))
  available <- is.finite(value)
  out[available] <- formatC(value[available], format = "f", digits = digits,
                            decimal.mark = ",")
  out
}

study_table_markdown <- function(data, align = NULL, widths = NULL, config = NULL,
                                 dynamic_headers = integer(),
                                 dynamic_columns = seq_len(ncol(data))) {
  if (is.null(align)) align <- vapply(data, function(value) if (is.numeric(value)) "r" else "l", character(1))
  if (length(align) == 1L) align <- rep(align, ncol(data))
  if (!is.null(widths) && (!is.numeric(widths) || length(widths) != ncol(data) ||
                           any(!is.finite(widths) | widths <= 0))) {
    stop("widths muss je Spalte eine positive endliche Zahl enthalten.", call. = FALSE)
  }
  if (!is.numeric(dynamic_columns) || anyNA(dynamic_columns) ||
      any(dynamic_columns != floor(dynamic_columns) |
            dynamic_columns < 1L | dynamic_columns > ncol(data))) {
    stop("dynamic_columns muss gueltige Spaltennummern enthalten.", call. = FALSE)
  }
  data[] <- lapply(seq_along(data), function(j) {
    value <- data[[j]]
    value <- as.character(value)
    value[is.na(value)] <- "\u2014"
    report_text_value(value, if (j %in% dynamic_columns) config else NULL)
  })
  names(data) <- report_markdown_text(names(data))
  names(data) <- gsub("\\b(N|M|SD)\\b", "*\\1*", names(data), perl = TRUE)
  if (length(dynamic_headers)) {
    if (!is.numeric(dynamic_headers) || anyNA(dynamic_headers) ||
        any(dynamic_headers != floor(dynamic_headers) |
              dynamic_headers < 1L | dynamic_headers > ncol(data))) {
      stop("dynamic_headers muss gueltige Spaltennummern enthalten.", call. = FALSE)
    }
    names(data)[dynamic_headers] <- report_text_value(names(data)[dynamic_headers],
                                                     config, markdown = TRUE)
  }
  table <- knitr::kable(data, format = "pipe", align = align, row.names = FALSE)
  if (!is.null(widths)) {
    # Pandoc uses separator lengths as relative widths for wide pipe tables.
    # Explicit widths prevent long labels from squeezing count/ID columns.
    sizes <- pmax(3L, round(100 * widths / sum(widths)))
    separators <- vapply(seq_along(sizes), function(i) {
      colons <- if (align[i] == "c") 2L else 1L
      paste0(if (align[i] %in% c("l", "c")) ":" else "",
             strrep("-", sizes[i] - colons),
             if (align[i] %in% c("r", "c")) ":" else "")
    }, character(1))
    table[2L] <- paste0("|", paste(separators, collapse = "|"), "|")
  }
  paste(c("", table, "", ""), collapse = "\n")
}

# Display actual blocks in booklet order. Slot positions remain identifiers in
# the input; instructions and pauses do not increment the displayed block number.
# A shared blank column after a given block keeps pauses aligned across rows,
# including when instruction slots differ between booklets.
study_design_tables <- function(design, max_positions = 6L) {
  if (length(max_positions) != 1L || !is.numeric(max_positions) ||
      !is.finite(max_positions) || max_positions < 1 ||
      max_positions != floor(max_positions)) {
    stop("max_positions muss eine positive ganze Zahl sein.", call. = FALSE)
  }
  lapply(seq_len(nrow(design$design_rules)), function(i) {
    rule <- design$design_rules[i, , drop = FALSE]
    slots <- design$slots[design$slots$design_id == rule$design_id, , drop = FALSE]
    booklets <- design$booklets[design$booklets$design_id == rule$design_id, , drop = FALSE]
    slots <- slots[order(match(slots$booklet_id, booklets$booklet_id), slots$position), , drop = FALSE]
    if (!"is_norming" %in% names(slots)) slots$is_norming <- FALSE
    slots$block_number <- stats::ave(as.integer(slots$kind == "block"), slots$booklet_id, FUN = cumsum)
    blocks <- slots[slots$kind == "block", , drop = FALSE]
    pauses <- sort(unique(slots$block_number[slots$kind == "pause"]))
    numbers <- seq_len(max(blocks$block_number))
    groups <- split(numbers, ceiling(seq_along(numbers) / max_positions))
    parts <- lapply(groups, function(block_group) {
      table <- data.frame("Testversion" = booklets$booklet_id, check.names = FALSE)
      norming <- list(rep(FALSE, nrow(booklets)))
      pause_columns <- integer()
      add_pause <- function() {
        table[[ncol(table) + 1L]] <<- rep("", nrow(booklets))
        names(table)[ncol(table)] <<- ""
        norming[[length(norming) + 1L]] <<- rep(FALSE, nrow(booklets))
        pause_columns <<- c(pause_columns, ncol(table))
      }
      if (min(block_group) == 1L && 0L %in% pauses) add_pause()
      for (number in block_group) {
        at_position <- blocks[blocks$block_number == number, , drop = FALSE]
        index <- match(booklets$booklet_id, at_position$booklet_id)
        cell <- rep("\u2014", nrow(booklets))
        present <- !is.na(index)
        cell[present] <- at_position$block_label[index[present]]
        table[[paste("Block", number)]] <- cell
        highlighted <- rep(FALSE, nrow(booklets))
        highlighted[present] <- at_position$is_norming[index[present]]
        norming[[length(norming) + 1L]] <- highlighted
        if (number %in% pauses) add_pause()
      }
      names(table)[pause_columns] <- ""
      attr(table, "design_norming") <- do.call(cbind, norming)
      attr(table, "design_pause_columns") <- pause_columns
      attr(table, "design_block_numbers") <- block_group
      table
    })
    list(rule = rule, parts = parts, booklets = booklets, slots = slots)
  })
}

# Owned character styles survive the Pandoc-to-Word conversion and allow a
# narrowly scoped finaliser to shade cells and set a genuinely narrow pause
# column. Data labels are escaped before adding these fixed style attributes.
study_design_table_markdown <- function(data) {
  norming <- attr(data, "design_norming")
  pauses <- attr(data, "design_pause_columns")
  if (is.null(norming)) norming <- matrix(FALSE, nrow(data), ncol(data))
  if (!is.logical(norming) || anyNA(norming) ||
      !identical(dim(norming), dim(data))) {
    stop("design_norming muss eine logische Markierung je Tabellenzelle enthalten.", call. = FALSE)
  }
  if (is.null(pauses)) pauses <- integer()
  if (!is.numeric(pauses) || anyNA(pauses) || any(!is.finite(pauses)) ||
      any(pauses != floor(pauses) | pauses <= 1 | pauses > ncol(data))) {
    stop("design_pause_columns muss gueltige Pausenspalten enthalten.", call. = FALSE)
  }
  span <- function(value, style) paste0("[", report_markdown_text(value),
                                       "]{custom-style=\"", style, "\"}")
  for (j in seq_len(ncol(data))) {
    if (j %in% pauses) {
      data[[j]] <- span(rep("\u00a0", nrow(data)), "EatDesignPause")
    } else {
      values <- as.character(data[[j]])
      values[is.na(values)] <- "\u2014"
      styles <- ifelse(norming[, j], "EatDesignNorming",
                       if (j == 1L) "EatDesignBooklet" else "EatDesignBlock")
      data[[j]] <- span(values, styles)
    }
  }
  headers <- names(data)
  headers[pauses] <- "Pause"
  names(data) <- span(headers, ifelse(seq_len(ncol(data)) %in% pauses,
                                     "EatDesignPauseHeader", "EatDesignHeader"))
  paste(c("", knitr::kable(data, format = "pipe", align = "c", row.names = FALSE), "", ""),
         collapse = "\n")
}

# Times remain visible below the design, without repeating every duration in
# every block cell or adding a second table. Unequal times remain identified by
# booklet; missing pauses are not silently presented as pauses for every row.
study_design_timing_note <- function(part, config = NULL) {
  slots <- part$slots
  ids <- part$booklets$booklet_id
  value <- function(x) if (is.null(config)) as.character(x) else report_text_value(x, config)
  categories <- list()
  if (all(slots$module[slots$kind == "block"] %in% c("base", "supplement"))) {
    categories <- list(Basismodule = slots$kind == "block" & slots$module %in% "base",
                       "Erg\u00e4nzungsmodule" = slots$kind == "block" & slots$module %in% "supplement")
  } else categories <- list(Bearbeitungszeit = slots$kind == "block")
  categories$Pause <- slots$kind == "pause"
  categories$Instruktion <- slots$kind == "instruction"
  parts <- lapply(names(categories), function(label) {
    selected <- categories[[label]]
    if (!any(selected)) return(NULL)
    values <- vapply(ids, function(id) {
      sum(slots$duration_minutes[selected & slots$booklet_id == id])
    }, numeric(1))
    number <- function(x) value(study_number(x, if (all(x == floor(x))) 0L else 1L))
    if (length(unique(values)) == 1L) {
      paste0(label, ": ", number(values[1L]), "\u00a0min")
    } else paste0(label, ": ", paste0(value(ids), " ", number(values),
                                      "\u00a0min", collapse = ", "))
  })
  paste0(paste(unlist(parts, use.names = FALSE), collapse = "; "), ".")
}

study_language_tables <- function(data, max_categories = NULL) {
  if (is.null(data) || !nrow(data)) return(list())
  if (is.null(max_categories)) max_categories <- length(unique(data$category))
  if (length(max_categories) != 1L || !is.numeric(max_categories) ||
      !is.finite(max_categories) || max_categories < 1 ||
      max_categories != floor(max_categories)) {
    stop("max_categories muss eine positive ganze Zahl sein.", call. = FALSE)
  }
  categories <- unique(data$category)
  groups <- split(categories, ceiling(seq_along(categories) / max_categories))
  states <- data[!duplicated(data$state_id), c("state_id", "state_label", "denominator"),
                 drop = FALSE]
  lapply(groups, function(category_group) {
    table <- data.frame("Land" = states$state_label,
                        "N" = states$denominator, check.names = FALSE)
    for (category in category_group) {
      selected <- data[data$category == category, , drop = FALSE]
      table[[paste0(category, " (%)")]] <- study_number(
        selected$percent[match(states$state_id, selected$state_id)])
    }
    table
  })
}

# Keep every participation percentage tied to the displayed participation N.
# The analysis population remains the denominator for background characteristics.
study_sample_table <- function(sample) {
  state <- sample$by_state
  total <- sample$totals
  table <- data.frame(
    "Land" = c(state$label, "Gesamt"),
    "Klassen angefragt" = c(state$n_requested_classes, total$n_requested_classes),
    "Klassen Teilnahme" = c(state$n_participating_classes, total$n_participating_classes),
    "Personen Teilnahme" = c(state$n_participants, total$n_participants),
    "Anteil an der Pilotierungsstichprobe (%)" = study_number(c(state$participant_percent, 100)),
    check.names = FALSE
  )
  if (all(is.na(table[["Klassen angefragt"]]))) table[["Klassen angefragt"]] <- NULL
  table
}

study_sample_note <- function(sample, config) {
  value <- function(x) report_text_value(x, config)
  text <- paste("Die Prozentangaben beziehen sich auf alle teilnehmenden",
                "Sch\u00fclerinnen und Sch\u00fcler der Pilotierungsstichprobe.")
  if (!is.null(sample$registrations)) {
    text <- paste(text, "Testanmeldungen ohne Antworten und wegen technischer Probleme",
                  "vollst\u00e4ndig unverwertbare Datens\u00e4tze wurden bei der Teilnahme nicht mitgez\u00e4hlt.")
  }
  if (sample$totals$n_not_analysed > 0L) {
    n <- sample$totals$n_not_analysed
    text <- paste0(text, " Von den Teilnehmenden gingen die Daten von ",
                   value(n), if (n == 1L) " Person" else " Personen",
                   " nicht in die Auswertung ein.")
    exclusions <- sample$condition_exclusions
    if (!is.null(exclusions) && exclusions$n_persons > 0L) {
      cause <- if (exclusions$n_persons == n) "Grund daf\u00fcr waren" else {
        paste("Bei", value(exclusions$n_persons), "davon waren")
      }
      text <- paste0(text, " ", cause, " stark ver\u00e4nderte Testbedingungen",
                     if (exclusions$n_persons < n) " ausschlaggebend",
                     " (", paste(value(exclusions$reasons), collapse = ", "), ").")
    }
    reasons <- config$editorial$exclusion_reasons
    if (!is.null(reasons)) text <- paste(text, value(reasons))
  }
  paste(text, "Die Hintergrundmerkmale beziehen sich auf die ausgewerteten",
        "Sch\u00fclerinnen und Sch\u00fcler.")
}

study_characteristic_sentences <- function(sample, config) {
  characteristics <- sample$characteristics
  labels <- c(gender = "Geschlecht", family_language = "Familiensprache",
              changed_conditions = "Ver\u00e4nderte Testbedingungen")
  value <- function(x) report_text_value(x, config)
  vapply(names(labels), function(id) {
    values <- characteristics[[id]]
    excluded_conditions <- id == "changed_conditions" &&
      identical(config$editorial$changed_conditions_included, FALSE)
    if (excluded_conditions) values <- sample$changed_conditions_participants
    if (is.null(values)) {
      return(paste0(report_markdown_text(labels[[id]]),
                    if (id == "changed_conditions") " wurden" else " wurde",
                    " f\u00fcr diesen Durchgang nicht erhoben."))
    }
    percentage <- value(study_number(values$percent))
    no_answer <- values$category == "keine Angabe"
    substantive <- which(!no_answer)
    if (!length(substantive)) {
      topic <- switch(id, gender = "zum Geschlecht", family_language = "zur Familiensprache",
                      changed_conditions = "zu ver\u00e4nderten Testbedingungen")
      return(paste0("F\u00fcr ", percentage[no_answer], " % lagen keine Angaben ", topic, " vor."))
    }
    binary_conditions <- id == "changed_conditions" &&
      setequal(values$category, c("ja", "nein", "keine Angabe"))
    if (id == "gender") {
      text <- paste0("Weiterhin waren ",
        paste0(percentage[substantive], " % ", value(values$category[substantive]),
               collapse = ", "))
      if (any(no_answer)) {
        text <- paste0(text, " und ", percentage[no_answer], " % machten keine Angabe.")
      } else text <- paste0(text, ".")
      return(text)
    }
    if (id == "family_language") {
      text <- paste0("Bez\u00fcglich ihrer Familiensprache gaben ",
        paste0(percentage[substantive], " % \u201e", value(values$category[substantive]),
               "\u201c", collapse = ", "), " an.")
    } else if (binary_conditions) {
      text <- paste0("Laut Angaben der Lehrkr\u00e4fte waren bei ",
        percentage[match("ja", values$category)], " % der ",
        if (excluded_conditions) "Teilnehmenden" else "ausgewerteten Sch\u00fclerinnen und Sch\u00fcler",
        " ver\u00e4nderte Testbedingungen dokumentiert.")
    } else {
      text <- paste0("Zu ver\u00e4nderten Testbedingungen wurden folgende Angaben gemacht: ",
        paste0(value(values$category[substantive]), " (", percentage[substantive], " %)",
               collapse = ", "), ".")
    }
    if (any(no_answer) && !binary_conditions) {
      text <- paste0(text, " F\u00fcr ", percentage[no_answer], " % lag keine Angabe vor.")
    }
    if (id == "changed_conditions") {
      rule <- config$editorial$changed_conditions_included
      if (!is.null(rule)) {
        text <- paste(text, if (isTRUE(rule)) {
          value(if (!is.null(sample$condition_exclusions) && sample$condition_exclusions$n_persons > 0L) {
            "Die \u00fcbrigen dokumentierten Ver\u00e4nderungen der Testbedingungen f\u00fchrten f\u00fcr sich genommen zu keinem Ausschluss."
          } else if (any(values$n[values$category == "ja"] > 0L)) {
            "Sch\u00fclerinnen und Sch\u00fcler mit ver\u00e4nderten Testbedingungen wurden regul\u00e4r in die Auswertung einbezogen."
          } else "Ver\u00e4nderte Testbedingungen waren kein Ausschlussgrund.")
        } else if (any(values$n[values$category == "ja"] > 0L)) {
          value("Sch\u00fclerinnen und Sch\u00fcler mit ver\u00e4nderten Testbedingungen wurden von der Auswertung ausgeschlossen.")
        } else {
          value("Ver\u00e4nderte Testbedingungen waren als Ausschlussgrund festgelegt.")
        })
      }
    }
    text
  }, character(1), USE.NAMES = FALSE)
}

study_anchor_label <- function(design) {
  anchors <- design$items$item_id[design$items$role == "anchor"]
  norming_blocks <- design$blocks$block_id[design$blocks$is_norming]
  norming_items <- design$block_items$item_id[design$block_items$block_id %in% norming_blocks]
  if (length(anchors) && all(anchors %in% norming_items)) "Normierungsitems" else "Ankeritems"
}

study_response_sentences <- function(rows, config, anchor_label = "Ankeritems") {
  if (!nrow(rows)) return(character())
  vapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, , drop = FALSE]
    label <- if ("domain_id" %in% names(row)) {
      domain_label <- config$domains$label[match(row$domain_id, config$domains$domain_id)]
      paste0(" im Kompetenzbereich \u201e", report_text_value(domain_label, config), "\u201c")
    } else ""
    if (row$role == "anchor") {
      paste0("F\u00fcr die ", anchor_label, label, " lagen pro Item ",
             report_text_value(study_number(row$min, 0L), config), " bis ",
             report_text_value(study_number(row$max, 0L), config),
             " Antworten von Sch\u00fclerinnen und Sch\u00fclern (*Median* = ",
             report_text_value(study_number(row$median), config), ") vor.")
    } else {
      paste0("Durch das oben beschriebene Testdesign lagen f\u00fcr die im Jahr ",
             report_text_value(config$report$pilot_year, config), " pilotierten Aufgaben", label,
             " pro Item ", report_text_value(study_number(row$min, 0L), config), " bis ",
             report_text_value(study_number(row$max, 0L), config),
             " Antworten von Sch\u00fclerinnen und Sch\u00fclern (*Median* = ",
             report_text_value(study_number(row$median), config), ") vor.")
    }
  }, character(1), USE.NAMES = FALSE)
}
