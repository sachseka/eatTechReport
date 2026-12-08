# Final main-test selections are independent of the current pilot inventory.
# Module positions order the presentation; they do not compose a test booklet.
validate_main_test_data <- function(data, config) {
  fail <- function(message) stop(message, call. = FALSE)
  table <- function(value, fields, optional, nested, name) {
    if (!is.data.frame(value) || !nrow(value) || anyDuplicated(names(value)) ||
        !all(fields %in% names(value)) || any(!names(value) %in% c(fields, optional))) {
      fail(paste0("main_test$", name, " braucht eine nichtleere Tabelle mit: ",
                  paste(fields, collapse = ", "), ". Optional: ",
                  paste(optional, collapse = ", "), "."))
    }
    value <- as.data.frame(value)
    columns <- value[setdiff(names(value), nested)]
    if (any(vapply(columns, function(column) !is.atomic(column) || !is.null(dim(column)) ||
                   length(column) != nrow(value), logical(1)))) {
      fail(paste0("main_test$", name, " braucht eindimensionale Spalten mit einem Wert je Zeile."))
    }
    value
  }
  strings <- function(value, label, unique = FALSE) {
    if (!is.character(value) || !is.null(dim(value)) || anyNA(value) ||
        any(!nzchar(trimws(value))) || any(grepl("[[:cntrl:]]", value)) ||
        (unique && anyDuplicated(value))) {
      fail(paste0(label, " braucht nichtleere Zeichenketten ohne Fehlwerte",
                  if (unique) " und ohne Duplikate" else "", "."))
    }
  }
  integers <- function(value, label) {
    if (!is.numeric(value) || is.complex(value) || !is.null(dim(value)) || any(!is.finite(value)) ||
        any(value < 1 | value > .Machine$integer.max | value != floor(value))) {
      fail(paste0(label, " braucht positive ganze Zahlen."))
    }
  }
  key <- function(...) paste(..., sep = "\r")
  required <- c("module_tasks", "task_items")
  if (!is.list(data) || is.data.frame(data) || anyDuplicated(names(data)) ||
      !setequal(names(data), required)) {
    fail("data$main_test braucht genau die Tabellen module_tasks und task_items.")
  }
  tasks <- table(data$module_tasks,
                 c("module_id", "module_label", "module_type", "module_position",
                   "duration_minutes", "task_id", "task_label", "task_position", "domain_id"),
                 optional = "item_ids", nested = "item_ids", name = "module_tasks")
  items <- table(data$task_items, c("task_id", "item_id", "item_position"),
                 optional = c("level_label", "pilot_year"), nested = "pilot_year", name = "task_items")

  if (!is.list(config) || !is.data.frame(config$domains) ||
      !all(c("domain_id", "scale_id") %in% names(config$domains)) ||
      !nrow(config$domains)) {
    fail("config$domains muss domain_id und scale_id enthalten.")
  }
  strings(config$domains$domain_id, "config$domains$domain_id", TRUE)
  strings(config$domains$scale_id, "config$domains$scale_id")
  if (!is.list(config$report) || length(config$report$main_year) != 1L) {
    fail("config$report$main_year muss eine Jahreszahl enthalten.")
  }
  integers(config$report$main_year, "config$report$main_year")

  for (field in c("task_id", "task_label", "domain_id", "module_id", "module_label", "module_type")) {
    strings(tasks[[field]], paste0("main_test$module_tasks$", field))
  }
  strings(items$task_id, "main_test$task_items$task_id")
  strings(items$item_id, "main_test$task_items$item_id", unique = TRUE)
  if (any(!tasks$domain_id %in% config$domains$domain_id)) {
    fail("main_test$module_tasks$domain_id enthaelt unbekannte IDs.")
  }
  if (!setequal(tasks$task_id, items$task_id)) {
    fail("main_test$module_tasks und task_items muessen dieselben task_id enthalten.")
  }
  if (anyDuplicated(unique(tasks[c("task_id", "task_label", "domain_id")])$task_id)) {
    fail("main_test$module_tasks braucht je task_id dieselbe task_label und domain_id.")
  }
  if (!all(tasks$module_type %in% c("base", "supplement", "domain"))) {
    fail("main_test$module_tasks$module_type erlaubt nur: base, supplement, domain.")
  }
  for (field in c("module_position", "task_position")) {
    integers(tasks[[field]], paste0("main_test$module_tasks$", field))
  }
  integers(items$item_position, "main_test$task_items$item_position")
  minutes <- tasks$duration_minutes
  if (!is.numeric(minutes) || is.complex(minutes) || any(!is.finite(minutes) | minutes < 0)) {
    fail("main_test$module_tasks$duration_minutes braucht endliche, nichtnegative Minuten.")
  }
  modules <- main_test_modules(data)
  if (anyDuplicated(modules$module_id)) {
    fail("main_test$module_tasks braucht je module_id dieselbe module_label, module_type, module_position und duration_minutes.")
  }
  if (anyDuplicated(modules$position)) {
    fail("main_test$module_tasks enthaelt doppelte Modulpositionen.")
  }
  if (anyDuplicated(key(tasks$module_id, tasks$task_id))) {
    fail("main_test$module_tasks enthaelt doppelte Modul-Aufgaben-Zuordnungen.")
  }
  if (anyDuplicated(key(tasks$module_id, tasks$task_position))) {
    fail("main_test$module_tasks enthaelt doppelte Aufgabenpositionen innerhalb eines Moduls.")
  }
  if (anyDuplicated(key(items$task_id, items$item_position))) {
    fail("main_test$task_items enthaelt doppelte Itempositionen innerhalb einer Aufgabe.")
  }
  if ("item_ids" %in% names(tasks)) {
    selections <- tasks$item_ids
    if (!is.list(selections) || !is.null(dim(selections)) || length(selections) != nrow(tasks)) {
      fail("main_test$module_tasks$item_ids braucht eine Listenspalte mit Item-IDs.")
    }
    for (i in seq_len(nrow(tasks))) {
      ids <- selections[[i]]
      if (!length(ids)) next
      strings(ids, "main_test$module_tasks$item_ids", unique = TRUE)
      if (!all(ids %in% items$item_id[items$task_id == tasks$task_id[i]])) {
        fail("main_test$module_tasks$item_ids darf nur IDs der jeweiligen Aufgabe enthalten.")
      }
    }
    selected <- unlist(main_test_item_rows(tasks, items), use.names = FALSE)
    if (!all(seq_len(nrow(items)) %in% selected)) {
      fail("Jedes Item aus main_test$task_items muss in mindestens einem Modul verwendet werden.")
    }
  }
  if ("pilot_year" %in% names(items)) {
    years <- items$pilot_year
    valid_years <- function(value) {
      (is.numeric(value) || (is.logical(value) && all(is.na(value)))) &&
        !is.complex(value) && is.null(dim(value)) && !any(is.nan(value)) &&
        all(is.na(value) | (is.finite(value) & value >= 1 &
          value <= .Machine$integer.max & value == floor(value)))
    }
    if (!is.null(dim(years)) || length(years) != nrow(items) ||
        !all(vapply(as.list(years), valid_years, logical(1)))) {
      fail("main_test$task_items$pilot_year braucht positive ganze Jahreszahlen oder NA.")
    }
    if (any(unlist(main_test_pilot_years(items), use.names = FALSE) > config$report$main_year)) {
      fail("main_test$task_items$pilot_year darf nicht nach main_year liegen.")
    }
  }
  if ("level_label" %in% names(items)) {
    strings(items$level_label, "main_test$task_items$level_label")
    item_domains <- tasks$domain_id[match(items$task_id, tasks$task_id)]
    item_scales <- config$domains$scale_id[match(item_domains, config$domains$domain_id)]
    for (scale_id in unique(item_scales)) {
      labels <- config$scales[[scale_id]]$level_labels
      if (is.null(labels) || !length(labels)) {
        fail(paste0("config$scales$", scale_id, "$level_labels muss Stufenbezeichnungen enthalten."))
      }
      strings(labels, paste0("config$scales$", scale_id, "$level_labels"), TRUE)
      if (any(!items$level_label[item_scales == scale_id] %in% labels)) {
        fail(paste0("main_test$task_items$level_label enthaelt unbekannte Stufen fuer Skala ",
                    scale_id, "."))
      }
    }
  }
  invisible(TRUE)
}

main_test_items <- function(data) {
  tasks <- data$module_tasks
  items <- data$task_items
  i <- match(items$task_id, tasks$task_id)
  data.frame(item_id = items$item_id, task_id = items$task_id,
             task_label = tasks$task_label[i], domain_id = tasks$domain_id[i],
             stringsAsFactors = FALSE)
}

main_test_modules <- function(data) {
  modules <- unique(as.data.frame(data$module_tasks)[
    c("module_id", "module_label", "module_type", "module_position", "duration_minutes")])
  names(modules) <- c("module_id", "label", "module_type", "position", "duration_minutes")
  modules <- modules[order(modules$position), , drop = FALSE]
  rownames(modules) <- NULL
  modules
}

main_test_item_rows <- function(tasks, items) {
  ordered <- order(items$item_position)
  by_task <- split(ordered, items$task_id[ordered])
  rows <- unname(by_task[tasks$task_id])
  ids <- tasks[["item_ids"]]
  selected <- which(lengths(ids) > 0L)
  rows[selected] <- lapply(ids[selected], match, table = items$item_id)
  rows
}

main_test_module_items <- function(data) {
  tasks <- as.data.frame(data$module_tasks)
  items <- as.data.frame(data$task_items)
  rows <- main_test_item_rows(tasks, items)
  task_rows <- rep(seq_len(nrow(tasks)), lengths(rows))
  item_rows <- unlist(rows, use.names = FALSE)
  result <- cbind(tasks[task_rows, setdiff(names(tasks), "item_ids"), drop = FALSE],
                  items[item_rows, setdiff(names(items), "task_id"), drop = FALSE])
  selected <- task_rows %in% which(lengths(tasks[["item_ids"]]) > 0L)
  result$item_position[selected] <- sequence(lengths(rows))[selected]
  rownames(result) <- NULL
  result
}

main_test_pilot_years <- function(items) {
  if (!"pilot_year" %in% names(items)) return(rep(list(integer()), nrow(items)))
  lapply(as.list(items$pilot_year), function(years) sort(unique(as.integer(years[!is.na(years)]))))
}

summarise_main_test_data <- function(data, config) {
  validate_main_test_data(data, config)
  items <- main_test_items(data)
  modules <- main_test_modules(data)
  task_items <- data$task_items
  module_items <- main_test_module_items(data)
  pool <- do.call(rbind, lapply(seq_len(nrow(config$domains)), function(i) {
    selected <- items[items$domain_id == config$domains$domain_id[i], , drop = FALSE]
    data.frame(domain_id = config$domains$domain_id[i],
               scale_id = config$domains$scale_id[i],
               n_tasks = length(unique(selected$task_id)), n_items = nrow(selected),
               stringsAsFactors = FALSE)
  }))
  module_rows <- task_rows <- vector("list", nrow(modules))
  for (i in seq_len(nrow(modules))) {
    selected <- module_items[module_items$module_id == modules$module_id[i], , drop = FALSE]
    selected <- selected[order(selected$task_position, selected$item_position), , drop = FALSE]
    domains <- config$domains[config$domains$domain_id %in% selected$domain_id, , drop = FALSE]
    module_rows[[i]] <- data.frame(
      modules[i, , drop = FALSE], n_tasks = length(unique(selected$task_id)),
      n_items = nrow(selected), domain_ids = paste(domains$domain_id, collapse = ", "),
      scale_ids = paste(unique(domains$scale_id), collapse = ", "), stringsAsFactors = FALSE)
    task_rows[[i]] <- do.call(rbind, lapply(unique(selected$task_id), function(task) {
      index <- which(selected$task_id == task)
      first <- index[1L]
      data.frame(module_id = modules$module_id[i], task_position = selected$task_position[first],
                 task_id = task, task_label = selected$task_label[first],
                 domain_id = selected$domain_id[first], n_items = length(index),
                 stringsAsFactors = FALSE)
    }))
  }
  item_years <- main_test_pilot_years(task_items)
  years <- sort(unique(as.integer(unlist(item_years, use.names = FALSE))))
  year_counts <- vapply(years, function(year) {
    selected <- vapply(item_years, function(value) year %in% value, logical(1))
    c(length(unique(items$task_id[selected])), sum(selected))
  }, integer(2))
  waves <- data.frame(wave_id = as.character(years), pilot_year = years,
                      label = paste("Pilotierung", years, recycle0 = TRUE),
                      n_tasks = year_counts[1L, ], n_items = year_counts[2L, ])
  result <- list(
    totals = data.frame(n_tasks = length(unique(items$task_id)), n_items = nrow(items),
                        n_modules = nrow(modules)),
    pool = pool, modules = do.call(rbind, module_rows),
    tasks = do.call(rbind, task_rows), waves = waves,
    source_overlap = any(lengths(item_years) > 1L)
  )
  for (name in names(result)[vapply(result, is.data.frame, logical(1))]) {
    rownames(result[[name]]) <- NULL
  }
  if ("level_label" %in% names(task_items)) {
    # These are supplied item assignments, not levels inferred from person cuts.
    item_scales <- config$domains$scale_id[match(items$domain_id, config$domains$domain_id)]
    assigned <- task_items$level_label
    scale_ids <- unique(config$domains$scale_id[config$domains$scale_id %in% item_scales])
    selection_levels <- module_levels <- list()
    for (scale_id in scale_ids) {
      labels <- config$scales[[scale_id]]$level_labels
      selected <- which(item_scales == scale_id)
      selection_levels[[scale_id]] <- data.frame(
        scale_id = scale_id, level_label = labels,
        n_items = tabulate(match(assigned[selected], labels), nbins = length(labels)),
        stringsAsFactors = FALSE)
      for (module_id in modules$module_id) {
        ids <- module_items$item_id[module_items$module_id == module_id]
        module_selected <- selected[items$item_id[selected] %in% ids]
        if (!length(module_selected)) next
        module_levels[[length(module_levels) + 1L]] <- data.frame(
          scale_id = scale_id, module_id = module_id, level_label = labels,
          n_items = tabulate(match(assigned[module_selected], labels), nbins = length(labels)),
          stringsAsFactors = FALSE)
      }
    }
    result$item_levels <- list(selection = do.call(rbind, selection_levels),
                              modules = do.call(rbind, module_levels))
    result$item_levels <- lapply(result$item_levels, function(table) {
      rownames(table) <- NULL
      table
    })
  }
  result
}

# Convert the synthetic module plans to the two input tables, keeping item
# selection and order for tasks presented in different versions.
main_test_tables_from_rows <- function(rows) {
  tasks <- unique(rows[c("module_id", "module_label", "module_type", "module_position",
                         "duration_minutes", "task_id", "task_label", "task_position", "domain_id")])
  items <- rows[!duplicated(rows$item_id),
                intersect(c("task_id", "item_id", "item_position", "level_label", "pilot_year"),
                          names(rows)), drop = FALSE]
  items$item_position <- as.integer(stats::ave(seq_len(nrow(items)), items$task_id,
                                              FUN = seq_along))
  mappings <- lapply(seq_len(nrow(tasks)), function(i) {
    selected <- rows[rows$module_id == tasks$module_id[i] & rows$task_id == tasks$task_id[i], ]
    selected_ids <- selected$item_id[order(selected$item_position)]
    if (!identical(selected_ids, items$item_id[items$task_id == tasks$task_id[i]])) selected_ids
  })
  if (any(lengths(mappings))) tasks$item_ids <- I(mappings)
  rownames(tasks) <- rownames(items) <- NULL
  list(module_tasks = tasks, task_items = items)
}

# Illustrative selections only: no real module counts, times or selection rules.
example_main_test_data <- function(config) {
  items <- do.call(rbind, lapply(config$domains$domain_id, function(domain) {
    data.frame(item_id = paste0(domain, c("_P01", "_P02", "_ALT01", "_ALT02")),
               task_id = paste0(domain, c("_T1", "_T1", "_T_ALT", "_T_ALT")),
               task_label = paste("Aufgabe", domain, c("A", "A", "B", "B")),
               domain_id = domain, stringsAsFactors = FALSE)
  }))
  links <- list()
  add_module <- function(id, label, type, minutes, item_ids) {
    position <- length(links) + 1L
    selected <- items[match(item_ids, items$item_id), , drop = FALSE]
    tasks <- selected$task_id
    links[[position]] <<- data.frame(
      module_id = id, module_label = label, module_type = type,
      module_position = position, duration_minutes = minutes, selected,
      task_position = match(tasks, unique(tasks)),
      item_position = as.integer(stats::ave(seq_along(tasks), tasks, FUN = seq_along)),
      stringsAsFactors = FALSE)
  }
  if (identical(config$report$subject, "de")) {
    for (domain in config$domains$domain_id) {
      domain_label <- config$domains$label[match(domain, config$domains$domain_id)]
      add_module(paste0(domain, "_BM"), paste(domain_label, "Basismodul"), "base", 18,
                  paste0(domain, c("_P01", "_P02", "_ALT01")))
      add_module(paste0(domain, "_EM"), paste(domain_label, "Erg\u00e4nzungsmodul A"), "supplement", 9,
                  paste0(domain, c("_P02", "_ALT02")))
      add_module(paste0(domain, "_EM_B"), paste(domain_label, "Erg\u00e4nzungsmodul B"), "supplement", 9,
                  paste0(domain, c("_P01", "_ALT01")))
    }
  } else if (identical(config$report$subject, "ma")) {
    base_items <- unlist(lapply(config$domains$domain_id, function(domain) {
      suffixes <- c("_P01", "_P02", "_ALT01")
      if (!domain %in% config$focus_domains) suffixes <- c(suffixes, "_ALT02")
      paste0(domain, suffixes)
    }), use.names = FALSE)
    add_module("MA_BM", "Mathematik Basismodul", "base", 35, base_items)
    for (domain in config$focus_domains) {
      domain_label <- config$domains$label[match(domain, config$domains$domain_id)]
      add_module(paste0(domain, "_EM"), paste(domain_label, "Erg\u00e4nzungsmodul A"), "supplement", 15,
                  paste0(domain, c("_P02", "_ALT02")))
      add_module(paste0(domain, "_EM_B"), paste(domain_label, "Erg\u00e4nzungsmodul B"), "supplement", 15,
                  paste0(domain, c("_P01", "_ALT01")))
    }
  } else stop("Haupttestbeispiel unterstuetzt subject = 'de' oder 'ma'.", call. = FALSE)
  result <- do.call(rbind, links)
  item_index <- match(result$item_id, items$item_id)
  current_year <- config$report$pilot_year
  previous_year <- max(1L, current_year - 2L)
  pilot_years <- lapply(ifelse(grepl("_ALT", items$item_id, fixed = TRUE),
                               previous_year, current_year), as.integer)
  pilot_years[[2L]] <- unique(c(current_year, previous_year))
  result$pilot_year <- pilot_years[item_index]
  # Illustrative assignments cycle through the configured labels. They are not
  # derived from real item parameters or the illustrative population cuts.
  item_scales <- config$domains$scale_id[match(items$domain_id, config$domains$domain_id)]
  assigned <- character(nrow(items))
  for (scale_id in unique(item_scales)) {
    index <- which(item_scales == scale_id)
    labels <- config$scales[[scale_id]]$level_labels
    if (is.null(labels) || !length(labels)) {
      stop("Das Haupttestbeispiel braucht level_labels fuer Skala ", scale_id, ".", call. = FALSE)
    }
    assigned[index] <- rep(labels, length.out = length(index))
  }
  result$level_label <- assigned[item_index]
  rownames(result) <- NULL
  result <- main_test_tables_from_rows(result)
  validate_main_test_data(result, config)
  result
}
