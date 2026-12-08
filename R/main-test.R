# Final main-test selections are independent of the current pilot inventory.
# Module positions order the presentation; they do not compose a test booklet.
validate_main_test_data <- function(data, config) {
  fail <- function(message) stop(message, call. = FALSE)
  required <- c("module_id", "module_label", "module_type", "module_position",
                "duration_minutes", "task_id", "task_label", "task_position",
                "item_id", "item_position", "domain_id")
  optional <- c("level_label", "pilot_year")
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)) ||
      !all(required %in% names(data)) || any(!names(data) %in% c(required, optional))) {
    fail(paste0("data$main_test braucht eine nichtleere Tabelle mit: ",
                paste(required, collapse = ", "), ". Optional: ",
                paste(optional, collapse = ", "), "."))
  }
  data <- as.data.frame(data)
  fields <- setdiff(names(data), "pilot_year")
  if (any(vapply(data[fields], function(column) {
    !is.atomic(column) || !is.null(dim(column)) || length(column) != nrow(data)
  }, logical(1)))) {
    fail("data$main_test braucht eindimensionale Spalten mit einem Wert je Zeile.")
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

  for (field in c("item_id", "task_id", "task_label", "domain_id", "module_id",
                  "module_label", "module_type")) {
    strings(data[[field]], paste0("main_test$", field))
  }
  if (any(!data$domain_id %in% config$domains$domain_id)) {
    fail("main_test$domain_id enthaelt unbekannte IDs.")
  }
  if (anyDuplicated(key(data$module_id, data$item_id))) {
    fail("main_test enthaelt doppelte Modul-Item-Zuordnungen.")
  }
  if (anyDuplicated(main_test_items(data)$item_id)) {
    fail("main_test braucht je item_id dieselbe task_id, task_label und domain_id.")
  }
  tasks <- unique(data[c("task_id", "task_label", "domain_id")])
  if (anyDuplicated(tasks$task_id)) {
    fail("main_test braucht je task_id dieselbe task_label und domain_id.")
  }
  if (any(!data$module_type %in% c("base", "supplement", "domain"))) {
    fail("main_test$module_type erlaubt nur: base, supplement, domain.")
  }
  for (field in c("module_position", "task_position", "item_position")) {
    integers(data[[field]], paste0("main_test$", field))
  }
  minutes <- data$duration_minutes
  if (!is.numeric(minutes) || is.complex(minutes) || any(!is.finite(minutes) | minutes < 0)) {
    fail("main_test$duration_minutes braucht endliche, nichtnegative Minuten.")
  }
  modules <- main_test_modules(data)
  if (anyDuplicated(modules$module_id)) {
    fail("main_test braucht je module_id dieselbe module_label, module_type, module_position und duration_minutes.")
  }
  if (anyDuplicated(modules$position)) {
    fail("main_test enthaelt doppelte Modulpositionen.")
  }
  task_positions <- unique(data[c("module_id", "task_id", "task_position")])
  if (anyDuplicated(key(task_positions$module_id, task_positions$task_id))) {
    fail("main_test braucht je Modul und Aufgabe genau eine task_position.")
  }
  if (anyDuplicated(key(task_positions$module_id, task_positions$task_position))) {
    fail("main_test enthaelt doppelte Aufgabenpositionen innerhalb eines Moduls.")
  }
  if (anyDuplicated(key(data$module_id, data$task_id, data$item_position))) {
    fail("main_test enthaelt doppelte Itempositionen innerhalb einer Modul-Aufgabe.")
  }
  if ("pilot_year" %in% names(data)) {
    years <- data$pilot_year
    valid_years <- function(value) {
      (is.numeric(value) || (is.logical(value) && all(is.na(value)))) &&
        !is.complex(value) && is.null(dim(value)) && !any(is.nan(value)) &&
        all(is.na(value) | (is.finite(value) & value >= 1 &
          value <= .Machine$integer.max & value == floor(value)))
    }
    if (!is.null(dim(years)) || length(years) != nrow(data) ||
        !all(vapply(as.list(years), valid_years, logical(1)))) {
      fail("main_test$pilot_year braucht positive ganze Jahreszahlen oder NA.")
    }
    years <- main_test_pilot_years(data)
    if (any(unlist(years, use.names = FALSE) > config$report$main_year)) {
      fail("main_test$pilot_year darf nicht nach main_year liegen.")
    }
    year_keys <- vapply(years, paste, character(1), collapse = ",")
    if (anyDuplicated(unique(data.frame(item_id = data$item_id, year_keys))$item_id)) {
      fail("main_test braucht je item_id dieselben Angaben zu pilot_year.")
    }
  }
  if ("level_label" %in% names(data)) {
    strings(data$level_label, "main_test$level_label")
    levels <- unique(data[c("item_id", "level_label")])
    if (anyDuplicated(levels$item_id)) {
      fail("main_test braucht je item_id dieselbe level_label.")
    }
    item_scales <- config$domains$scale_id[match(data$domain_id, config$domains$domain_id)]
    for (scale_id in unique(item_scales)) {
      labels <- config$scales[[scale_id]]$level_labels
      if (is.null(labels) || !length(labels)) {
        fail(paste0("config$scales$", scale_id, "$level_labels muss Stufenbezeichnungen enthalten."))
      }
      strings(labels, paste0("config$scales$", scale_id, "$level_labels"), TRUE)
      if (any(!data$level_label[item_scales == scale_id] %in% labels)) {
        fail(paste0("main_test$level_label enthaelt unbekannte Stufen fuer Skala ",
                    scale_id, "."))
      }
    }
  }
  invisible(TRUE)
}

main_test_items <- function(data) {
  items <- unique(as.data.frame(data)[c("item_id", "task_id", "task_label", "domain_id")])
  rownames(items) <- NULL
  items
}

main_test_modules <- function(data) {
  modules <- unique(as.data.frame(data)[c("module_id", "module_label", "module_type",
                                        "module_position", "duration_minutes")])
  names(modules) <- c("module_id", "label", "module_type", "position", "duration_minutes")
  modules <- modules[order(modules$position), , drop = FALSE]
  rownames(modules) <- NULL
  modules
}

main_test_pilot_years <- function(data) {
  if (!"pilot_year" %in% names(data)) return(rep(list(integer()), nrow(data)))
  lapply(as.list(data$pilot_year), function(years) sort(unique(as.integer(years[!is.na(years)]))))
}

summarise_main_test_data <- function(data, config) {
  validate_main_test_data(data, config)
  data <- as.data.frame(data)
  items <- main_test_items(data)
  modules <- main_test_modules(data)
  pool <- do.call(rbind, lapply(seq_len(nrow(config$domains)), function(i) {
    selected <- items[items$domain_id == config$domains$domain_id[i], , drop = FALSE]
    data.frame(domain_id = config$domains$domain_id[i],
               scale_id = config$domains$scale_id[i],
               n_tasks = length(unique(selected$task_id)), n_items = nrow(selected),
               stringsAsFactors = FALSE)
  }))
  module_rows <- task_rows <- vector("list", nrow(modules))
  for (i in seq_len(nrow(modules))) {
    selected <- data[data$module_id == modules$module_id[i], , drop = FALSE]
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
  item_years <- main_test_pilot_years(data)[match(items$item_id, data$item_id)]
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
  if ("level_label" %in% names(data)) {
    # These are supplied item assignments, not levels inferred from person cuts.
    item_scales <- config$domains$scale_id[match(items$domain_id, config$domains$domain_id)]
    assigned <- data$level_label[match(items$item_id, data$item_id)]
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
        ids <- data$item_id[data$module_id == module_id]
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
  validate_main_test_data(result, config)
  result
}
