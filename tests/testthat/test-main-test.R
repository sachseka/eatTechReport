test_that("main-test examples support domains, global mathematics and older items", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_mm")) {
    config <- example_report(profile)$config
    data <- example_main_test_data(config)
    expect_named(data, c("module_tasks", "task_items"))
    expect_true(all(vapply(data, is.data.frame, logical(1))))
    expect_true(validate_main_test_data(data, config))
    expect_identical(example_main_test_data(config), data)
    expect_true(any(!data$task_items$item_id %in% example_design_data(config)$items$item_id))
    result <- summarise_main_test_data(data, config)
    expect_true(result$source_overlap)
    expect_gt(sum(result$waves$n_items), result$totals$n_items)
    expect_gt(sum(result$modules$n_items), result$totals$n_items)
    expect_equal(sum(result$pool$n_items), result$totals$n_items)
    expect_identical(result$pool$domain_id, config$domains$domain_id)
    if (config$report$subject == "ma") {
      expect_equal(result$totals, data.frame(n_tasks = 10L, n_items = 20L, n_modules = 5L))
      expect_true(all(result$modules$scale_ids == "MO"))
      expect_equal(result$modules$n_items, c(18L, 2L, 2L, 2L, 2L))
    } else {
      expect_equal(result$totals, data.frame(n_tasks = 4L, n_items = 8L, n_modules = 6L))
      expect_equal(result$modules$n_items, c(3L, 2L, 2L, 3L, 2L, 2L))
      expect_equal(result$tasks$n_items[result$tasks$task_id == "DL_T1"], c(2L, 1L, 1L))
    }
  }
})

test_that("summary ordering is independent of input row order", {
  config <- example_report()$config
  data <- example_main_test_data(config)
  expected <- summarise_main_test_data(data, config)
  shuffled <- lapply(data, function(x) x[rev(seq_len(nrow(x))), , drop = FALSE])
  expect_identical(summarise_main_test_data(shuffled, config), expected)
  shuffled <- lapply(shuffled, function(x) x[, rev(names(x)), drop = FALSE])
  expect_identical(summarise_main_test_data(shuffled, config), expected)
  data$module_tasks$module_position <- data$module_tasks$module_position * 3L
  data$module_tasks$task_position <- data$module_tasks$task_position * 2L
  data$task_items$item_position <- data$task_items$item_position * 4L
  first_module <- data$module_tasks$module_id == data$module_tasks$module_id[1L]
  data$module_tasks$duration_minutes[first_module] <- 0
  expect_true(validate_main_test_data(data, config))
  expect_equal(summarise_main_test_data(data, config)$totals, expected$totals)
})

test_that("optional pilot years support single, multiple or unknown years per item", {
  config <- example_report(pilot_year = 2024L, main_year = 2027L)$config
  data <- example_main_test_data(config)
  data$task_items$pilot_year <- NULL
  no_years <- summarise_main_test_data(data, config)
  expect_equal(nrow(no_years$waves), 0L)
  expect_false(no_years$source_overlap)

  data$task_items$pilot_year <- c(2026L, rep(NA_integer_, nrow(data$task_items) - 1L))
  one_year <- summarise_main_test_data(data, config)
  expect_identical(one_year$waves$pilot_year, 2026L)
  expect_identical(one_year$waves$n_items, 1L)
  expect_false(one_year$source_overlap)

  data$task_items$pilot_year <- lapply(data$task_items$pilot_year, function(year) {
    if (is.na(year)) integer() else c(2026L, 2024L, 2024L)
  })
  two_years <- summarise_main_test_data(data, config)
  expect_identical(two_years$waves$pilot_year, c(2024L, 2026L))
  expect_equal(two_years$waves$n_items, c(1L, 1L))
  expect_true(two_years$source_overlap)

  bad <- data
  bad$task_items$pilot_year[[1L]] <- 2028L
  expect_error(validate_main_test_data(bad, config), "nach main_year")
  for (value in list(Inf, NaN, -1, 0, 2026.5, "2024", matrix(2024L))) {
    bad$task_items$pilot_year[[1L]] <- value
    expect_error(validate_main_test_data(bad, config), "pilot_year.*positive ganze")
  }
})

test_that("unused configured domains have zero counts and domain modules are permitted", {
  config <- example_report()$config
  data <- example_main_test_data(config)
  config$domains <- rbind(config$domains, data.frame(domain_id = "DO", label = "Orthografie", scale_id = "DO"))
  data$module_tasks$module_type <- "domain"
  result <- summarise_main_test_data(data, config)
  expect_equal(result$pool$n_items, c(4L, 4L, 0L))
  expect_equal(result$pool$n_tasks, c(2L, 2L, 0L))
  config$domains <- data.frame(domain_id = c("DO", "DS"), label = c("Orthografie", "Sprachgebrauch"),
                               scale_id = c("DO", "DS"))
  names(config$scales) <- c("DO", "DS")
  expect_setequal(example_main_test_data(config)$module_tasks$domain_id, c("DO", "DS"))
})

test_that("supplied item levels retain zeros and count distinct selected items", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_mm")) {
    config <- example_report(profile)$config
    data <- example_main_test_data(config)
    result <- summarise_main_test_data(data, config)
    n_items <- nrow(data$task_items)
    expect_equal(sum(result$item_levels$selection$n_items), n_items)
    expect_gt(sum(result$item_levels$modules$n_items), n_items)
    for (scale_id in unique(config$domains$scale_id)) {
      selected <- result$item_levels$selection[result$item_levels$selection$scale_id == scale_id, ]
      expect_identical(selected$level_label, config$scales[[scale_id]]$level_labels)
      expect_equal(selected$n_items,
        if (profile == "v3_ma_mg_mm") rep(4L, 5L) else c(1L, 1L, 1L, 1L, 0L))
    }
    for (id in result$modules$module_id) {
      expect_equal(sum(result$item_levels$modules$n_items[result$item_levels$modules$module_id == id]),
                     result$modules$n_items[result$modules$module_id == id])
    }
    data$task_items$level_label <- NULL
    expect_true(validate_main_test_data(data, config))
    expect_null(summarise_main_test_data(data, config)$item_levels)
    result$item_levels <- NULL
    expect_identical(summarise_main_test_data(data, config), result)
  }
})

test_that("item-level summaries follow scale labels and filter mixed-domain modules", {
  config <- example_report()$config
  data <- example_main_test_data(config)
  tasks <- data$module_tasks
  extra <- tasks[tasks$module_id == "DL_BM" & tasks$task_id == "DL_T1", , drop = FALSE]
  target <- tasks[which(tasks$module_id == "DH_BM")[1L], , drop = FALSE]
  module_fields <- c("module_id", "module_label", "module_type", "module_position", "duration_minutes")
  extra[module_fields] <- target[module_fields]
  extra$task_position <- 3L
  extra$item_ids <- I(list("DL_P01"))
  data$module_tasks <- rbind(tasks, extra)
  config$scales$DL$level_labels <- c("IV", "III", "II", "Ib", "Ia")
  result <- summarise_main_test_data(data, config)$item_levels
  expect_identical(result$selection$level_label[result$selection$scale_id == "DL"],
                   config$scales$DL$level_labels)
  mixed <- result$modules[result$modules$module_id == "DH_BM", ]
  expect_equal(sum(mixed$n_items[mixed$scale_id == "DL"]), 1L)
  expect_equal(sum(mixed$n_items[mixed$scale_id == "DH"]), 3L)
  expect_equal(mixed$n_items[mixed$scale_id == "DL" & mixed$level_label == "Ia"], 1L)
  # Changing population cuts must never reassign item levels.
  config$scales$DL$cuts <- c(0, 1, 2, 3)
  expect_identical(summarise_main_test_data(data, config)$item_levels, result)
})

test_that("supplied item levels require valid assignments on each scale", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  for (value in list(NA_character_, "", " ", "invalid\nlabel", "unknown")) {
    bad <- original
    bad$task_items$level_label[1L] <- value
    expect_error(validate_main_test_data(bad, config), "level_label.*(Fehlwerte|unbekannte Stufen)")
  }
  config$scales$DL$level_labels <- c("reading_low", "reading_high")
  items <- main_test_items(original)
  original$task_items$level_label[items$domain_id == "DL"] <- "reading_low"
  expect_true(validate_main_test_data(original, config))
  dh_item <- which(items$domain_id == "DH")[1L]
  original$task_items$level_label[dh_item] <- "reading_low"
  expect_error(validate_main_test_data(original, config), "unbekannte Stufen fuer Skala DH")
  config$scales$DL$level_labels <- NULL
  expect_error(validate_main_test_data(original, config), "level_labels muss Stufenbezeichnungen")
})

test_that("module tasks default to all items and support selected items in a different order", {
  config <- example_report()$config
  data <- list(
    module_tasks = data.frame(
      module_id = c("M1", "M2"), module_label = c("Modul 1", "Modul 2"),
      module_type = c("base", "supplement"), module_position = c(1L, 2L),
      duration_minutes = c(12, 8), task_id = "T1", task_label = "Aufgabe 1",
      task_position = 1L, domain_id = "DL"
    ),
    task_items = data.frame(task_id = "T1", item_id = c("I1", "I2"), item_position = c(2L, 4L))
  )
  expect_true(validate_main_test_data(data, config))
  expect_identical(main_test_module_items(data)$item_id, c("I1", "I2", "I1", "I2"))
  expect_identical(main_test_module_items(data)$item_position, c(2L, 4L, 2L, 4L))
  data$module_tasks$item_ids <- I(list(c("I2", "I1"), "I2"))
  expect_true(validate_main_test_data(data, config))
  expect_identical(main_test_module_items(data)$item_id, c("I2", "I1", "I2"))
  expect_identical(main_test_module_items(data)$item_position, c(1L, 2L, 1L))
  expect_equal(summarise_main_test_data(data, config)$modules$n_items, c(2L, 1L))
  data$module_tasks$item_ids[1L] <- list(NULL)
  expect_true(validate_main_test_data(data, config))
  expect_identical(main_test_module_items(data)$item_id, c("I1", "I2", "I2"))
  data$module_tasks$item_ids[1L] <- list("I2")
  expect_error(validate_main_test_data(data, config), "mindestens einem Modul")
  data$module_tasks$item_ids[1L] <- list("unknown")
  expect_error(validate_main_test_data(data, config), "IDs der jeweiligen Aufgabe")
  data$module_tasks$item_ids[1L] <- list(c("I1", "I1"))
  expect_error(validate_main_test_data(data, config), "ohne Duplikate")
  data$module_tasks$item_ids <- c("I1", "I2")
  expect_error(validate_main_test_data(data, config), "Listenspalte")
})

test_that("main-test tables reject duplicate rows and inconsistent relationships", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  bad <- original
  bad$module_tasks <- rbind(bad$module_tasks, bad$module_tasks[1L, ])
  expect_error(validate_main_test_data(bad, config), "doppelte Modul-Aufgaben-Zuordnungen")
  bad <- original
  bad$task_items <- rbind(bad$task_items, bad$task_items[1L, ])
  expect_error(validate_main_test_data(bad, config), "item_id.*Duplikate")
  bad <- original
  bad$module_tasks$domain_id[1L] <- "unknown"
  expect_error(validate_main_test_data(bad, config), "unbekannte IDs")
  bad <- original
  bad$task_items$task_id[1L] <- "another task"
  expect_error(validate_main_test_data(bad, config), "dieselben task_id")
  for (field in c("module_label", "module_type", "module_position", "duration_minutes")) {
    bad <- original
    bad$module_tasks[[field]][1L] <- switch(field, module_label = "Another label",
                                     module_type = "domain", module_position = 99L, duration_minutes = 2)
    expect_error(validate_main_test_data(bad, config), "je module_id dieselbe")
  }
  bad <- original
  bad$module_tasks$item_ids[1L] <- list("DL_ALT01")
  expect_error(validate_main_test_data(bad, config), "IDs der jeweiligen Aufgabe")
})

test_that("task labels, domains and module positions preserve task identity", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  bad <- original
  bad$module_tasks$task_label[1L] <- "Different task"
  expect_error(validate_main_test_data(bad, config), "je task_id dieselbe task_label und domain_id")
  bad <- original
  bad$module_tasks$domain_id[1L] <- "DH"
  expect_error(validate_main_test_data(bad, config), "je task_id dieselbe task_label und domain_id")
  bad <- original
  bad$module_tasks$task_position[2L] <- 1L
  expect_error(validate_main_test_data(bad, config), "doppelte Aufgabenpositionen")
  bad <- original
  bad$task_items$item_position[2L] <- 1L
  expect_error(validate_main_test_data(bad, config), "doppelte Itempositionen")
  bad <- original
  bad$module_tasks$module_position[bad$module_tasks$module_position == 2L] <- 1L
  expect_error(validate_main_test_data(bad, config), "doppelte Modulpositionen")
})

test_that("main-test schema rejects missing, malformed and unsupported input", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  for (bad in list(original[-1L], c(original, extra = list(1L)), original$module_tasks)) {
    expect_error(validate_main_test_data(bad, config), "main_test braucht genau die Tabellen")
  }
  for (field in names(original)) {
    for (table in list(original[[field]][-1L], cbind(original[[field]], extra = 1L),
                       original[[field]][FALSE, ])) {
      bad <- original
      bad[[field]] <- table
      expect_error(validate_main_test_data(bad, config), "braucht eine nichtleere Tabelle")
    }
  }
  bad <- original
  bad$module_tasks$duration_minutes <- matrix(1, nrow(bad$module_tasks), 2L)
  expect_error(validate_main_test_data(bad, config), "eindimensionale Spalten")
  for (value in list(NA_real_, Inf, -1, 0, 0.5)) {
    for (field in c("module_position", "task_position")) {
      bad <- original
      bad$module_tasks[[field]][1L] <- value
      expect_error(validate_main_test_data(bad, config), "positive ganze Zahlen")
    }
    bad <- original
    bad$task_items$item_position[1L] <- value
    expect_error(validate_main_test_data(bad, config), "positive ganze Zahlen")
  }
  for (value in list(NA_real_, Inf, -1)) {
    bad <- original
    bad$module_tasks$duration_minutes[1L] <- value
    expect_error(validate_main_test_data(bad, config), "nichtnegative Minuten")
  }
  for (value in list(NA_character_, "", " ", "bad\nlabel")) {
    bad <- original
    bad$module_tasks$module_label[1L] <- value
    expect_error(validate_main_test_data(bad, config), "Zeichenketten ohne Fehlwerte")
  }
  bad <- original
  bad$module_tasks$module_type[1L] <- "inferred"
  expect_error(validate_main_test_data(bad, config), "module_type erlaubt nur")
  bad_config <- config
  bad_config$domains <- NULL
  expect_error(validate_main_test_data(original, bad_config), "config.*domains")
  bad_config <- config
  bad_config$report$main_year <- NULL
  expect_error(validate_main_test_data(original, bad_config), "main_year.*Jahreszahl")
  bad_config$report$main_year <- "2027"
  expect_error(validate_main_test_data(original, bad_config), "main_year.*positive ganze")
})
